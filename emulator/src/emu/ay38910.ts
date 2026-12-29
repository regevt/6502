import type { PortName } from './config';
import type { Via6522 } from './via6522';

export interface AyPins {
  /** Port wired to DA0-DA7, and the port with the two control pins. */
  dataPort: PortName;
  controlPort: PortName;
  /** Pin masks on the control port. BC2 is tied to +5 V, so these two pick the function. */
  bdir: number;
  bc1: number;
}

/** What BDIR and BC1 ask for, with BC2 high. */
type BusMode = 'inactive' | 'read' | 'write' | 'latch';

/** Bits each register has; the others read as 0. */
const REG_MASK = [0xff, 0x0f, 0xff, 0x0f, 0xff, 0x0f, 0x1f, 0xff, 0x1f, 0x1f, 0x1f, 0xff, 0xff, 0x0f, 0xff, 0xff];

/** Output level of the 16 volume steps, as measured on a real chip (about 3 dB a step). */
const LEVELS = [0, 0.00999, 0.01445, 0.02106, 0.0307, 0.04555, 0.0645, 0.10736,
  0.12659, 0.20499, 0.29221, 0.37284, 0.49253, 0.63532, 0.80558, 1];

/** Longest write pulse the datasheet allows. */
const MAX_WRITE_MICROS = 10;
/** The line-out capacitor and load: lower frequencies (and the chip's DC level) are removed. */
const COUPLING_HZ = 7;

/**
 * AY-3-8910 sound chip on VIA pins. DA0-DA7 are on one port, BDIR and BC1 on two
 * pins with pull-down resistors, BC2 at +5 V, and its clock is the CPU's. A, B and
 * C are mixed to mono. Ports A and B of the chip have nothing connected.
 */
export class Ay38910 {
  readonly regs = new Uint8Array(16);
  /** Selected register; -1 after an address with bits 4-7 set, which the chip ignores. */
  address = 0;
  mode: BusMode = 'inactive';
  /** What the real chip would not put up with, for the debugger. */
  conflicts = 0;
  longWrites = 0;

  private data = 0xff;
  private cycles = 0;
  private writeStart = 0;

  // Sound: everything counts in units of 8 clocks.
  private prescale = 0;
  private readonly toneCount = [0, 0, 0];
  private readonly toneOut = [0, 0, 0];
  private noiseCount = 0;
  private lfsr = 1;
  private envCount = 0;
  private envPos = 0;

  // Samples
  private sampleRate = 0;
  private unitsPerSample = 0;
  private unitsLeft = 0;
  private sum = 0;
  private units = 0;
  private hpAlpha = 0;
  private lastIn = 0;
  private lastOut = 0;
  private samples: number[] = [];

  constructor(private readonly via: Via6522, private readonly pins: AyPins, private readonly clockHz: number) {
    const prev = pins.dataPort === 'A' ? via.inputA : via.inputB;
    const drive = () => (this.mode === 'read' && this.address >= 0 ? this.readReg(this.address) : prev());
    if (pins.dataPort === 'A') via.inputA = drive; else via.inputB = drive;
    via.onPins((a, b) => this.pinsChanged(pins.dataPort === 'A' ? a : b));
  }

  /** The /RESET pin: every register to 0, which is silence. */
  reset(): void {
    this.regs.fill(0);
    this.address = 0;
    this.mode = 'inactive';
    this.conflicts = this.longWrites = 0;
    this.toneCount.fill(0); this.toneOut.fill(0);
    this.noiseCount = 0; this.lfsr = 1;
    this.envCount = this.envPos = 0;
  }

  // ---------------------------------------------------------------- bus

  private pinsChanged(data: number): void {
    const { via, pins } = this;
    // The pull-downs hold BDIR and BC1 low until the VIA drives them.
    const ctrl = pins.controlPort === 'A' ? via.ora & via.ddra : via.orb & via.ddrb;
    const bdir = (ctrl & pins.bdir) !== 0, bc1 = (ctrl & pins.bc1) !== 0;
    const mode: BusMode = bdir ? (bc1 ? 'latch' : 'write') : bc1 ? 'read' : 'inactive';
    const entered = mode !== this.mode;
    if (entered && this.mode === 'write' && (this.cycles - this.writeStart) * 1e6 > MAX_WRITE_MICROS * this.clockHz) this.longWrites++;
    const changed = data !== this.data;
    this.mode = mode;
    this.data = data;
    if (mode === 'latch') this.address = data < 16 ? data : -1;
    else if (mode === 'write') {
      if (entered) this.writeStart = this.cycles;
      if ((entered || changed) && this.address >= 0) this.writeReg(this.address, data);
    } else if (mode === 'read' && entered && this.address >= 0) {
      // Both chips drive the data wires.
      if ((pins.dataPort === 'A' ? via.ddra : via.ddrb) !== 0) this.conflicts++;
    }
  }

  private writeReg(r: number, v: number): void {
    this.regs[r] = v & REG_MASK[r];
    if (r === 13) { this.envPos = 0; this.envCount = 0; } // any write restarts the envelope
  }

  readReg(r: number): number {
    // An I/O port set as input reads its pull-ups.
    if (r === 14 && !(this.regs[7] & 0x40)) return 0xff;
    if (r === 15 && !(this.regs[7] & 0x80)) return 0xff;
    return this.regs[r];
  }

  // ---------------------------------------------------------------- sound

  /** Tone period of channel 0-2 (0 counts as 1). */
  tonePeriod(ch: number): number { return (this.regs[ch * 2] | (this.regs[ch * 2 + 1] << 8)) || 1; }
  toneHz(ch: number): number { return this.clockHz / (16 * this.tonePeriod(ch)); }

  /** The envelope's level, 0-15, at its current step. */
  envelopeLevel(): number {
    const shape = this.regs[13], step = this.envPos & 15, cycle = this.envPos >> 4;
    const cont = (shape & 8) !== 0, attack = (shape & 4) !== 0, alt = (shape & 2) !== 0, hold = (shape & 1) !== 0;
    if (cycle === 0) return attack ? step : 15 - step;
    if (!cont) return 0;
    if (hold) return attack !== alt ? 15 : 0;
    const up = attack !== (alt && (cycle & 1) === 1);
    return up ? step : 15 - step;
  }

  /** Mixed output of A, B and C now, 0 to 1. */
  private level(): number {
    const r = this.regs, mix = r[7], noise = this.lfsr & 1;
    let v = 0;
    for (let ch = 0; ch < 3; ch++) {
      const vol = r[8 + ch];
      if (vol === 0) continue;
      // A disabled tone or noise counts as high, so with both off the volume itself comes out.
      const on = (this.toneOut[ch] | ((mix >> ch) & 1)) & (noise | ((mix >> (ch + 3)) & 1));
      if (on) v += LEVELS[vol & 0x10 ? this.envelopeLevel() : vol];
    }
    return v / 3;
  }

  /** Advance by clock cycles. */
  tick(cycles: number): void {
    this.cycles += cycles;
    this.prescale += cycles;
    while (this.prescale >= 8) { this.prescale -= 8; this.unit(); }
  }

  /** 8 clocks: half of the 16 that tone, noise and envelope periods are counted in. */
  private unit(): void {
    const r = this.regs;
    for (let ch = 0; ch < 3; ch++) {
      if (++this.toneCount[ch] >= this.tonePeriod(ch)) { this.toneCount[ch] = 0; this.toneOut[ch] ^= 1; }
    }
    if (++this.noiseCount >= 2 * (r[6] || 1)) {
      this.noiseCount = 0;
      this.lfsr = (this.lfsr >> 1) | (((this.lfsr ^ (this.lfsr >> 3)) & 1) << 16);
    }
    if (++this.envCount >= 2 * ((r[11] | (r[12] << 8)) || 1)) {
      this.envCount = 0;
      // Past the first cycle only "which half of two cycles" matters.
      if (++this.envPos >= 48) this.envPos = 16;
    }
    if (this.sampleRate === 0) return;
    // Average the units in each sample, which keeps high tones from ringing.
    this.sum += this.level(); this.units++;
    if (--this.unitsLeft > 0) return;
    const x = this.sum / this.units;
    this.sum = this.units = 0;
    // At slow speeds one unit is more than one sample.
    do {
      this.unitsLeft += this.unitsPerSample;
      this.lastOut = this.hpAlpha * (this.lastOut + x - this.lastIn);
      this.lastIn = x;
      if (this.samples.length < this.sampleRate) this.samples.push(this.lastOut); // at most a second unread
    } while (this.unitsLeft <= 0);
  }

  /**
   * Make samples at `rate` per second (0: none). `speed` is the emulation speed:
   * at 2x the sound is an octave higher, as with a faster clock.
   */
  setOutput(rate: number, speed = 1): void {
    this.sampleRate = rate;
    if (rate === 0) { this.samples = []; return; }
    this.unitsPerSample = (this.clockHz * speed) / 8 / rate;
    this.hpAlpha = 1 / (1 + (2 * Math.PI * COUPLING_HZ) / rate);
  }

  /** The samples made since the last call, between -1 and 1. */
  takeSamples(): number[] {
    const s = this.samples;
    this.samples = [];
    return s;
  }
}
