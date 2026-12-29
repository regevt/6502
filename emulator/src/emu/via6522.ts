import type { Device } from './device';
import type { PortName } from './config';

// IFR / IER bits
export const IRQ_CA2 = 0x01, IRQ_CA1 = 0x02, IRQ_SR = 0x04, IRQ_CB2 = 0x08,
  IRQ_CB1 = 0x10, IRQ_T2 = 0x20, IRQ_T1 = 0x40;

export type PinListener = (portA: number, portB: number) => void;

/** W65C22 VIA: ports, CA1/CB1 edge interrupts, timers 1 and 2. */
export class Via6522 implements Device {
  orb = 0; ora = 0; ddrb = 0; ddra = 0;
  t1c = 0xffff; t1l = 0xffff; t2c = 0xffff; t2ll = 0;
  sr = 0; acr = 0; pcr = 0; ifr = 0; ier = 0;
  private t1armed = false; private t2armed = false;
  private ca1 = false; private cb1 = false;
  private listeners: PinListener[] = [];
  private lastA = -1; private lastB = -1; private lastDdr = -1;

  /** External drive on pins configured as inputs (pull-ups read as 1). */
  inputA: () => number = () => 0xff;
  inputB: () => number = () => 0xff;

  constructor(readonly name: string, private readonly regMask = 0x0f) {}

  reset(): void {
    this.orb = this.ora = this.ddra = this.ddrb = 0;
    this.acr = this.pcr = this.ifr = this.ier = this.sr = 0;
    this.t1armed = this.t2armed = false;
    this.emit();
  }

  onPins(l: PinListener): void { this.listeners.push(l); }

  /** Level on port pins as seen from outside: outputs drive, inputs float high. */
  outputPins(port: PortName): number {
    return port === 'A' ? ((this.ora & this.ddra) | (~this.ddra & 0xff)) & 0xff
      : ((this.orb & this.ddrb) | (~this.ddrb & 0xff)) & 0xff;
  }
  /** Level the CPU reads back from the port. */
  private readPins(port: PortName): number {
    if (port === 'A') return ((this.ora & this.ddra) | (this.inputA() & ~this.ddra)) & 0xff;
    return ((this.orb & this.ddrb) | (this.inputB() & ~this.ddrb)) & 0xff;
  }

  private emit(): void {
    const a = this.outputPins('A'), b = this.outputPins('B');
    // A pin turned into an output at the level it floated at still matters to a chip with a pull-down.
    const ddr = (this.ddra << 8) | this.ddrb;
    if (a === this.lastA && b === this.lastB && ddr === this.lastDdr) return;
    this.lastA = a; this.lastB = b; this.lastDdr = ddr;
    for (const l of this.listeners) l(a, b);
  }

  /** Drive CA1. The edge that sets the flag is chosen by PCR bit 0 (1 = rising). */
  setCA1(level: boolean): void {
    if (level === this.ca1) return;
    const rising = level && !this.ca1;
    this.ca1 = level;
    if (rising === ((this.pcr & 0x01) !== 0)) this.ifr |= IRQ_CA1;
  }
  /** Drive CB1. PCR bit 4 picks the active edge. */
  setCB1(level: boolean): void {
    if (level === this.cb1) return;
    const rising = level && !this.cb1;
    this.cb1 = level;
    if (rising === ((this.pcr & 0x10) !== 0)) this.ifr |= IRQ_CB1;
  }

  irq(): boolean { return (this.ifr & this.ier & 0x7f) !== 0; }

  private ifrValue(): number { return this.ifr | (this.irq() ? 0x80 : 0); }

  read(offset: number): number {
    switch (offset & this.regMask & 0x0f) {
      case 0x0: this.ifr &= ~(IRQ_CB1 | IRQ_CB2); return this.readPins('B');
      case 0x1: this.ifr &= ~(IRQ_CA1 | IRQ_CA2); return this.readPins('A');
      case 0x2: return this.ddrb;
      case 0x3: return this.ddra;
      case 0x4: this.ifr &= ~IRQ_T1; return this.t1c & 0xff;
      case 0x5: return (this.t1c >> 8) & 0xff;
      case 0x6: return this.t1l & 0xff;
      case 0x7: return (this.t1l >> 8) & 0xff;
      case 0x8: this.ifr &= ~IRQ_T2; return this.t2c & 0xff;
      case 0x9: return (this.t2c >> 8) & 0xff;
      case 0xa: this.ifr &= ~IRQ_SR; return this.sr;
      case 0xb: return this.acr;
      case 0xc: return this.pcr;
      case 0xd: return this.ifrValue();
      case 0xe: return this.ier | 0x80;
      default: return this.readPins('A'); // $F: port A without handshake
    }
  }

  peek(offset: number): number {
    switch (offset & this.regMask & 0x0f) {
      case 0x0: return this.readPins('B');
      case 0x1: case 0xf: return this.readPins('A');
      case 0x4: return this.t1c & 0xff;
      case 0x8: return this.t2c & 0xff;
      case 0xa: return this.sr;
      default: return this.read(offset);
    }
  }

  write(offset: number, v: number): void {
    switch (offset & this.regMask & 0x0f) {
      case 0x0: this.orb = v; this.ifr &= ~(IRQ_CB1 | IRQ_CB2); break;
      case 0x1: this.ora = v; this.ifr &= ~(IRQ_CA1 | IRQ_CA2); break;
      case 0x2: this.ddrb = v; break;
      case 0x3: this.ddra = v; break;
      case 0x4: case 0x6: this.t1l = (this.t1l & 0xff00) | v; break;
      case 0x5:
        this.t1l = (this.t1l & 0x00ff) | (v << 8);
        this.t1c = this.t1l; this.ifr &= ~IRQ_T1; this.t1armed = true; break;
      case 0x7: this.t1l = (this.t1l & 0x00ff) | (v << 8); this.ifr &= ~IRQ_T1; break;
      case 0x8: this.t2ll = v; break;
      case 0x9: this.t2c = (v << 8) | this.t2ll; this.ifr &= ~IRQ_T2; this.t2armed = true; break;
      case 0xa: this.sr = v; this.ifr &= ~IRQ_SR; break;
      case 0xb: this.acr = v; break;
      case 0xc: this.pcr = v; break;
      case 0xd: this.ifr &= ~v & 0x7f; break;
      case 0xe: if (v & 0x80) this.ier |= v & 0x7f; else this.ier &= ~v & 0x7f; break;
      case 0xf: this.ora = v; break;
    }
    this.emit();
  }

  tick(cycles: number): void {
    this.t1c -= cycles;
    if (this.t1c < 0) {
      if (this.t1armed) {
        this.ifr |= IRQ_T1;
        if (!(this.acr & 0x40)) this.t1armed = false; // one-shot
      }
      if (this.acr & 0x40) {
        const period = this.t1l + 2;
        while (this.t1c < 0) this.t1c += period;
      } else {
        this.t1c &= 0xffff;
      }
    }
    if (!(this.acr & 0x20)) { // T2 counts clock cycles (pulse counting not emulated)
      this.t2c -= cycles;
      if (this.t2c < 0) {
        if (this.t2armed) { this.ifr |= IRQ_T2; this.t2armed = false; }
        this.t2c &= 0xffff;
      }
    }
  }
}
