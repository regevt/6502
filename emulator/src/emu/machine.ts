import { CPU65C02 } from './cpu65c02';
import { Acia6551 } from './acia6551';
import { Ay38910 } from './ay38910';
import { MachineConfig, num, hex4 } from './config';
import { Device, NullDevice, PicoPort, Ram, Rom } from './device';
import { Ps2Keyboard } from './ps2keyboard';
import { Terminal } from './terminal';
import { PicoVga } from './picovga';
import { VideoChip } from './videochip';
import { Via6522 } from './via6522';
import { SdCard } from './sdcard';

/** Loads a file named in the config (path relative to the config file). */
export type FileLoader = (path: string) => Uint8Array;

export interface MappedRegion {
  name: string;
  type: string;
  start: number;
  end: number;
  device: Device;
}

export type StopReason = 'breakpoint' | 'stepover' | 'step' | 'stopped' | 'budget';

export class Machine {
  readonly cpu: CPU65C02;
  readonly regions: MappedRegion[] = [];
  readonly devices = new Map<string, Device>();
  /** The Pico VGA console. It is not on the 6502 reset line, so reset() leaves it alone. */
  readonly vga?: PicoVga;
  /** The planned video chip around the console (vga.videoChip). Like the console, not on the reset line. */
  readonly video?: VideoChip;
  readonly serialTerm: Terminal;
  readonly keyboard?: Ps2Keyboard;
  readonly acia?: Acia6551;
  /** The SD card socket. The card isn't on the reset line: Reset leaves it as it is. */
  readonly sd?: SdCard;
  /** The AY-3-8910 sound chip. */
  readonly sound?: Ay38910;
  /** A block the 6502 wrote to the SD card (offset into the image). */
  onSdWrite: (offset: number, data: Uint8Array) => void = () => {};
  readonly breakpoints = new Set<number>();
  /** Called for every byte the VGA board latches and every byte the ACIA sends. */
  onVgaByte: (b: number) => void = () => {};
  onSerialByte: (b: number) => void = () => {};

  /** The 6502 or a reset changed a ROM bank. */
  onBankChange: () => void = () => {};
  /** Writes to these addresses select a ROM bank. */
  private readonly bankSelects: { from: number; to: number; rom: Rom; bank: string }[] = [];

  private readonly map: Int16Array = new Int16Array(0x10000).fill(-1);
  private readonly mapBase = new Uint16Array(0x10000);
  private readonly tickers: Device[] = [];
  private readonly irqSources: Device[] = [];
  private readonly unmapped: number;
  private ignoreBreakAt = -1;
  /**
   * Step over: stop when PC reaches `addr` with the stack back at `sp` or above
   * (so a recursive call to the same routine doesn't stop it early). Null when off.
   */
  stepOverTo: { addr: number; sp: number } | null = null;
  /**
   * A debugger's step (by source line, step out...): asked before each
   * instruction, stops the run when it returns true. Null when off.
   */
  stopWhen: (() => boolean) | null = null;

  /** loadOptional returns null for a file that isn't there (an SD image not inserted). */
  constructor(readonly config: MachineConfig, loadFile: FileLoader, loadOptional?: (path: string) => Uint8Array | null) {
    this.unmapped = num(config.unmappedValue, 0xff);
    const clock = config.clockHz;

    config.regions.forEach((r, idx) => {
      const start = num(r.start), end = num(r.end), size = end - start + 1;
      const name = r.name ?? `${r.type}${idx}`;
      let dev: Device;
      switch (r.type) {
        case 'ram': dev = new Ram(name, size, r.init === undefined || r.init === 'random' ? null : num(r.init) & 0xff); break;
        case 'rom': {
          if (!r.file) throw new Error(`ROM region ${name} needs a "file"`);
          const image = loadFile(r.file);
          const slice = (off: number) => {
            if (off >= image.length) throw new Error(`ROM ${name}: offset ${hex4(off)} is past the end of ${r.file} (${image.length} bytes)`);
            return image.slice(off, off + size);
          };
          if (r.banks) {
            const banks = new Map(Object.entries(r.banks).map(([b, off]) => [b, slice(num(off))] as [string, Uint8Array]));
            const rom = dev = new Rom(name, banks, r.bank);
            for (const [bank, [from, to]] of Object.entries(r.bankSelect ?? {})) this.bankSelects.push({ from: num(from), to: num(to), rom, bank });
          } else dev = new Rom(name, slice(num(r.offset, 0)));
          break;
        }
        case 'via': dev = new Via6522(name, num(r.registerMask, 0x0f)); break;
        case 'acia': dev = new Acia6551(name, Math.round(((config.serial?.charGapMicros ?? 600) * clock) / 1e6), num(r.registerMask, 0x03)); break;
        case 'null': dev = new NullDevice(name, num(r.fill, 0xff)); break;
        case 'pico': dev = new PicoPort(name, num(r.fill, 0xff)); break;
        default: throw new Error(`Unknown region type "${(r as { type: string }).type}"`);
      }
      // Later regions win where they overlap earlier ones.
      const slot = this.regions.length;
      this.regions.push({ name, type: r.type, start, end, device: dev });
      this.devices.set(name, dev);
      for (let a = start; a <= end; a++) { this.map[a] = slot; this.mapBase[a] = start; }
      if (dev.tick) this.tickers.push(dev);
      if (dev.irq) this.irqSources.push(dev);
    });

    const bus = {
      read: (a: number) => {
        const s = this.map[a];
        return s < 0 ? this.unmapped : this.regions[s].device.read(a - this.mapBase[a]);
      },
      write: (a: number, v: number) => {
        const s = this.map[a];
        if (s >= 0) this.regions[s].device.write(a - this.mapBase[a], v);
        else for (const b of this.bankSelects) if (a >= b.from && a <= b.to) this.showBank(b.rom, b.bank);
      },
    };
    this.cpu = new CPU65C02(bus);

    if (config.vga) {
      const v = config.vga;
      const term = new PicoVga({ font: v.font, bootScreen: v.bootScreen, cr2crlf: v.cr2crlf, lf2crlf: v.lf2crlf });
      this.vga = term;
      if (v.region) {
        const port = this.devices.get(v.region);
        if (!(port instanceof PicoPort)) throw new Error(`vga.region "${v.region}" is not a pico region`);
        if (v.videoChip) {
          const chip = new VideoChip(term, clock, { output: v.output, rgb333: v.rgb333 ?? true });
          this.video = chip;
          chip.onConsoleByte = byte => this.onVgaByte(byte);
          port.onWrite = (byte, offset) => chip.write(offset & 3, byte);
          port.onTick = c => chip.tick(c);
          port.onIrq = () => chip.irq();
        } else {
          port.onWrite = byte => { term.handleByte(byte); this.onVgaByte(byte); };
        }
      } else {
      const via = this.viaNamed(v.via!, 'vga');
      const mask = num(v.strobeMask);
      let last = (via.outputPins(v.strobePort) & mask) !== 0;
      via.onPins((a, b) => {
        const level = ((v.strobePort === 'A' ? a : b) & mask) !== 0;
        const edge = v.edge === 'rising' ? level && !last : !level && last;
        last = level;
        if (edge) {
          const byte = v.dataPort === 'A' ? a : b;
          term.handleByte(byte);
          this.onVgaByte(byte);
        }
      });
      }
    }

    if (config.keyboard) {
      const via = this.viaNamed(config.keyboard.via, 'keyboard');
      this.keyboard = new Ps2Keyboard(via, config.keyboard, clock);
      for (const d of this.devices.values()) if (d instanceof Rom && d.banks.size > 1) this.keyboard.romBank(d.bank);
    }

    if (config.sdcard) {
      const s = config.sdcard;
      const sd = new SdCard(this.viaNamed(s.via, 'sdcard'), {
        port: s.port, cs: num(s.cs), clk: num(s.clk), mosi: num(s.mosi), miso: num(s.miso),
      });
      sd.sdhc = s.sdhc;
      sd.initPolls = s.initPolls;
      if (s.image) sd.image = loadOptional?.(s.image) ?? null;
      sd.onWrite = (off, data) => this.onSdWrite(off, data);
      this.sd = sd;
    }

    if (config.sound) {
      const s = config.sound;
      this.sound = new Ay38910(this.viaNamed(s.via, 'sound'), {
        dataPort: s.dataPort, controlPort: s.controlPort, bdir: num(s.bdir), bc1: num(s.bc1),
      }, clock);
    }

    this.serialTerm = new Terminal({ cols: 80, rows: 30, backspace: 'erase', lfImpliesCr: false, scrollback: 5000 });
    if (config.serial) {
      const dev = this.devices.get(config.serial.acia);
      if (!(dev instanceof Acia6551)) throw new Error(`serial.acia "${config.serial.acia}" is not an ACIA region`);
      this.acia = dev;
      dev.onTransmit = b => { this.serialTerm.write(b); this.onSerialByte(b); };
    }
  }

  private viaNamed(name: string, section: string): Via6522 {
    const dev = this.devices.get(name);
    if (!(dev instanceof Via6522)) throw new Error(`${section}.via "${name}" is not a VIA region`);
    return dev;
  }

  reset(): void {
    for (const { rom } of this.bankSelects) this.showBank(rom, rom.home);
    for (const r of this.regions) r.device.reset?.();
    this.sound?.reset();
    this.keyboard?.clear();
    this.cpu.reset();
  }

  /** Read without side effects (for the debugger). */
  peek(a: number): number {
    a &= 0xffff;
    const s = this.map[a];
    return s < 0 ? this.unmapped : this.regions[s].device.peek(a - this.mapBase[a]);
  }

  /** Write straight into RAM/ROM backing store (for loading programs). */
  poke(a: number, v: number): boolean {
    a &= 0xffff;
    const s = this.map[a];
    if (s < 0) return false;
    const dev = this.regions[s].device;
    if (dev instanceof Ram || dev instanceof Rom) { dev.data[a - this.mapBase[a]] = v & 0xff; return true; }
    dev.write(a - this.mapBase[a], v);
    return true;
  }

  regionAt(a: number): MappedRegion | undefined {
    const s = this.map[a & 0xffff];
    return s < 0 ? undefined : this.regions[s];
  }

  /** Executes one instruction and advances every device by the cycles it took. */
  step(): number {
    const cpu = this.cpu;
    let irq = false;
    for (const d of this.irqSources) if (d.irq!()) { irq = true; break; }
    cpu.irqLine = irq;
    const c = cpu.step();
    for (const d of this.tickers) d.tick!(c);
    this.keyboard?.tick(c);
    this.sound?.tick(c);
    return c;
  }

  /** Runs for up to `budget` cycles. Stops early at a breakpoint or STP. */
  run(budget: number): StopReason {
    const end = this.cpu.cycles + budget;
    const bps = this.breakpoints;
    while (this.cpu.cycles < end) {
      const pc = this.cpu.pc;
      const so = this.stepOverTo;
      if (so && pc === so.addr && this.cpu.sp >= so.sp) { this.stepOverTo = null; return 'stepover'; }
      const sw = this.stopWhen;
      if (sw && sw()) { this.stopWhen = null; return 'step'; }
      if (bps.size && bps.has(pc) && pc !== this.ignoreBreakAt) { this.ignoreBreakAt = pc; this.stepOverTo = null; this.stopWhen = null; return 'breakpoint'; }
      this.ignoreBreakAt = -1;
      if (this.cpu.stopped) return 'stopped';
      this.step();
    }
    return 'budget';
  }

  /** ROM regions that have a bank switch. */
  romBanks(): { region: string; banks: string[]; bank: string }[] {
    return this.regions.filter(r => r.device instanceof Rom && r.device.banks.size > 1)
      .map(r => { const d = r.device as Rom; return { region: r.name, banks: [...d.banks.keys()], bank: d.bank }; });
  }

  /** Set a ROM bank switch. The new bank is visible at once; reset the CPU to boot from it. */
  selectRomBank(region: string, bank: string): void {
    const d = this.devices.get(region);
    if (!(d instanceof Rom)) throw new Error(`${region} is not a ROM`);
    d.selectBank(bank);
    d.home = bank;
    this.keyboard?.romBank(bank);
  }

  private showBank(rom: Rom, bank: string): void {
    if (rom.bank === bank) return;
    rom.selectBank(bank);
    this.keyboard?.romBank(bank);
    this.onBankChange();
  }

  /** Lets execution continue past a breakpoint the PC is sitting on. */
  resumeFromBreak(): void { this.ignoreBreakAt = this.cpu.pc; }
}
