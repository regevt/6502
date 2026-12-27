/** Something mapped into the address space. Offsets are relative to the region start. */
export interface Device {
  readonly name: string;
  read(offset: number): number;
  write(offset: number, value: number): void;
  /** Read without side effects, for the debugger. */
  peek(offset: number): number;
  tick?(cycles: number): void;
  irq?(): boolean;
  reset?(): void;
}

export class Ram implements Device {
  readonly data: Uint8Array;
  /** `init` is a fill byte, or null for random contents like real SRAM at power-up. */
  constructor(readonly name: string, size: number, init: number | null = null) {
    this.data = new Uint8Array(size);
    if (init === null) for (let i = 0; i < size; i++) this.data[i] = (Math.random() * 256) | 0;
    else this.data.fill(init);
  }
  read(o: number) { return this.data[o]; }
  write(o: number, v: number) { this.data[o] = v; }
  peek(o: number) { return this.data[o]; }
}

/** ROM, optionally with several banks of which one is visible (a bank-select switch). */
export class Rom implements Device {
  readonly banks: Map<string, Uint8Array>;
  bank: string;
  /** The bank a reset selects: where the switch is. */
  home: string;
  data: Uint8Array;
  constructor(readonly name: string, banks: Uint8Array | Map<string, Uint8Array>, bank?: string) {
    this.banks = banks instanceof Map ? banks : new Map([['', banks]]);
    this.bank = bank ?? this.banks.keys().next().value!;
    this.home = this.bank;
    this.data = this.banks.get(this.bank)!;
  }
  /** The other bank appears immediately, as on the real board. */
  selectBank(bank: string): void {
    const d = this.banks.get(bank);
    if (!d) throw new Error(`ROM ${this.name} has no bank "${bank}"`);
    this.bank = bank;
    this.data = d;
  }
  read(o: number) { return o < this.data.length ? this.data[o] : 0xff; }
  write() { /* writes to ROM are ignored */ }
  peek(o: number) { return this.read(o); }
}

/**
 * The Pico board's bus interface. It only latches writes (`offset` is relative
 * to the region start); reads see `fill`. With the video chip it also counts
 * cycles for the video timing and drives /IRQ.
 */
export class PicoPort implements Device {
  onWrite: (v: number, offset: number) => void = () => {};
  onTick: ((cycles: number) => void) | null = null;
  onIrq: (() => boolean) | null = null;
  constructor(readonly name: string, private readonly fill: number) {}
  read() { return this.fill; }
  write(o: number, v: number) { this.onWrite(v & 0xff, o); }
  peek() { return this.fill; }
  tick(cycles: number) { this.onTick?.(cycles); }
  irq() { return this.onIrq?.() ?? false; }
}

export class NullDevice implements Device {
  constructor(readonly name: string, private readonly fill: number) {}
  read() { return this.fill; }
  write() {}
  peek() { return this.fill; }
}
