import type { Device } from './device';

/**
 * W65C51 ACIA. Transmit is instant (the real W65C51 always reports TDRE=1 and
 * needs a software delay); receive is fed from a queue with a gap between bytes.
 */
export class Acia6551 implements Device {
  private rx: number[] = [];
  private data = 0;
  private rdrf = false;
  private overrun = false;
  private wait = 0;
  command = 0;
  control = 0;
  onTransmit: (byte: number) => void = () => {};

  constructor(readonly name: string, private readonly gapCycles: number, private readonly regMask = 0x03) {}

  reset(): void { this.command = 0; this.control = 0; this.rdrf = false; this.overrun = false; }

  /** Queue bytes as if they arrived on the RX line. */
  receive(bytes: Iterable<number>): void { for (const b of bytes) this.rx.push(b & 0xff); }
  pending(): number { return this.rx.length; }
  clearPending(): void { this.rx = []; }

  irq(): boolean {
    // Command bit 0 = DTR (receiver enabled), bit 1 = 1 disables the RX interrupt.
    return this.rdrf && (this.command & 0x01) !== 0 && (this.command & 0x02) === 0;
  }

  private status(): number {
    return (this.irq() ? 0x80 : 0) | 0x10 | (this.rdrf ? 0x08 : 0) | (this.overrun ? 0x04 : 0);
  }

  read(offset: number): number {
    switch (offset & this.regMask & 3) {
      case 0: this.rdrf = false; this.overrun = false; return this.data;
      case 1: return this.status();
      case 2: return this.command;
      default: return this.control;
    }
  }
  peek(offset: number): number {
    switch (offset & this.regMask & 3) {
      case 0: return this.data;
      case 1: return this.status();
      case 2: return this.command;
      default: return this.control;
    }
  }
  write(offset: number, v: number): void {
    switch (offset & this.regMask & 3) {
      case 0: this.onTransmit(v); break;
      case 1: this.command &= 0xe0; this.overrun = false; break; // programmed reset
      case 2: this.command = v; break;
      default: this.control = v; break;
    }
  }

  tick(cycles: number): void {
    if (this.wait > 0) this.wait -= cycles;
    if (this.wait <= 0 && !this.rdrf && this.rx.length) {
      this.data = this.rx.shift()!;
      this.rdrf = true;
      this.wait = this.gapCycles;
    }
  }
}
