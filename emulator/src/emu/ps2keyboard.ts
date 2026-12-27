import type { KeyboardConfig } from './config';
import { num } from './config';
import { IRQ_CA1, IRQ_CB1, Via6522 } from './via6522';

/** PS/2 scan code set 2, keyed by KeyboardEvent.code. `true` = extended (E0 prefix). */
const SET2: Record<string, [number, boolean?]> = {
  KeyA: [0x1c], KeyB: [0x32], KeyC: [0x21], KeyD: [0x23], KeyE: [0x24], KeyF: [0x2b], KeyG: [0x34],
  KeyH: [0x33], KeyI: [0x43], KeyJ: [0x3b], KeyK: [0x42], KeyL: [0x4b], KeyM: [0x3a], KeyN: [0x31],
  KeyO: [0x44], KeyP: [0x4d], KeyQ: [0x15], KeyR: [0x2d], KeyS: [0x1b], KeyT: [0x2c], KeyU: [0x3c],
  KeyV: [0x2a], KeyW: [0x1d], KeyX: [0x22], KeyY: [0x35], KeyZ: [0x1a],
  Digit0: [0x45], Digit1: [0x16], Digit2: [0x1e], Digit3: [0x26], Digit4: [0x25],
  Digit5: [0x2e], Digit6: [0x36], Digit7: [0x3d], Digit8: [0x3e], Digit9: [0x46],
  Backquote: [0x0e], Minus: [0x4e], Equal: [0x55], Backslash: [0x5d], Backspace: [0x66],
  Space: [0x29], Tab: [0x0d], CapsLock: [0x58], Enter: [0x5a], Escape: [0x76],
  ShiftLeft: [0x12], ShiftRight: [0x59], ControlLeft: [0x14], ControlRight: [0x14, true],
  AltLeft: [0x11], AltRight: [0x11, true], MetaLeft: [0x1f, true], MetaRight: [0x27, true],
  BracketLeft: [0x54], BracketRight: [0x5b], Semicolon: [0x4c], Quote: [0x52],
  Comma: [0x41], Period: [0x49], Slash: [0x4a],
  F1: [0x05], F2: [0x06], F3: [0x04], F4: [0x0c], F5: [0x03], F6: [0x0b],
  F7: [0x83], F8: [0x0a], F9: [0x01], F10: [0x09], F11: [0x78], F12: [0x07],
  ArrowUp: [0x75, true], ArrowDown: [0x72, true], ArrowLeft: [0x6b, true], ArrowRight: [0x74, true],
  Insert: [0x70, true], Delete: [0x71, true], Home: [0x6c, true], End: [0x69, true],
  PageUp: [0x7d, true], PageDown: [0x7a, true],
  NumLock: [0x77], NumpadDivide: [0x4a, true], NumpadMultiply: [0x7c], NumpadSubtract: [0x7b],
  NumpadAdd: [0x79], NumpadEnter: [0x5a, true], NumpadDecimal: [0x71],
  Numpad0: [0x70], Numpad1: [0x69], Numpad2: [0x72], Numpad3: [0x7a], Numpad4: [0x6b],
  Numpad5: [0x73], Numpad6: [0x74], Numpad7: [0x6c], Numpad8: [0x75], Numpad9: [0x7d],
};

/** Queue marker for the pause between characters of typed text. */
const PAUSE = -1;

/** US layout: character -> [key code, needs shift]. */
const CHAR_KEYS: Record<string, [string, boolean]> = (() => {
  const m: Record<string, [string, boolean]> = {};
  for (let c = 0; c < 26; c++) {
    const lower = String.fromCharCode(97 + c), code = 'Key' + lower.toUpperCase();
    m[lower] = [code, false]; m[lower.toUpperCase()] = [code, true];
  }
  '0123456789'.split('').forEach(d => { m[d] = ['Digit' + d, false]; });
  ')!@#$%^&*('.split('').forEach((s, d) => { m[s] = ['Digit' + d, true]; });
  const pairs: [string, string, string][] = [
    ['`', '~', 'Backquote'], ['-', '_', 'Minus'], ['=', '+', 'Equal'], ['[', '{', 'BracketLeft'],
    [']', '}', 'BracketRight'], ['\\', '|', 'Backslash'], [';', ':', 'Semicolon'], ["'", '"', 'Quote'],
    [',', '<', 'Comma'], ['.', '>', 'Period'], ['/', '?', 'Slash'],
  ];
  for (const [n, s, code] of pairs) { m[n] = [code, false]; m[s] = [code, true]; }
  m[' '] = ['Space', false]; m['\n'] = ['Enter', false]; m['\r'] = ['Enter', false];
  m['\t'] = ['Tab', false]; m['\b'] = ['Backspace', false];
  return m;
})();

// The ATmega328P PS/2-to-ASCII adapter's lookup tables (index = set-2 scancode).
const ASCII_UNSHIFTED = [
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '\t', '`', 0,
  0, 0, 0, 0, 0, 'q', '1', 0, 0, 0, 'z', 's', 'a', 'w', '2', 0,
  0, 'c', 'x', 'd', 'e', '4', '3', 0, 0, ' ', 'v', 'f', 't', 'r', '5', 0,
  0, 'n', 'b', 'h', 'g', 'y', '6', 0, 0, 0, 'm', 'j', 'u', '7', '8', 0,
  0, ',', 'k', 'i', 'o', '0', '9', 0, 0, '.', '/', 'l', ';', 'p', '-', 0,
  0, 0, "'", 0, '[', '=', 0, 0, 0, 0, '\r', ']', 0, '\\', 0, 0,
  0, 0, 0, 0, 0, 0, '\b', 0, 0, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 27, 0, 0, 0, 0, 0, 0, 0, 0, 0,
].map(c => (typeof c === 'string' ? c.charCodeAt(0) : c));
const ASCII_SHIFTED = [
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, '\t', '~', 0,
  0, 0, 0, 0, 0, 'Q', '!', 0, 0, 0, 'Z', 'S', 'A', 'W', '@', 0,
  0, 'C', 'X', 'D', 'E', '$', '#', 0, 0, ' ', 'V', 'F', 'T', 'R', '%', 0,
  0, 'N', 'B', 'H', 'G', 'Y', '^', 0, 0, 0, 'M', 'J', 'U', '&', '*', 0,
  0, '<', 'K', 'I', 'O', ')', '(', 0, 0, '>', '?', 'L', ':', 'P', '_', 0,
  0, 0, '"', 0, '{', '+', 0, 0, 0, 0, '\r', '}', 0, '|', 0, 0,
  0, 0, 0, 0, 0, 0, '\b', 0, 0, 0, 0, 0, 0, 0, 0, 0,
  0, 0, 0, 0, 0, 0, 27, 0, 0, 0, 0, 0, 0, 0, 0, 0,
].map(c => (typeof c === 'string' ? c.charCodeAt(0) : c));

/**
 * Port of the ATmega328P adapter's loop(): turns set-2 scancodes into the
 * 7-bit ASCII byte it would send to the 6502, or null when it sends nothing.
 */
export class AsciiAdapter {
  private extended = false;
  private breakCode = false;
  private leftShift = false;
  private rightShift = false;
  private capsLock = false;
  private ctrl = false;

  /** forceUpper: send capitals only, whatever Shift and Caps Lock say. */
  constructor(public forceUpper = false) {}

  reset(): void {
    this.extended = this.breakCode = this.leftShift = this.rightShift = this.capsLock = this.ctrl = false;
  }

  feed(code: number): number | null {
    if (code === 0xe0) { this.extended = true; return null; }
    if (code === 0xf0) { this.breakCode = true; return null; }
    if (this.breakCode) {
      if (code === 0x12) this.leftShift = false;
      if (code === 0x59) this.rightShift = false;
      if (code === 0x14) this.ctrl = false;
      this.breakCode = false;
      this.extended = false;
      return null;
    }
    if (code === 0x12) { this.leftShift = true; this.extended = false; return null; }
    if (code === 0x59) { this.rightShift = true; this.extended = false; return null; }
    if (code === 0x14) { this.ctrl = true; this.extended = false; return null; }
    if (code === 0x58) { this.capsLock = !this.capsLock; this.extended = false; return null; }
    if (this.extended) {
      this.extended = false;
      const arrow = ({ 0x75: 0x0b, 0x72: 0x0a, 0x6b: 0x1c, 0x74: 0x0c } as Record<number, number>)[code];
      return arrow ?? null;
    }
    if (code >= 128) return null;
    const shift = this.leftShift || this.rightShift;
    let ascii = (shift ? ASCII_SHIFTED : ASCII_UNSHIFTED)[code];
    if (!shift && this.capsLock && ascii >= 0x61 && ascii <= 0x7a) ascii -= 32;
    if (this.forceUpper && ascii >= 0x61 && ascii <= 0x7a) ascii -= 32;
    if (this.ctrl && ((ascii >= 0x61 && ascii <= 0x7a) || (ascii >= 0x41 && ascii <= 0x5a))) ascii &= 0x1f;
    return ascii ? ascii & 0x7f : null;
  }
}

/**
 * PS/2 keyboard behind a parallel interface: each scancode byte is placed on a
 * VIA port and announced with a pulse on CA1/CB1. The next byte waits until the
 * CPU acknowledges the last one (clears the flag), like a one-byte latch would.
 *
 * In "ascii" mode the scancodes go through the ATmega adapter instead: it
 * decodes them itself, leaves the ASCII byte on the port and pulses the strobe
 * for each character, with no handshake, as a real key press arrives (one
 * scancode byte every `byteGapMicros`).
 *
 * In "ps2" mode the keyboard's two wires go straight to the VIA: the clock to
 * CA1/CB1, the data to one port pin. A scancode byte is 11 bits (start, 8 data,
 * odd parity, stop), and each bit is there while the clock is low.
 */
export class Ps2Keyboard {
  /** Scancode bytes to send; PAUSE marks the gap between typed characters. */
  private queue: number[] = [];
  private readonly typeGapCycles: number;
  private current = 0xff;
  private waitingAck = false;
  private waitCycles = 0;
  private readonly gapCycles: number;
  private readonly timeoutCycles: number;
  private readonly flag: number;
  private readonly enableMask: number;
  private readonly adapter: AsciiAdapter | null;

  constructor(private readonly via: Via6522, private readonly cfg: KeyboardConfig, clockHz: number) {
    this.gapCycles = Math.round((cfg.byteGapMicros * clockHz) / 1e6);
    this.typeGapCycles = Math.round((cfg.typeGapMicros * clockHz) / 1e6);
    this.timeoutCycles = Math.round((cfg.ackTimeoutMicros * clockHz) / 1e6);
    this.flag = cfg.interrupt === 'CA1' ? IRQ_CA1 : IRQ_CB1;
    this.enableMask = num(cfg.enableMask, 0);
    this.adapter = cfg.mode === 'ascii' ? new AsciiAdapter(cfg.upperCase === true) : null;
    this.halfCycles = Math.round((40 * clockHz) / 1e6);
    this.dataPin = num(cfg.dataPin, 0x01);
    if (cfg.mode === 'ps2') this.setClock(true);
    const drive = () => (this.enabled() ? this.current : 0xff);
    if (cfg.dataPort === 'A') via.inputA = drive; else via.inputB = drive;
  }

  /** The ROM switch is on this bank: with `upperCase` naming a bank, capitals only there. */
  romBank(bank: string): void {
    if (this.adapter && typeof this.cfg.upperCase === 'string') this.adapter.forceUpper = this.cfg.upperCase === bank;
  }

  // "ps2" mode
  /** Half a period of the keyboard's clock (12.5 kHz). */
  private readonly halfCycles: number;
  private readonly dataPin: number;
  /** The bits of the byte on its way, and how many half periods of it are done. */
  private frame: number[] = [];
  private half = 0;

  private setClock(level: boolean): void {
    if (this.cfg.interrupt === 'CA1') this.via.setCA1(level); else this.via.setCB1(level);
  }
  private setData(bit: number): void { this.current = bit ? 0xff : 0xff & ~this.dataPin; }

  private tickWires(cycles: number): void {
    this.waitCycles -= cycles;
    while (this.waitCycles <= 0) {
      if (!this.frame.length) {
        if (!this.queue.length) { this.waitCycles = 0; return; }
        const next = this.queue.shift()!;
        if (next === PAUSE) { this.waitCycles += this.typeGapCycles; continue; }
        const bits = Array.from({ length: 8 }, (_, i) => (next >> i) & 1);
        this.frame = [0, ...bits, 1 ^ bits.reduce((a, b) => a ^ b), 1];
        this.half = 0;
      }
      // Even: the clock goes high and the next bit is put on the data wire. Odd: the clock falls.
      const bit = this.half >> 1;
      this.setClock(!(this.half & 1));
      if (bit === this.frame.length) {
        this.frame = [];
        this.setData(1);
        this.waitCycles += Math.max(this.halfCycles, this.gapCycles - 22 * this.halfCycles);
      } else {
        if (!(this.half & 1)) this.setData(this.frame[bit]);
        this.half++;
        this.waitCycles += this.halfCycles;
      }
    }
  }

  private enabled(): boolean {
    if (!this.cfg.enablePort || !this.enableMask) return true;
    const asserted = (this.via.outputPins(this.cfg.enablePort) & this.enableMask) !== 0;
    return this.cfg.enableActiveHigh === false ? !asserted : asserted;
  }

  /** Bytes the keyboard sends for a make (down) or break (up) of a key. */
  static scancodes(code: string, down: boolean, extendedPrefix = true): number[] | null {
    const k = SET2[code];
    if (!k) return null;
    const [sc, ext] = k;
    const out: number[] = [];
    if (ext && extendedPrefix) out.push(0xe0);
    if (!down) out.push(0xf0);
    out.push(sc);
    return out;
  }

  key(code: string, down: boolean): boolean {
    const bytes = Ps2Keyboard.scancodes(code, down, this.cfg.extendedPrefix);
    if (!bytes) return false;
    this.queue.push(...bytes);
    return true;
  }

  /** Type text as key presses (US layout), adding Shift where needed. */
  type(text: string): void {
    for (const ch of text.replace(/\r\n/g, '\n')) {
      const k = CHAR_KEYS[ch];
      if (!k) continue;
      const [code, shift] = k;
      if (shift) this.key('ShiftLeft', true);
      this.key(code, true);
      this.key(code, false);
      if (shift) this.key('ShiftLeft', false);
      // Like a person typing: give the ROM time to take each character.
      if (this.typeGapCycles > 0) this.queue.push(PAUSE);
    }
  }

  pending(): number { return this.queue.filter(b => b !== PAUSE).length; }
  clear(): void {
    this.queue = []; this.waitingAck = false; this.adapter?.reset();
    if (this.cfg.mode === 'ps2') { this.frame = []; this.setData(1); this.setClock(true); }
  }
  get mode(): KeyboardConfig['mode'] { return this.cfg.mode; }

  private strobe(): void {
    // Pulse the strobe line; the VIA latches whichever edge PCR selects.
    if (this.cfg.interrupt === 'CA1') { this.via.setCA1(true); this.via.setCA1(false); }
    else { this.via.setCB1(true); this.via.setCB1(false); }
  }

  tick(cycles: number): void {
    if (this.cfg.mode === 'ps2') { this.tickWires(cycles); return; }
    if (this.waitCycles > 0) this.waitCycles -= cycles;
    if (this.adapter) {
      // One PS/2 byte reaches the adapter every byteGapMicros; it answers at once.
      if (this.waitCycles > 0 || !this.queue.length) return;
      const next = this.queue.shift()!;
      if (next === PAUSE) { this.waitCycles = this.typeGapCycles; return; }
      const ascii = this.adapter.feed(next);
      this.waitCycles = this.gapCycles;
      if (ascii !== null) { this.current = ascii; this.strobe(); }
      return;
    }
    if (this.waitingAck) {
      if (!(this.via.ifr & this.flag)) { this.waitingAck = false; this.waitCycles = this.gapCycles; }
      else if (this.waitCycles <= 0) { this.waitingAck = false; this.waitCycles = this.gapCycles; } // timed out
      return;
    }
    if (this.waitCycles > 0 || !this.queue.length) return;
    const next = this.queue.shift()!;
    if (next === PAUSE) { this.waitCycles = this.typeGapCycles; return; }
    this.current = next;
    this.strobe();
    this.waitingAck = true;
    this.waitCycles = this.timeoutCycles;
  }
}
