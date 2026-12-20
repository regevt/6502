import type { PortName } from './config';
import type { Via6522 } from './via6522';

/** Where the card's SPI lines meet the VIA (bit masks on one port). */
export interface SdPins {
  port: PortName;
  cs: number;   // chip select, active low (6502 output)
  clk: number;  // SPI clock (6502 output)
  mosi: number; // card DI (6502 output)
  miso: number; // card DO (6502 input)
}

export interface SdLogEntry { cmd: string; arg: number; response: string }

const BLOCK = 512;

/** CRC7 used by SD commands (polynomial x^7 + x^3 + 1). */
export function crc7(bytes: ArrayLike<number>): number {
  let crc = 0;
  for (let i = 0; i < bytes.length; i++) {
    let b = bytes[i];
    for (let bit = 0; bit < 8; bit++) {
      crc <<= 1;
      if ((b ^ crc) & 0x80) crc ^= 0x09;
      b <<= 1;
    }
    crc &= 0x7f;
  }
  return crc;
}

/** CRC16-CCITT of a data block, as the card sends after it. */
function crc16(data: Uint8Array): number {
  let crc = 0;
  for (const b of data) {
    crc ^= b << 8;
    for (let i = 0; i < 8; i++) crc = crc & 0x8000 ? ((crc << 1) ^ 0x1021) & 0xffff : (crc << 1) & 0xffff;
  }
  return crc;
}

/**
 * An SD card in SPI mode, bit-banged through VIA pins (SPI mode 0: the card
 * samples MOSI on the rising clock edge and changes MISO on the falling edge).
 *
 * Commands: CMD0, CMD8, CMD9, CMD10, CMD12, CMD13, CMD16, CMD17, CMD18, CMD24,
 * CMD25, CMD55, CMD58, CMD59, ACMD41 (and other ACMDs answered with R1).
 * The response (R1 and the rest) comes one byte after the command, as most
 * cards do. Only CMD0 and CMD8 have their CRC checked, like a real card with
 * CRC checking off. Blocks come from and go to `image`; `onWrite` reports
 * each written block so it can be saved.
 */
export class SdCard {
  /** Card contents, or null when no card is inserted. */
  image: Uint8Array | null = null;
  /** SDHC/SDXC (block addresses, CCS=1) or SDSC (byte addresses). */
  sdhc = true;
  /** How many ACMD41 calls answer "still initialising" before the card is ready. */
  initPolls = 1;
  onWrite: (offset: number, data: Uint8Array) => void = () => {};
  readonly log: SdLogEntry[] = [];

  private selected = false;
  private clk = false;
  private inByte = 0;
  private inBits = 0;
  private outByte = 0xff;
  /** Bits of outByte already clocked out (sampled by the host). */
  private outBits = 0;
  /** outByte is on MISO but no clock has taken a bit of it yet. */
  private fresh = false;
  private misoLevel = true;
  private out: number[] = [];

  private cmd: number[] = [];
  private idle = true;
  private appCmd = false;
  private acmd41Count = 0;
  private spiMode = false;

  // Data phases
  private reading: { next: number; multi: boolean } | null = null;
  private writing: { addr: number; multi: boolean; buf: Uint8Array | null; pos: number; crcLeft: number } | null = null;

  constructor(private readonly via: Via6522, private readonly pins: SdPins) {
    const port = pins.port;
    const prev = port === 'A' ? via.inputA : via.inputB;
    const drive = () => {
      const level = this.selected && this.image ? this.misoLevel : true; // released DO floats high
      return (prev() & ~pins.miso) | (level ? pins.miso : 0);
    };
    if (port === 'A') via.inputA = drive; else via.inputB = drive;
    via.onPins((a, b) => this.pinsChanged(port === 'A' ? a : b));
  }

  /** Power cycle (card removed and put back). */
  powerOn(): void {
    this.idle = true; this.appCmd = false; this.acmd41Count = 0; this.spiMode = false;
    this.cmd = []; this.out = []; this.reading = null; this.writing = null;
    this.inBits = 0; this.outBits = 0; this.fresh = false; this.misoLevel = true;
  }

  get blocks(): number { return this.image ? Math.floor(this.image.length / BLOCK) : 0; }
  get state(): string {
    if (!this.image) return 'no card';
    return `${(this.image.length / 1048576).toFixed(1)} MB ${this.sdhc ? 'SDHC' : 'SDSC'}, ` +
      (this.idle ? (this.spiMode ? 'initialising' : 'waiting for CMD0') : 'ready') + (this.selected ? ', selected' : '');
  }

  private pinsChanged(levels: number): void {
    const selected = (levels & this.pins.cs) === 0;
    if (selected !== this.selected) {
      this.selected = selected;
      if (selected) { this.inBits = 0; this.outBits = 0; this.loadOut(); }
    }
    const clk = (levels & this.pins.clk) !== 0;
    if (clk === this.clk) return;
    this.clk = clk;
    if (!this.selected) return;
    if (clk) {
      // Rising edge: the host has the MISO bit; sample MOSI.
      this.fresh = false;
      if (++this.outBits === 8) this.outBits = 0;
      this.inByte = ((this.inByte << 1) | ((levels & this.pins.mosi) ? 1 : 0)) & 0xff;
      if (++this.inBits === 8) { this.inBits = 0; this.byteIn(this.inByte); }
    } else {
      // Falling edge: next bit out. A new byte starts after every 8 clocks,
      // unless one was just put on MISO by chip select.
      if (this.outBits === 0) { if (!this.fresh) this.loadOut(); }
      else this.misoLevel = ((this.outByte >> (7 - this.outBits)) & 1) === 1;
    }
  }

  /** Put the MSB of the next byte to send on MISO. */
  private loadOut(): void {
    this.outByte = this.nextOut();
    this.misoLevel = (this.outByte & 0x80) !== 0;
    this.outBits = 0;
    this.fresh = true;
  }

  private nextOut(): number {
    if (this.out.length) return this.out.shift()!;
    if (this.reading) { this.queueReadBlock(); return this.out.length ? this.out.shift()! : 0xff; }
    return 0xff;
  }

  private byteIn(b: number): void {
    if (this.writing) { this.writeByte(b); return; }
    if (this.cmd.length === 0) {
      if ((b & 0xc0) !== 0x40) return; // not a command start: fill byte
      this.cmd.push(b);
      return;
    }
    this.cmd.push(b);
    if (this.cmd.length === 6) {
      const c = this.cmd;
      this.cmd = [];
      this.command(c);
    }
  }

  private r1(extra = 0): number { return (this.idle ? 0x01 : 0x00) | extra; }

  private respond(bytes: number[], name: string, arg: number): void {
    // One fill byte (NCR) before the response.
    this.out.push(0xff, ...bytes);
    this.log.push({ cmd: name, arg, response: bytes.map(x => x.toString(16).padStart(2, '0')).join(' ') });
    if (this.log.length > 200) this.log.splice(0, this.log.length - 200);
  }

  private command(c: number[]): void {
    const index = c[0] & 0x3f;
    const arg = ((c[1] << 24) | (c[2] << 16) | (c[3] << 8) | c[4]) >>> 0;
    const crcOk = (c[5] >> 1) === crc7(c.slice(0, 5));
    const app = this.appCmd;
    this.appCmd = false;
    const name = `${app ? 'ACMD' : 'CMD'}${index}`;

    if (!this.image) return; // no card: nothing answers
    if (!this.spiMode && index !== 0) return; // still in SD mode until CMD0 with CS low

    if (app) {
      if (index === 41) {
        this.acmd41Count++;
        if (this.acmd41Count > this.initPolls) this.idle = false;
        this.respond([this.r1()], name, arg);
      } else this.respond([this.r1()], name, arg);
      return;
    }

    switch (index) {
      case 0:
        if (!crcOk) { this.respond([this.r1(0x08)], name, arg); return; }
        this.spiMode = true; this.idle = true; this.acmd41Count = 0;
        this.reading = null; this.writing = null; this.out = [];
        this.respond([0x01], name, arg);
        return;
      case 8:
        if (!crcOk) { this.respond([this.r1(0x08)], name, arg); return; }
        this.respond([this.r1(), 0x00, 0x00, (arg >> 8) & 0x0f, arg & 0xff], name, arg);
        return;
      case 9: this.respond([this.r1(), 0xff, 0xfe, ...this.csd(), 0xff, 0xff], name, arg); return;
      case 10: this.respond([this.r1(), 0xff, 0xfe, ...this.cid(), 0xff, 0xff], name, arg); return;
      case 12:
        this.reading = null; this.out = [];
        this.respond([0xff, this.r1(), 0x00, 0x00, 0xff], name, arg); // stuff byte, R1, short busy
        return;
      case 13: this.respond([this.r1(), 0x00], name, arg); return;
      case 16: this.respond([this.r1(arg === BLOCK || this.sdhc ? 0 : 0x40)], name, arg); return;
      case 55: this.appCmd = true; this.respond([this.r1()], name, arg); return;
      case 58: this.respond([this.r1(), this.idle ? 0x80 : (this.sdhc ? 0xc0 : 0x80), 0xff, 0x80, 0x00], name, arg); return;
      case 59: this.respond([this.r1()], name, arg); return;
      case 17: case 18: {
        const block = this.blockOf(arg);
        if (this.idle || block < 0) { this.respond([this.r1(this.idle ? 0x04 : 0x40)], name, arg); return; }
        this.respond([0x00], name, arg);
        this.reading = { next: block, multi: index === 18 };
        return;
      }
      case 24: case 25: {
        const block = this.blockOf(arg);
        if (this.idle || block < 0) { this.respond([this.r1(this.idle ? 0x04 : 0x40)], name, arg); return; }
        this.respond([0x00], name, arg);
        this.writing = { addr: block * BLOCK, multi: index === 25, buf: null, pos: 0, crcLeft: 0 };
        return;
      }
      default:
        this.respond([this.r1(0x04)], name, arg); // illegal command
    }
  }

  /** Block number for a read/write argument, or -1 when out of range. */
  private blockOf(arg: number): number {
    const block = this.sdhc ? arg : arg % BLOCK === 0 ? arg / BLOCK : -1;
    return block >= 0 && block < this.blocks ? block : -1;
  }

  /** Queue the next block of a read: a little access time, token, data, CRC. */
  private queueReadBlock(): void {
    const r = this.reading!;
    if (r.next >= this.blocks) { this.reading = null; this.out.push(0x09); return; } // data error token: out of range
    const data = this.image!.subarray(r.next * BLOCK, (r.next + 1) * BLOCK);
    const crc = crc16(data);
    this.out.push(0xff, 0xfe, ...data, crc >> 8, crc & 0xff);
    r.next++;
    if (!r.multi) this.reading = null;
  }

  private writeByte(b: number): void {
    const w = this.writing!;
    if (!w.buf) {
      if (b === 0xfe || (w.multi && b === 0xfc)) { w.buf = new Uint8Array(BLOCK); w.pos = 0; return; }
      if (w.multi && b === 0xfd) { this.writing = null; this.out.push(0xff, 0x00, 0x00, 0xff); return; } // stop token, busy
      if (!w.multi && b !== 0xff) this.writing = null;
      return; // fill bytes before the token
    }
    if (w.pos < BLOCK) { w.buf[w.pos++] = b; if (w.pos === BLOCK) w.crcLeft = 2; return; }
    if (--w.crcLeft > 0) return;
    // Block and CRC received: store it, answer "data accepted", then busy.
    const block = w.addr / BLOCK;
    const ok = block < this.blocks;
    if (ok) { this.image!.set(w.buf, w.addr); this.onWrite(w.addr, w.buf); }
    this.log.push({ cmd: 'write', arg: block, response: ok ? 'accepted' : 'out of range' });
    this.out.push(ok ? 0x05 : 0x0d, 0x00, 0x00, 0x00, 0xff);
    if (w.multi && ok) { w.addr += BLOCK; w.buf = null; } else this.writing = null;
  }

  /** CSD register (version 2.0 for SDHC, 1.0 for SDSC), with CRC. */
  private csd(): number[] {
    const r = new Array<number>(16).fill(0);
    if (this.sdhc) {
      const cSize = Math.max(0, Math.floor(this.blocks / 1024) - 1); // (C_SIZE+1) * 512 KB
      r[0] = 0x40; r[1] = 0x0e; r[2] = 0x00; r[3] = 0x32; r[4] = 0x5b; r[5] = 0x59;
      r[7] = (cSize >> 16) & 0x3f; r[8] = (cSize >> 8) & 0xff; r[9] = cSize & 0xff;
      r[10] = 0x7f; r[11] = 0x80; r[12] = 0x0a; r[13] = 0x40; r[14] = 0x00;
    } else {
      // READ_BL_LEN 9, C_SIZE_MULT 7 (x512): capacity = (C_SIZE+1) * 512 * 512
      const cSize = Math.max(0, Math.min(4095, Math.floor(this.blocks / 512) - 1));
      r[0] = 0x00; r[1] = 0x26; r[2] = 0x00; r[3] = 0x32; r[4] = 0x5f; r[5] = 0x59;
      r[6] = 0x80 | ((cSize >> 10) & 0x03); r[7] = (cSize >> 2) & 0xff; r[8] = ((cSize & 3) << 6) | 0x3f;
      r[9] = 0xff | 0x03; r[10] = 0x80 | 0x7f; r[11] = 0x80; r[12] = 0x0a; r[13] = 0x40;
    }
    r[15] = (crc7(r.slice(0, 15)) << 1) | 1;
    return r;
  }

  /** CID register: an emulator's identity, with CRC. */
  private cid(): number[] {
    const r = [0x03, 0x45, 0x4d, ...[...'EMU65'].map(c => c.charCodeAt(0)), 0x10, 0x00, 0x00, 0x00, 0x01, 0x01, 0x63, 0];
    r[15] = (crc7(r.slice(0, 15)) << 1) | 1;
    return r;
  }
}
