// Emulation of the JJ6502 Pico console firmware (Software/pico-code/pico_core in
// https://github.com/jimjag/JJ6502, MIT, Jim Jagielski): a 640x480 16-colour
// bitmap with an 80x30 text terminal, ANSI escapes and the ESC[Z...Z graphics,
// sprite and tile extensions. Function names and behaviour follow
// vga_graphics.c / escape_seq.c / vga_core.c so quirks match the real board.

import { picoFont } from './picoFonts';

export const SCREENWIDTH = 640;
export const SCREENHEIGHT = 480;
const FONTWIDTH = 8;
const FONTHEIGHT = 16;
const COLS = SCREENWIDTH / FONTWIDTH;   // 80
const ROWS = SCREENHEIGHT / FONTHEIGHT; // 30
const TABSPACE = 4;
const MAX_ESC_PARAMS = 6;
const ESC_PARAM_MAX = 0xfffff;
const MAXSPRITES = 32;
const MAXTILES = 32;
const MAX_BITMAP_HEIGHT = 255;

/** Internal colour numbers (vga_core.h colors_internal). */
export const enum C {
  BLACK, RED, GREEN, YELLOW, BLUE, MAGENTA, CYAN, LIGHT_GREY,
  GREY, LIGHT_RED, LIGHT_GREEN, LIGHT_YELLOW, LIGHT_BLUE, LIGHT_MAGENTA, LIGHT_CYAN, WHITE,
}
const TRANSPARENT_INT = 0xff;

/** RGB for each internal colour (sim/vga_palette.h). */
export const PALETTE: [number, number, number][] = [
  [0x00, 0x00, 0x00], [0xc0, 0x00, 0x00], [0x00, 0xc0, 0x00], [0xc0, 0xc0, 0x00],
  [0x00, 0x00, 0xc0], [0xc0, 0x00, 0xc0], [0x00, 0xc0, 0xc0], [0xc0, 0xc0, 0xc0],
  [0x80, 0x80, 0x80], [0xff, 0x00, 0x00], [0x00, 0xff, 0x00], [0xff, 0xff, 0x00],
  [0x00, 0x80, 0xff], [0xff, 0x00, 0xff], [0x00, 0xff, 0xff], [0xff, 0xff, 0xff],
];

const ANSI_PALLET = [C.BLACK, C.RED, C.GREEN, C.YELLOW, C.BLUE, C.MAGENTA, C.CYAN, C.WHITE];

/** RGB332 -> internal colour; anything not in the palette is transparent. */
const RGB332: Record<number, number> = {
  0x00: C.BLACK, 0xc0: C.RED, 0x18: C.GREEN, 0xd8: C.YELLOW, 0x03: C.BLUE, 0xc3: C.MAGENTA,
  0x1b: C.CYAN, 0xdb: C.LIGHT_GREY, 0x92: C.GREY, 0xe0: C.LIGHT_RED, 0x1c: C.LIGHT_GREEN,
  0xfc: C.LIGHT_YELLOW, 0x13: C.LIGHT_BLUE, 0xe3: C.LIGHT_MAGENTA, 0x1f: C.LIGHT_CYAN, 0xff: C.WHITE,
};
export function convertRGB332(c: number): number { return RGB332[c & 0xff] ?? TRANSPARENT_INT; }

export const VERSION_6502 = 'Pico Console: v2.0.0';

export interface PicoVgaOptions {
  /** Firmware font number: 0 Sweet16, 1 ACM, 2 Toshiba, 3 Sperry, 4 Verite. */
  font: number;
  /** Reproduce the firmware's power-on screen (blue, version banner, cursor on row 4). */
  bootScreen: boolean;
  cr2crlf: boolean;
  lf2crlf: boolean;
}

interface Sprite {
  width: number;
  height: number;
  /** Internal colour per pixel, TRANSPARENT_INT where transparent. */
  pix: Uint8Array;
  /** Saved background under the drawn footprint. */
  bgrnd: Uint8Array;
  bgValid: boolean;
  x: number;
  y: number;
}
interface Tile { width: number; height: number; pix: Uint8Array }

type EscState = 'ready' | 'maybe' | 'collect';

export class PicoVga {
  /** Two framebuffers of internal colour numbers, one byte per pixel. */
  private readonly vram = [new Uint8Array(SCREENWIDTH * SCREENHEIGHT), new Uint8Array(SCREENWIDTH * SCREENHEIGHT)];
  private dbShow = 0;
  private dbDraw = 0;
  private dbEnabled = false;
  private dbSwapMode = false;
  private dbSwitchPending = false;

  /** Character under each text cell (what the cursor restores). */
  readonly terminal = new Uint8Array(COLS * ROWS).fill(0x20);
  readonly cols = COLS;
  readonly rows = ROWS;
  tx = 0;
  ty = 0;
  private savedX = 0;
  private savedY = 0;
  fg: number = C.WHITE;
  bg: number = C.BLACK;
  private bold = false;
  private font: Uint8Array;
  private cursorEnabled = false;
  private cursorOn = false;
  private smoothScroll = false;

  // escape parser
  private esc: EscState = 'ready';
  private escP = new Array<number>(MAX_ESC_PARAMS).fill(0);
  private escCount = 0;
  private paramQ = false;
  private hexEntry = false;
  private extIntro = false;
  private escC1 = 0;

  // sprites / tiles
  private sprites: (Sprite | null)[] = new Array(MAXSPRITES).fill(null);
  private drawOrder: number[] = [];
  private tiles: (Tile | null)[] = new Array(MAXTILES).fill(null);
  /** Raw RGB332 payload being collected after ESC[Z12 / ESC[Z18. */
  private payload: { bytes: Uint8Array; n: number; done: (data: Uint8Array | null) => void } | null = null;

  /** Set whenever pixels change; the UI clears it after repainting. */
  dirty = true;
  onSound: (code: number) => void = () => {};
  onBell: () => void = () => {};

  constructor(private readonly opts: PicoVgaOptions) {
    this.font = picoFont(opts.font);
    this.powerOn();
  }

  /** What the firmware does in main() before it starts reading the 6502. */
  powerOn(): void {
    for (const b of this.vram) b.fill(C.BLACK);
    this.terminal.fill(0x20);
    this.dbShow = this.dbDraw = 0; this.dbEnabled = false; this.dbSwitchPending = false;
    this.sprites.fill(null); this.drawOrder = []; this.tiles.fill(null); this.payload = null;
    this.resetEscape();
    this.fg = C.WHITE; this.bg = C.BLACK; this.bold = false;
    this.tx = this.ty = 0;
    this.cursorEnabled = false; this.cursorOn = false;
    if (this.opts.bootScreen) {
      // setTextColor2(WHITE, BLUE); vgaFillScreen(BLUE); setCursor(65,0); setTextSize(2);
      // drawString(VERSION_6502); setTextSize(1); setTxtCursor(0, 3); enableCurs(true);
      this.fg = C.WHITE; this.bg = C.BLUE;
      this.vram[this.dbDraw].fill(C.BLUE);
      let x = 65;
      // for (const ch of VERSION_6502) { this.drawChar(x, 0, ch.charCodeAt(0), this.fg, this.bg, 2); x += 2 * FONTWIDTH; }
      this.tx = 0; this.ty = 0;
    }
    this.cursorEnabled = true;
    this.dirty = true;
  }

  /** The buffer currently being scanned out. */
  get display(): Uint8Array { return this.vram[this.dbShow]; }
  private get buf(): Uint8Array { return this.vram[this.dbDraw]; }

  /** Called once per video frame (VBlank) by the UI: applies a pending buffer switch. */
  vblank(): void {
    if (!this.dbSwitchPending) return;
    this.dbSwitchPending = false;
    if (!this.dbEnabled) return;
    if (this.dbSwapMode) { const s = this.dbShow; this.dbShow = this.dbDraw; this.dbDraw = s; }
    else this.vram[this.dbShow].set(this.vram[this.dbDraw]);
    this.dirty = true;
  }

  /** 500 ms cursor blink timer (cursor_callback). */
  blink(): void {
    if (!this.cursorEnabled) return;
    if (!this.cursorOn) this.drawChar(this.tx * FONTWIDTH, this.ty * FONTHEIGHT, 0x5f, this.fg, this.bg, 1);
    else this.drawChar(this.tx * FONTWIDTH, this.ty * FONTHEIGHT, this.terminal[this.tx + this.ty * COLS] || 0x20, this.fg, this.bg, 1);
    this.cursorOn = !this.cursorOn;
  }

  private enableCurs(flag: boolean): boolean {
    const was = this.cursorEnabled;
    if (!flag && this.cursorEnabled && this.cursorOn) {
      this.drawChar(this.tx * FONTWIDTH, this.ty * FONTHEIGHT, this.terminal[this.tx + this.ty * COLS] || 0x20, this.fg, this.bg, 1);
    }
    this.cursorEnabled = flag;
    return was;
  }

  /** Text of the 80x30 terminal (what was printed, not graphics). */
  text(): string {
    const lines: string[] = [];
    for (let y = 0; y < ROWS; y++) {
      let s = '';
      for (let x = 0; x < COLS; x++) s += String.fromCharCode(this.terminal[y * COLS + x] || 0x20);
      lines.push(s.replace(/\s+$/, ''));
    }
    return lines.join('\n').replace(/\s+$/, '');
  }

  // ================================================================ pixels

  drawPixel(x: number, y: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    if (x > SCREENWIDTH - 1 || x < 0 || y < 0 || y > SCREENHEIGHT - 1) return;
    this.buf[y * SCREENWIDTH + x] = color & 0x0f;
    this.dirty = true;
  }

  drawVLine(x: number, y: number, h: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    if (x < 0 || x >= SCREENWIDTH) return;
    if (y < 0) { h += y; y = 0; }
    if (y + h > SCREENHEIGHT) h = SCREENHEIGHT - y;
    if (h <= 0) return;
    const b = this.buf;
    color &= 0x0f;
    for (let i = 0, p = y * SCREENWIDTH + x; i < h; i++, p += SCREENWIDTH) b[p] = color;
    this.dirty = true;
  }

  drawHLine(x: number, y: number, w: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    if (y < 0 || y >= SCREENHEIGHT) return;
    if (x < 0) { w += x; x = 0; }
    if (x + w > SCREENWIDTH) w = SCREENWIDTH - x;
    if (w <= 0) return;
    const p = y * SCREENWIDTH + x;
    this.buf.fill(color & 0x0f, p, p + w);
    this.dirty = true;
  }

  drawLine(x0: number, y0: number, x1: number, y1: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    const steep = Math.abs(y1 - y0) > Math.abs(x1 - x0);
    if (steep) { [x0, y0] = [y0, x0]; [x1, y1] = [y1, x1]; }
    if (x0 > x1) { [x0, x1] = [x1, x0]; [y0, y1] = [y1, y0]; }
    const dx = x1 - x0, dy = Math.abs(y1 - y0);
    let err = Math.trunc(dx / 2);
    const ystep = y0 < y1 ? 1 : -1;
    for (; x0 <= x1; x0++) {
      if (steep) this.drawPixel(y0, x0, color); else this.drawPixel(x0, y0, color);
      err -= dy;
      if (err < 0) { y0 += ystep; err += dx; }
    }
  }

  drawRect(x: number, y: number, w: number, h: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    this.drawHLine(x, y, w, color);
    this.drawHLine(x, y + h - 1, w, color);
    this.drawVLine(x, y, h, color);
    this.drawVLine(x + w - 1, y, h, color);
  }

  drawFilledRect(x: number, y: number, w: number, h: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    let yend = y + h;
    if (y < 0) y = 0;
    if (yend > SCREENHEIGHT) yend = SCREENHEIGHT;
    for (let j = y; j < yend; j++) this.drawHLine(x, j, w, color);
  }

  private drawCircleHelper(x0: number, y0: number, r: number, corner: number, color: number): void {
    let f = 1 - r, ddFx = 1, ddFy = -2 * r, x = 0, y = r;
    while (x < y) {
      if (f >= 0) { y--; ddFy += 2; f += ddFy; }
      x++; ddFx += 2; f += ddFx;
      if (corner & 0x4) { this.drawPixel(x0 + x, y0 + y, color); this.drawPixel(x0 + y, y0 + x, color); }
      if (corner & 0x2) { this.drawPixel(x0 + x, y0 - y, color); this.drawPixel(x0 + y, y0 - x, color); }
      if (corner & 0x8) { this.drawPixel(x0 - y, y0 + x, color); this.drawPixel(x0 - x, y0 + y, color); }
      if (corner & 0x1) { this.drawPixel(x0 - y, y0 - x, color); this.drawPixel(x0 - x, y0 - y, color); }
    }
  }

  drawCircle(x0: number, y0: number, r: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    let f = 1 - r, ddFx = 1, ddFy = -2 * r, x = 0, y = r;
    this.drawPixel(x0, y0 + r, color); this.drawPixel(x0, y0 - r, color);
    this.drawPixel(x0 + r, y0, color); this.drawPixel(x0 - r, y0, color);
    while (x < y) {
      if (f >= 0) { y--; ddFy += 2; f += ddFy; }
      x++; ddFx += 2; f += ddFx;
      this.drawPixel(x0 + x, y0 + y, color); this.drawPixel(x0 - x, y0 + y, color);
      this.drawPixel(x0 + x, y0 - y, color); this.drawPixel(x0 - x, y0 - y, color);
      this.drawPixel(x0 + y, y0 + x, color); this.drawPixel(x0 - y, y0 + x, color);
      this.drawPixel(x0 + y, y0 - x, color); this.drawPixel(x0 - y, y0 - x, color);
    }
  }

  private fillCircleHelper(x0: number, y0: number, r: number, corner: number, delta: number, color: number): void {
    let f = 1 - r, ddFx = 1, ddFy = -2 * r, x = 0, y = r;
    while (x < y) {
      if (f >= 0) { y--; ddFy += 2; f += ddFy; }
      x++; ddFx += 2; f += ddFx;
      if (corner & 0x1) {
        this.drawVLine(x0 + x, y0 - y, 2 * y + 1 + delta, color);
        this.drawVLine(x0 + y, y0 - x, 2 * x + 1 + delta, color);
      }
      if (corner & 0x2) {
        this.drawVLine(x0 - x, y0 - y, 2 * y + 1 + delta, color);
        this.drawVLine(x0 - y, y0 - x, 2 * x + 1 + delta, color);
      }
    }
  }

  drawFilledCircle(x0: number, y0: number, r: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    this.drawVLine(x0, y0 - r, 2 * r + 1, color);
    this.fillCircleHelper(x0, y0, r, 3, 0, color);
  }

  drawRoundRect(x: number, y: number, w: number, h: number, r: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    this.drawHLine(x + r, y, w - 2 * r, color);
    this.drawHLine(x + r, y + h - 1, w - 2 * r, color);
    this.drawVLine(x, y + r, h - 2 * r, color);
    this.drawVLine(x + w - 1, y + r, h - 2 * r, color);
    this.drawCircleHelper(x + r, y + r, r, 1, color);
    this.drawCircleHelper(x + w - r - 1, y + r, r, 2, color);
    this.drawCircleHelper(x + w - r - 1, y + h - r - 1, r, 4, color);
    this.drawCircleHelper(x + r, y + h - r - 1, r, 8, color);
  }

  drawFilledRoundRect(x: number, y: number, w: number, h: number, r: number, color: number): void {
    if (color === TRANSPARENT_INT) return;
    this.drawFilledRect(x + r, y, w - 2 * r, h, color);
    this.fillCircleHelper(x + w - r - 1, y + r, r, 1, h - 2 * r - 1, color);
    this.fillCircleHelper(x + r, y + r, r, 2, h - 2 * r - 1, color);
  }

  /** drawChar: bg === color means a transparent background. */
  drawChar(x: number, y: number, chr: number, color: number, bg: number, size: number): void {
    if (x >= SCREENWIDTH || y >= SCREENHEIGHT || x + FONTWIDTH * size - 1 < 0 || y + FONTHEIGHT * size - 1 < 0) return;
    if (color === TRANSPARENT_INT) return;
    const glyph = (chr & 0xff) * FONTHEIGHT;
    for (let py = 0; py < FONTHEIGHT; py++) {
      let line = this.font[glyph + py];
      for (let px = 0; px < FONTWIDTH; px++) {
        if (line & 0x80) {
          if (size === 1) this.drawPixel(x + px, y + py, color);
          else this.drawFilledRect(x + px * size, y + py * size, size, size, color);
        } else if (bg !== color) {
          if (size === 1) this.drawPixel(x + px, y + py, bg);
          else this.drawFilledRect(x + px * size, y + py * size, size, size, bg);
        }
        line = (line << 1) & 0xff;
      }
    }
  }

  // ================================================================ scrolling

  private vgaScrollUp(scanlines: number): void {
    if (scanlines <= 0) scanlines = FONTHEIGHT;
    if (scanlines >= SCREENHEIGHT) scanlines = SCREENHEIGHT - 1;
    const b = this.buf, n = scanlines * SCREENWIDTH;
    b.copyWithin(0, n);
    b.fill(this.bg & 0x0f, b.length - n);
    this.dirty = true;
  }

  private vgaScrollLeft(pixels: number): void {
    if (pixels <= 0 || pixels >= SCREENWIDTH - 1) return;
    // The firmware moves whole bytes (2 pixels): it copies (640-pixels)/2 bytes
    // from byte pixels/2 to the start of each row and leaves the rest of the row as it was.
    const shift = (pixels >> 1) << 1;
    const count = ((SCREENWIDTH - pixels) >> 1) << 1;
    const b = this.buf;
    for (let y = 0; y < SCREENHEIGHT; y++) {
      const row = y * SCREENWIDTH;
      b.copyWithin(row, row + shift, row + shift + count);
    }
    this.dirty = true;
  }

  private termScrollUp(rows: number): void {
    const was = this.enableCurs(false);
    const orows = rows;
    if (rows <= 0) rows = 1;
    if (rows > ROWS - 1) rows = ROWS - 1;
    const cells = rows * COLS;
    this.terminal.copyWithin(0, cells);
    this.terminal.fill(0x20, this.terminal.length - cells);
    this.vgaScrollUp(orows * FONTHEIGHT);
    this.enableCurs(was);
  }

  private clearScreen(): void {
    this.buf.fill(this.bg & 0x0f);
    this.terminal.fill(0x20);
    this.dirty = true;
  }

  private checkCursor(): void {
    if (this.tx > COLS - 1) this.tx = COLS - 1; else if (this.tx < 0) this.tx = 0;
    if (this.ty > ROWS - 1) this.ty = ROWS - 1; else if (this.ty < 0) this.ty = 0;
  }

  private setTxtCursor(x: number, y: number): void {
    const was = this.enableCurs(false);
    this.tx = x; this.ty = y;
    this.checkCursor();
    this.enableCurs(was);
  }

  // ================================================================ text

  writeChar(chr: number): void {
    const was = this.enableCurs(false);
    this.terminal[this.tx + this.ty * COLS] = chr;
    this.drawChar(this.tx * FONTWIDTH, this.ty * FONTHEIGHT, chr, this.fg, this.bg, 1);
    this.tx++;
    if (this.tx > COLS - 1) {
      this.tx = 0;
      this.ty++;
      if (this.ty > ROWS - 1) { this.ty = ROWS - 1; this.termScrollUp(1); }
    }
    this.enableCurs(was);
  }

  private printChar(chr: number): void {
    switch (chr) {
      case 0x0a:
        this.ty++;
        if (this.ty > ROWS - 1) { this.ty = ROWS - 1; this.termScrollUp(1); }
        if (this.opts.cr2crlf) this.tx = 0;
        break;
      case 0x0d:
        this.tx = 0;
        if (this.opts.lf2crlf) {
          this.ty++;
          if (this.ty > ROWS - 1) { this.ty = ROWS - 1; this.termScrollUp(1); }
        }
        break;
      case 0x09:
        this.tx += TABSPACE;
        if (this.tx > COLS - 1) this.tx = COLS - 1;
        break;
      case 0x08: {
        this.tx--;
        if (this.tx < 0) { this.ty--; if (this.ty < 0) this.ty = 0; this.tx = COLS - 1; }
        const x = this.tx, y = this.ty;
        this.writeChar(0x20);
        this.setTxtCursor(x, y);
        break;
      }
      case 0x11: this.ty--; this.checkCursor(); break; // up
      case 0x12: this.ty++; this.checkCursor(); break; // down
      case 0x13: this.tx++; this.checkCursor(); break; // right
      case 0x14: this.tx--; this.checkCursor(); break; // left
      case 0x07: this.onBell(); break;
      default: this.writeChar(chr); break;
    }
  }

  /** A byte from the 6502 (handleByte). */
  handleByte(chr: number): void {
    chr &= 0xff;
    if (this.payload) { // raw sprite/tile pixels after ESC[Z12 / ESC[Z18
      const p = this.payload;
      if (p.bytes.length) p.bytes[p.n] = chr;
      if (++p.n >= p.bytes.length) { this.payload = null; p.done(p.bytes.length ? p.bytes : null); }
      return;
    }
    const was = this.enableCurs(false);
    if (this.esc === 'ready') {
      if (chr === 0x1b) this.esc = 'maybe';
      else this.printChar(chr);
    } else if (this.esc === 'maybe') {
      if (chr === 0x5b) { // '['
        this.escC1 = chr;
        this.esc = 'collect';
        this.clearEscapeParameters();
      } else {
        this.resetEscape();
        this.printChar(chr);
      }
    } else if (!this.collectSequence(chr)) {
      this.resetEscape();
      this.printChar(chr);
    }
    this.enableCurs(was);
  }

  // ================================================================ escapes

  private clearEscapeParameters(): void {
    this.escP.fill(0);
    this.escCount = 0;
    this.extIntro = false;
  }
  private resetEscape(): void {
    this.clearEscapeParameters();
    this.esc = 'ready';
    this.escC1 = 0;
    this.paramQ = false;
    this.hexEntry = false;
  }

  private collectSequence(chr: number): boolean {
    const ch = String.fromCharCode(chr);
    const isDigit = chr >= 0x30 && chr <= 0x39;
    const isHex = isDigit || /[a-fA-F]/.test(ch);
    if (ch === 'Z' && !this.extIntro && this.escCount === 0) {
      this.extIntro = true;
    } else if (ch === 'z' && this.escCount === 0) {
      this.hexEntry = true;
      this.extIntro = true;
    } else if (this.hexEntry && isHex) {
      if (this.escCount < MAX_ESC_PARAMS) {
        const d = parseInt(ch, 16), p = this.escP[this.escCount];
        this.escP[this.escCount] = p > Math.floor((ESC_PARAM_MAX - d) / 16) ? ESC_PARAM_MAX : p * 16 + d;
      }
    } else if (isDigit) {
      if (this.escCount < MAX_ESC_PARAMS) {
        const d = chr - 0x30, p = this.escP[this.escCount];
        this.escP[this.escCount] = p > Math.floor((ESC_PARAM_MAX - d) / 10) ? ESC_PARAM_MAX : p * 10 + d;
      }
    } else if (ch === ';') {
      if (this.escCount < MAX_ESC_PARAMS) this.escCount++;
    } else if (ch === '?') {
      this.paramQ = true;
    } else if (chr >= 0x40 && chr < 0x7e) {
      this.escSequenceReceived(ch);
    } else {
      return false;
    }
    return true;
  }

  private escSequenceReceived(final: string): void {
    const P = this.escP;
    const n1 = (v: number) => (v === 0 ? 1 : v);
    if (this.escC1 === 0x5b) {
      switch (final) {
        case 'A': this.ty -= n1(P[0]); this.checkCursor(); break;
        case 'B': this.ty += n1(P[0]); this.checkCursor(); break;
        case 'C': this.tx += n1(P[0]); this.checkCursor(); break;
        case 'D': this.tx -= n1(P[0]); this.checkCursor(); break;
        case 'E': this.ty += n1(P[0]); this.tx = 0; this.checkCursor(); break;
        case 'F': this.ty -= n1(P[0]); this.tx = 0; this.checkCursor(); break;
        case 'H': this.ty = (P[0] || 1) - 1; this.tx = (P[1] || 1) - 1; this.checkCursor(); break;
        case 'K':
          if (P[0] === 0) this.eraseCells(this.ty, this.tx, COLS - 1);
          else if (P[0] === 1) this.eraseCells(this.ty, 0, this.tx);
          else if (P[0] === 2) this.eraseCells(this.ty, 0, COLS - 1);
          break;
        case 'J':
          if (P[0] === 0) {
            this.eraseCells(this.ty, this.tx, COLS - 1);
            for (let r = this.ty + 1; r <= ROWS - 1; r++) this.eraseCells(r, 0, COLS - 1);
          } else if (P[0] === 1) {
            for (let r = 0; r < this.ty; r++) this.eraseCells(r, 0, COLS - 1);
            this.eraseCells(this.ty, 0, this.tx);
          } else if (P[0] === 2 || P[0] === 3) {
            this.clearScreen();
            this.setTxtCursor(0, 0);
          }
          break;
        case 'S': {
          const n = n1(P[0]);
          if (n >= ROWS) this.clearScreen(); else this.termScrollUp(n);
          break;
        }
        case 'h':
          if (this.paramQ && P[0] === 25) this.enableCurs(true);
          if (this.paramQ && P[0] === 4) this.smoothScroll = true;
          break;
        case 'l':
          if (this.paramQ && P[0] === 25) this.enableCurs(false);
          if (this.paramQ && P[0] === 4) this.smoothScroll = false;
          break;
        case 'm': this.sgr(); break;
        case 'u': this.tx = this.savedX; this.ty = this.savedY; break;
        case 's': this.savedX = this.tx; this.savedY = this.ty; break;
        case 'Z': this.extended(); break;
      }
    }
    this.resetEscape();
  }

  private sgr(): void {
    const P = this.escP, count = this.escCount;
    for (let i = 0; i <= count && i < MAX_ESC_PARAMS; i++) {
      const n = P[i];
      if (n === 0) { this.fg = C.WHITE; this.bg = C.BLACK; this.bold = false; }
      else if (n === 1) this.bold = true;
      else if (n === 7) { const t = this.fg; this.fg = this.bg; this.bg = t; }
      else if (n === 22) this.bold = false;
      else if (n >= 30 && n <= 37) { this.fg = ANSI_PALLET[n - 30]; if (this.bold) this.fg += 8; }
      else if (n === 38 && i + 2 <= count && i + 2 < MAX_ESC_PARAMS && P[i + 1] === 5) { this.fg = P[i + 2] & 0x0f; i += 2; }
      else if (n === 39) this.fg = C.WHITE;
      else if (n >= 40 && n <= 47) this.bg = ANSI_PALLET[n - 40];
      else if (n === 48 && i + 2 <= count && i + 2 < MAX_ESC_PARAMS && P[i + 1] === 5) { this.bg = P[i + 2] & 0x0f; i += 2; }
      else if (n === 49) this.bg = C.BLACK;
      else if (n >= 90 && n <= 97) this.fg = ANSI_PALLET[n - 90] + 8;
      else if (n >= 100 && n <= 107) this.bg = ANSI_PALLET[n - 100] + 8;
      // As in the firmware, bold + 37 gives colour 23; pixel writes keep the low nibble (7).
    }
  }

  private eraseCells(row: number, c0: number, c1: number): void {
    const n = c1 - c0 + 1;
    if (n <= 0) return;
    this.terminal.fill(0x20, c0 + row * COLS, c0 + row * COLS + n);
    this.drawFilledRect(c0 * FONTWIDTH, row * FONTHEIGHT, n * FONTWIDTH, FONTHEIGHT, this.bg);
  }

  private vramOffset(x: number, y: number): number {
    if (x < 0 || x >= SCREENWIDTH || y < 0 || y >= SCREENHEIGHT) return -1;
    // byte offset in the packed (2 pixels per byte) framebuffer
    return (y * SCREENWIDTH + x) >> 1;
  }

  private extended(): void {
    const P = this.escP, count = this.escCount, fg = this.fg;
    const opt = (minCount: number, idx: number) => (count > minCount ? P[idx] & 0x0f : fg);
    switch (P[0]) {
      case 0: this.writeChar(P[1] & 0xff); break;
      case 1: this.onSound(P[1]); break;
      case 2: this.fg = P[1] & 0x0f; break;
      case 3: this.bg = P[1] & 0x0f; break;
      case 4: { // VRAM copy, in packed bytes
        const s = this.vramOffset(P[1], P[2]), e = this.vramOffset(P[3], P[4]);
        if (s >= 0 && e >= 0) {
          const total = (SCREENWIDTH * SCREENHEIGHT) / 2;
          let n = P[5] >> 1;
          if (n > total - s) n = total - s;
          if (n > total - e) n = total - e;
          if (n > 0) { this.buf.copyWithin(e * 2, s * 2, (s + n) * 2); this.dirty = true; }
        }
        break;
      }
      case 5: { // VRAM set: byte = two pixels (low nibble = left)
        const s = this.vramOffset(P[1], P[2]);
        if (s >= 0) {
          const total = (SCREENWIDTH * SCREENHEIGHT) / 2;
          let n = P[4] >> 1;
          if (n > total - s) n = total - s;
          const lo = P[3] & 0x0f, hi = (P[3] >> 4) & 0x0f, b = this.buf;
          for (let i = 0; i < n; i++) { b[(s + i) * 2] = lo; b[(s + i) * 2 + 1] = hi; }
          if (n > 0) this.dirty = true;
        }
        break;
      }
      case 6: this.vgaScrollUp(P[1]); break;
      case 7: this.vgaScrollLeft(P[1]); break;
      case 8: if (this.dbShow !== this.dbDraw) { this.vram[this.dbDraw].set(this.vram[this.dbShow]); } break;
      case 9: this.dbSwitchPending = true; break;
      case 10:
        this.dbSwapMode = P[1] === 1;
        if (!this.dbEnabled) {
          this.dbEnabled = true; this.dbShow = 0; this.dbDraw = 1;
          this.vram[1].set(this.vram[0]);
        }
        break;
      case 11:
        if (this.dbEnabled) {
          if (this.dbSwapMode) { if (this.dbShow !== 0) this.vram[0].set(this.vram[this.dbShow]); }
          else this.vram[0].set(this.vram[this.dbDraw]);
          this.dbEnabled = false; this.dbShow = this.dbDraw = 0; this.dirty = true;
        }
        break;
      case 12: this.loadSprite(P[1], P[2], P[3]); break;
      case 13: this.drawSprite(P[1], P[2] - 1000, P[3] - 1000, P[4] !== 0); break;
      case 14: this.eraseSprite(P[1]); break;
      case 15: this.moveSprite(P[1], P[2] - 1000, P[3] - 1000); break;
      case 16: this.hideSprite(P[1]); break;
      case 17: this.refreshSprites(); break;
      case 18: this.loadTile(P[1], P[2], P[3]); break;
      case 19: this.drawTile(P[1], P[2] - 1000, P[3] - 1000); break;
      case 20: this.drawPixel(P[1], P[2], fg); break;
      case 21: this.drawChar(P[1], P[2], P[3] & 0xff, fg, this.bg, 1); break;
      case 22: this.drawLine(P[1], P[2], P[3], P[4], opt(4, 5)); break;
      case 23: this.drawRect(P[1], P[2], P[3], P[4], opt(4, 5)); break;
      case 24: this.drawFilledRect(P[1], P[2], P[3], P[4], opt(4, 5)); break;
      case 25: this.drawCircle(P[1], P[2], P[3], opt(3, 4)); break;
      case 26: this.drawFilledCircle(P[1], P[2], P[3], opt(3, 4)); break;
      case 27: this.drawRoundRect(P[1], P[2], P[3], P[4], P[5], fg); break;
      case 28: this.drawFilledRoundRect(P[1], P[2], P[3], P[4], P[5], fg); break;
    }
  }

  // ================================================================ sprites and tiles
  //
  // The firmware stores sprites as packed 64-bit nibble rows with an odd-x
  // variant shifted one pixel; this works per pixel but keeps its visible
  // behaviour: the background is saved/restored over the byte-aligned
  // footprint, a sprite at an odd x loses its rightmost column, partially
  // off-screen sprites render clamped and shifted, and z-order/overlap repair
  // follows moveSprite/hideSprite/freeSprite.

  /** Collect `n` payload bytes, then call done (null if n is 0). */
  private collect(n: number, done: (data: Uint8Array | null) => void): void {
    if (n <= 0) { done(null); return; }
    this.payload = { bytes: new Uint8Array(n), n: 0, done };
  }

  private loadSprite(sn: number, width: number, height: number): void {
    if (sn >= MAXSPRITES) return;
    if (this.sprites[sn]) this.freeSprite(sn);
    if (height < 1) return;
    if (width !== 32) width = 16;
    if (height > MAX_BITMAP_HEIGHT) { this.collect(width * height, () => {}); return; }
    this.collect(width * height, data => {
      const pix = new Uint8Array(width * height);
      for (let i = 0; i < pix.length; i++) pix[i] = convertRGB332(data![i]);
      this.sprites[sn] = { width, height, pix, bgrnd: new Uint8Array(width * height), bgValid: false, x: 0, y: 0 };
    });
  }

  private clampDrawX(x: number, w: number): number {
    const maxx = SCREENWIDTH - w;
    return x < 0 ? 0 : x > maxx ? maxx : x;
  }

  /** Byte-aligned left edge of the area a sprite at render x `dx` occupies. */
  private footX(dx: number): number { return dx & ~1; }

  private eraseSprite(sn: number): void {
    const s = this.sprites[sn];
    if (sn >= MAXSPRITES || !s || !s.bgValid) return;
    const fx = this.footX(this.clampDrawX(s.x, s.width));
    const b = this.buf;
    for (let j = 0, y1 = s.y; j < s.height; j++, y1++) {
      if (y1 < 0 || y1 >= SCREENHEIGHT) continue;
      const row = y1 * SCREENWIDTH + fx;
      for (let f = 0; f < s.width; f++) if (fx + f < SCREENWIDTH) b[row + f] = s.bgrnd[j * s.width + f];
    }
    s.bgValid = false;
    this.dirty = true;
  }

  private drawSprite(sn: number, x: number, y: number, erase: boolean): void {
    const s = this.sprites[sn];
    if (sn >= MAXSPRITES || !s) return;
    const sw = s.width, sh = s.height;
    const ndx = this.clampDrawX(x, sw), odx = this.clampDrawX(s.x, sw);
    if (s.bgValid && (erase || !(ndx + sw <= odx || odx + sw <= ndx || y + sh <= s.y || s.y + sh <= y))) this.eraseSprite(sn);
    if (x <= -sw || x >= SCREENWIDTH || y >= SCREENHEIGHT || y <= -sh) {
      s.bgValid = false; s.x = x; s.y = y;
      this.drawOrderAppend(sn);
      return;
    }
    const maxx = SCREENWIDTH - sw;
    let dx = x, shifts = 0, shiftRight = true;
    if (dx > maxx) { shifts = dx - maxx; dx = maxx; } else if (dx < 0) { shifts = -dx; dx = 0; shiftRight = false; }
    const odd = dx & 1, fx = this.footX(dx), b = this.buf;
    for (let j = 0, y1 = y; j < sh; j++, y1++) {
      if (y1 < 0 || y1 >= SCREENHEIGHT) continue;
      const row = y1 * SCREENWIDTH + fx;
      for (let f = 0; f < sw; f++) {
        const p = row + f;
        s.bgrnd[j * sw + f] = b[p];
        const v = shiftRight ? f - shifts : f + shifts; // column of the (odd/even) variant
        const col = v - odd;                             // column of the source image
        if (v < 0 || v >= sw || col < 0 || col >= sw - odd) continue;
        const c = s.pix[j * sw + col];
        if (c !== TRANSPARENT_INT) b[p] = c;
      }
    }
    s.x = x; s.y = y; s.bgValid = true;
    this.drawOrderAppend(sn);
    this.dirty = true;
  }

  private spritesOverlap(a: number, b: number): boolean {
    const A = this.sprites[a], B = this.sprites[b];
    if (!A || !B || !A.bgValid || !B.bgValid) return false;
    const ax = this.clampDrawX(A.x, A.width), bx = this.clampDrawX(B.x, B.width);
    return !(ax + A.width <= bx || bx + B.width <= ax || A.y + A.height <= B.y || B.y + B.height <= A.y);
  }
  private drawOrderAppend(sn: number): void { if (!this.drawOrder.includes(sn)) this.drawOrder.push(sn); }
  private drawOrderRemove(sn: number): void { const i = this.drawOrder.indexOf(sn); if (i >= 0) this.drawOrder.splice(i, 1); }

  private overlapClosure(set: Set<number>): Set<number> {
    let changed;
    do {
      changed = false;
      for (const s of this.drawOrder) {
        if (set.has(s)) continue;
        const sp = this.sprites[s];
        if (!sp || !sp.bgValid) continue;
        for (const es of this.drawOrder) {
          if (set.has(es) && this.spritesOverlap(s, es)) { set.add(s); changed = true; break; }
        }
      }
    } while (changed);
    return set;
  }
  private eraseSetTopFirst(set: Set<number>): void {
    for (let i = this.drawOrder.length - 1; i >= 0; i--) if (set.has(this.drawOrder[i])) this.eraseSprite(this.drawOrder[i]);
  }
  private redrawSetBottomFirst(set: Set<number>): void {
    for (const s of [...this.drawOrder]) { const sp = this.sprites[s]; if (set.has(s) && sp) this.drawSprite(s, sp.x, sp.y, false); }
  }

  private hideSprite(sn: number): void {
    const s = this.sprites[sn];
    if (sn >= MAXSPRITES || !s || !s.bgValid) return;
    const set = this.overlapClosure(new Set([sn]));
    this.eraseSetTopFirst(set);
    set.delete(sn);
    this.redrawSetBottomFirst(set);
  }

  private freeSprite(sn: number): void {
    const s = this.sprites[sn];
    if (sn >= MAXSPRITES || !s) return;
    if (s.bgValid) {
      const set = this.overlapClosure(new Set([sn]));
      this.eraseSetTopFirst(set);
      set.delete(sn);
      this.drawOrderRemove(sn);
      this.redrawSetBottomFirst(set);
    } else {
      this.drawOrderRemove(sn);
    }
    this.sprites[sn] = null;
  }

  private destOverlapsSprite(x: number, y: number, w: number, h: number, s: number): boolean {
    const sp = this.sprites[s];
    if (!sp || !sp.bgValid) return false;
    const dx = this.clampDrawX(x, w), sx = this.clampDrawX(sp.x, sp.width);
    return !(dx + w <= sx || sx + sp.width <= dx || y + h <= sp.y || sp.y + sp.height <= y);
  }

  private moveSprite(sn: number, x: number, y: number): void {
    const s = this.sprites[sn];
    if (sn >= MAXSPRITES || !s) return;
    const idx = this.drawOrder.indexOf(sn);
    if (idx < 0) { this.drawSprite(sn, x, y, false); return; }
    const higher = this.drawOrder.slice(idx + 1);
    const srcOverlap = higher.some(o => this.spritesOverlap(o, sn));
    if (!srcOverlap && !higher.some(o => this.destOverlapsSprite(x, y, s.width, s.height, o))) {
      this.drawSprite(sn, x, y, true);
      return;
    }
    const set = new Set([sn]);
    for (const o of higher) if (this.destOverlapsSprite(x, y, s.width, s.height, o)) set.add(o);
    this.overlapClosure(set);
    this.eraseSetTopFirst(set);
    s.x = x; s.y = y;
    this.redrawSetBottomFirst(set);
  }

  private refreshSprites(): void {
    const visible = new Set(this.drawOrder.filter(s => this.sprites[s]?.bgValid));
    for (let i = this.drawOrder.length - 1; i >= 0; i--) if (visible.has(this.drawOrder[i])) this.eraseSprite(this.drawOrder[i]);
    for (const s of [...this.drawOrder]) { const sp = this.sprites[s]; if (visible.has(s) && sp) this.drawSprite(s, sp.x, sp.y, false); }
  }

  private loadTile(sn: number, width: number, height: number): void {
    if (sn >= MAXTILES || this.tiles[sn]) return; // an occupied slot ignores the load (payload not consumed)
    if (width !== 32) width = 16;
    if (height > MAX_BITMAP_HEIGHT) { this.collect(width * height, () => {}); return; }
    this.collect(width * height, data => {
      const pix = new Uint8Array(width * height);
      // Tiles are opaque: a transparent RGB332 value becomes nibble 0xF (white).
      for (let i = 0; i < pix.length; i++) pix[i] = convertRGB332(data ? data[i] : 0) & 0x0f;
      this.tiles[sn] = { width, height, pix };
    });
  }

  private drawTile(sn: number, x: number, y: number): void {
    const t = this.tiles[sn];
    if (sn >= MAXTILES || !t) return;
    if (x <= -t.width || x >= SCREENWIDTH || y >= SCREENHEIGHT || y <= -t.height) return;
    const maxx = SCREENWIDTH - t.width;
    let shifts = 0, shiftRight = true;
    if (x > maxx) { shifts = x - maxx; x = maxx; } else if (x < 0) { shifts = -x; x = 0; shiftRight = false; }
    const odd = x & 1, fx = this.footX(x), b = this.buf, w = t.width;
    for (let j = 0, y1 = y; j < t.height; j++, y1++) {
      if (y1 < 0 || y1 >= SCREENHEIGHT) continue;
      const row = y1 * SCREENWIDTH + fx;
      for (let f = 0; f < w; f++) {
        const v = shiftRight ? f - shifts : f + shifts;
        const col = v - odd;
        // Shifted-in and odd-x filler pixels are 0xF (white), as in the firmware.
        b[row + f] = v < 0 || v >= w || col < 0 || col >= w - odd ? C.WHITE : t.pix[j * w + col];
      }
    }
    this.dirty = true;
  }
}
