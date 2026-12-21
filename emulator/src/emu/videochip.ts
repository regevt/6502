// The graphics card's video chip (docs/graphics-card/): the JJ6502 console on
// register 0, plus a 128 KB video address space with a 4096-colour palette,
// two tile/bitmap layers, 64 sprites and a copper list. It is drawn line by
// line as 6502 cycles pass, so mid-frame changes (copper or CPU) show up on the
// lines drawn after them, as on the real chip.

import { PicoVga, SCREENHEIGHT, SCREENWIDTH } from './picovga';

export const VRAM_SIZE = 0x20000;
export const VRAM_MASK = VRAM_SIZE - 1;
export const PALETTE_ADDR = 0x1f000;
export const SPRITE_ADDR = 0x1f200;
export const CTRL_ADDR = 0x1f400;
/** Copper offsets are relative to this ($1F000-$1FFFF). */
const COPPER_TARGET = 0x1f000;

export const REG = {
  MODE: 0x00, BACKDROP: 0x01, IRQ_ENABLE: 0x02, RASTER_LINE: 0x03,
  COPPER_CTRL: 0x04, COPPER_ADDR: 0x05, SPRITE_CTRL: 0x08,
  LAYER0: 0x10, LAYER1: 0x20,
} as const;
export const LAYER = { CONFIG: 0, MAP_ADDR: 1, TILE_ADDR: 4, HSCROLL: 7, VSCROLL: 9, BITMAP_BANK: 11 } as const;

export const IRQ_VBLANK = 1;
export const IRQ_RASTER = 2;

export const LINES = 240;
export const WIDTH = 320;
const VGA_LINES = 525;
const VGA_LINE_HZ = 31468.75;
const VBLANK_LINE = 480;
/** TV (SCART RGB): 64 us lines, one line per logical line (pico6502's tvsync.pio). */
const TV_LINE_HZ = 15625;

/** The card's output, picked with jumpers at power-on: VGA, or a TV at 50 or 60 Hz. */
export type VideoOutput = 'vga' | 'tv50' | 'tv60';
export interface VideoChipOptions {
  output?: VideoOutput;
  /** Show colours as the card's 9 colour pins give them (3 bits each). */
  rgb333?: boolean;
}
const MAX_SPRITES = 64;
const SPRITES_PER_LINE = 32;
const COPPER_MAX = 4096; // entries carried out per frame, so a bad list can't hang the emulator

/** The firmware's 16 console colours, as 4-bit-per-channel palette entries. */
const CONSOLE_COLOURS = [
  0x000, 0xc00, 0x0c0, 0xcc0, 0x00c, 0xc0c, 0x0cc, 0xccc,
  0x888, 0xf00, 0x0f0, 0xff0, 0x08f, 0xf0f, 0x0ff, 0xfff,
];

export class VideoChip {
  readonly vram = new Uint8Array(VRAM_SIZE);
  /** Last finished frame, 640x480 RGBA (little-endian 0xAABBGGRR). */
  readonly frame = new Uint32Array(SCREENWIDTH * SCREENHEIGHT);
  /** Set when `frame` holds a newly finished frame; the UI clears it. */
  frameReady = false;
  addr = 0;
  pending = 0;
  /** Called for each byte written to the console register. */
  onConsoleByte: (b: number) => void = () => {};

  private readonly cyclesPerLine: number;
  private lineCycles = 0;
  /** Output line being scanned: VGA 0-524, TV 0-311 or 0-261, from the first picture line. */
  vline = 0;
  readonly output: VideoOutput;
  /** Lines a frame: 525 (VGA), 312 (TV 50 Hz) or 262 (TV 60 Hz). */
  readonly frameLines: number;
  private readonly tv: boolean;
  private readonly rgb333: boolean;
  private rendering = false;
  private renderRequested = true;
  private copperPtr = 0;
  private copperCount = 0;
  private readonly pal32 = new Uint32Array(256);
  private readonly line = new Int16Array(WIDTH);
  private readonly lineSprites: number[] = [];

  constructor(readonly console: PicoVga, cpuHz: number, opts: VideoChipOptions = {}) {
    this.output = opts.output ?? 'vga';
    this.tv = this.output !== 'vga';
    this.rgb333 = opts.rgb333 ?? false;
    this.frameLines = this.output === 'tv50' ? 312 : this.output === 'tv60' ? 262 : VGA_LINES;
    this.cyclesPerLine = cpuHz / (this.tv ? TV_LINE_HZ : VGA_LINE_HZ);
    this.powerOn();
  }

  /** Power-on state: console mode, default palette, sprites and interrupts off. */
  powerOn(): void {
    this.vram.fill(0);
    for (let i = 0; i < 256; i++) this.setPal(i, defaultColour(i));
    this.addr = 0;
    this.pending = 0;
    this.vline = 0;
    this.lineCycles = 0;
    this.rendering = false;
    this.renderRequested = true;
    this.frameReady = false;
    this.copperCount = 0;
  }

  private setPal(i: number, rgb: number): void {
    const a = PALETTE_ADDR + i * 2;
    this.vram[a] = rgb & 0xff;
    this.vram[a + 1] = (rgb >> 8) & 0x0f;
  }

  private ctrl(off: number): number { return this.vram[CTRL_ADDR + off]; }
  private ctrl16(off: number): number { return this.vram[CTRL_ADDR + off] | (this.vram[CTRL_ADDR + off + 1] << 8); }
  private ctrl24(off: number): number {
    return (this.vram[CTRL_ADDR + off] | (this.vram[CTRL_ADDR + off + 1] << 8) | (this.vram[CTRL_ADDR + off + 2] << 16)) & VRAM_MASK;
  }

  // ---------------------------------------------------------------- 6502 side

  /** A write to $8800 + reg (A1, A0). */
  write(reg: number, v: number): void {
    v &= 0xff;
    switch (reg & 3) {
      case 0: this.console.handleByte(v); this.onConsoleByte(v); break;
      case 1: this.addr = ((this.addr << 8) | v) & VRAM_MASK; break;
      case 2: this.vram[this.addr] = v; this.addr = (this.addr + 1) & VRAM_MASK; break;
      case 3: this.pending &= ~v; break;
    }
  }

  /** The /IRQ line: low (true) while an enabled interrupt is pending. */
  irq(): boolean { return (this.pending & this.ctrl(REG.IRQ_ENABLE)) !== 0; }

  /** Ask for the next full frame to be drawn (the UI calls this once per display frame). */
  requestFrame(): void { this.renderRequested = true; }

  tick(cycles: number): void {
    this.lineCycles += cycles;
    while (this.lineCycles >= this.cyclesPerLine) {
      this.lineCycles -= this.cyclesPerLine;
      this.vline = this.vline + 1 === this.frameLines ? 0 : this.vline + 1;
      this.beginLine(this.vline);
    }
  }

  /** Run the chip for whole lines until output line `v` starts (for tests). */
  runToLine(v: number): void {
    do this.tick(this.cyclesPerLine); while (this.vline !== v);
  }

  private beginLine(v: number): void {
    if (this.tv) { this.beginTvLine(v); return; }
    if (v === 0) {
      this.copperPtr = this.ctrl24(REG.COPPER_ADDR);
      this.copperCount = 0;
      this.rendering = this.renderRequested;
      this.renderRequested = false;
    }
    if (v < VBLANK_LINE) {
      if ((v & 1) === 0) {
        const l = v >> 1;
        if (this.ctrl(REG.COPPER_CTRL) & 1) this.runCopper(l);
        if (l === this.ctrl(REG.RASTER_LINE)) this.pending |= IRQ_RASTER;
        if (this.rendering && this.ctrl(REG.MODE) === 1) this.renderLine(l);
      }
      if (this.rendering && this.ctrl(REG.MODE) !== 1) this.renderConsoleRow(v);
    } else if (v === VBLANK_LINE) {
      this.pending |= IRQ_VBLANK;
      this.console.vblank();
      if (this.rendering) { this.frameReady = true; this.rendering = false; }
    }
  }

  /** TV: lines 0-239 are logical lines 0-239; console row 2v shows on line v. */
  private beginTvLine(v: number): void {
    if (v === 0) {
      this.copperPtr = this.ctrl24(REG.COPPER_ADDR);
      this.copperCount = 0;
      this.rendering = this.renderRequested;
      this.renderRequested = false;
    }
    if (v < LINES) {
      if (this.ctrl(REG.COPPER_CTRL) & 1) this.runCopper(v);
      if (v === this.ctrl(REG.RASTER_LINE)) this.pending |= IRQ_RASTER;
      if (this.rendering) {
        if (this.ctrl(REG.MODE) === 1) this.renderLine(v);
        else { this.renderConsoleRow(2 * v, 2 * v); this.renderConsoleRow(2 * v, 2 * v + 1); }
      }
    } else if (v === LINES) {
      this.pending |= IRQ_VBLANK;
      this.console.vblank();
      if (this.rendering) { this.frameReady = true; this.rendering = false; }
    }
  }

  private runCopper(l: number): void {
    const vr = this.vram;
    while (this.copperCount < COPPER_MAX) {
      const p = this.copperPtr;
      const line = vr[p];
      if (line === 255 || line > l) return;
      const off = vr[(p + 1) & VRAM_MASK] | ((vr[(p + 2) & VRAM_MASK] & 0x0f) << 8);
      vr[COPPER_TARGET + off] = vr[(p + 3) & VRAM_MASK];
      this.copperPtr = (p + 4) & VRAM_MASK;
      this.copperCount++;
    }
  }

  // ---------------------------------------------------------------- drawing

  private loadPalette(count: number): void {
    const vr = this.vram;
    for (let i = 0; i < count; i++) {
      const a = PALETTE_ADDR + i * 2;
      const lo = vr[a], hi = vr[a + 1];
      let r = (hi & 0x0f) * 17, g = (lo >> 4) * 17, b = (lo & 0x0f) * 17;
      if (this.rgb333) {
        // As the firmware's vc_out_colour(): round each channel to 3 bits.
        const level = (v: number) => Math.round((Math.floor((v * 7 + 7) / 15) * 255) / 7);
        r = level(hi & 0x0f); g = level(lo >> 4); b = level(lo & 0x0f);
      }
      this.pal32[i] = ((0xff << 24) | (b << 16) | (g << 8) | r) >>> 0;
    }
  }

  /** Mode 0: row `y` of the console's 640x480 picture through palette entries 0-15, into frame row `to`. */
  private renderConsoleRow(y: number, to = y): void {
    this.loadPalette(16);
    const src = this.console.display, pal = this.pal32, out = this.frame;
    const row = y * SCREENWIDTH, dst = to * SCREENWIDTH;
    for (let x = 0; x < SCREENWIDTH; x++) out[dst + x] = pal[src[row + x] & 0x0f];
  }

  /** Mode 1: one 320-pixel line, written to two 640-pixel rows. */
  renderLine(l: number): void {
    const line = this.line;
    line.fill(this.ctrl(REG.BACKDROP));
    const sprites = (this.ctrl(REG.SPRITE_CTRL) & 1) !== 0;
    if (sprites) this.collectSprites(l);
    if (sprites) this.drawSprites(l, 1);
    this.drawLayer(l, REG.LAYER0);
    if (sprites) this.drawSprites(l, 2);
    this.drawLayer(l, REG.LAYER1);
    if (sprites) this.drawSprites(l, 3);

    this.loadPalette(256);
    const pal = this.pal32, out = this.frame;
    const r0 = l * 2 * SCREENWIDTH, r1 = r0 + SCREENWIDTH;
    for (let x = 0; x < WIDTH; x++) {
      const c = pal[line[x] & 0xff];
      out[r0 + 2 * x] = c; out[r0 + 2 * x + 1] = c;
      out[r1 + 2 * x] = c; out[r1 + 2 * x + 1] = c;
    }
  }

  private drawLayer(l: number, base: number): void {
    const cfg = this.ctrl(base + LAYER.CONFIG);
    if (!(cfg & 1)) return;
    const type = (cfg >> 1) & 3;
    const vr = this.vram, line = this.line;
    const hs = this.ctrl16(base + LAYER.HSCROLL), vs = this.ctrl16(base + LAYER.VSCROLL);
    const data = this.ctrl24(base + LAYER.TILE_ADDR);

    if (type >= 2) { // bitmap
      const sy = (l + vs) % LINES;
      if (type === 2) {
        const row = data + sy * WIDTH;
        for (let x = 0; x < WIDTH; x++) {
          const p = vr[(row + (x + hs) % WIDTH) & VRAM_MASK];
          if (p) line[x] = p;
        }
      } else {
        const row = data + sy * (WIDTH / 2), bank = (this.ctrl(base + LAYER.BITMAP_BANK) & 0x0f) << 4;
        for (let x = 0; x < WIDTH; x++) {
          const sx = (x + hs) % WIDTH;
          const b = vr[(row + (sx >> 1)) & VRAM_MASK];
          const p = sx & 1 ? b >> 4 : b & 0x0f;
          if (p) line[x] = bank | p;
        }
      }
      return;
    }

    const mapW = 32 << ((cfg >> 4) & 3), mapH = 32 << ((cfg >> 6) & 3);
    const map = this.ctrl24(base + LAYER.MAP_ADDR);
    const sy = (l + vs) & (mapH * 8 - 1);
    const mapRow = map + (sy >> 3) * mapW * 2;
    const wrapX = mapW * 8 - 1;
    for (let x = 0; x < WIDTH; x++) {
      const sx = (x + hs) & wrapX;
      const ea = (mapRow + (sx >> 3) * 2) & VRAM_MASK;
      const e = vr[ea] | (vr[(ea + 1) & VRAM_MASK] << 8);
      const tile = e & 0x3ff;
      const px = e & 0x400 ? 7 - (sx & 7) : sx & 7;
      const py = e & 0x800 ? 7 - (sy & 7) : sy & 7;
      let p: number;
      if (type === 0) {
        const b = vr[(data + tile * 32 + py * 4 + (px >> 1)) & VRAM_MASK];
        p = px & 1 ? b >> 4 : b & 0x0f;
        if (p) p |= (e >> 12) << 4;
      } else {
        p = vr[(data + tile * 64 + py * 8 + px) & VRAM_MASK];
      }
      if (p) line[x] = p;
    }
  }

  /** The sprites that touch line l, lowest numbers first, at most 32. */
  private collectSprites(l: number): void {
    const vr = this.vram, list = this.lineSprites;
    list.length = 0;
    for (let n = 0; n < MAX_SPRITES && list.length < SPRITES_PER_LINE; n++) {
      const a = SPRITE_ADDR + n * 8;
      const attr = vr[a + 6];
      if (!(attr >> 6)) continue;
      const y = s16(vr[a + 2] | (vr[a + 3] << 8));
      const h = 8 << ((attr >> 2) & 3);
      if (l >= y && l < y + h) list.push(n);
    }
  }

  /** Draw the collected sprites at one depth; highest number first so lower numbers end on top. */
  private drawSprites(l: number, depth: number): void {
    const vr = this.vram, line = this.line, list = this.lineSprites;
    for (let i = list.length - 1; i >= 0; i--) {
      const a = SPRITE_ADDR + list[i] * 8;
      const attr = vr[a + 6];
      if (attr >> 6 !== depth) continue;
      const x0 = s16(vr[a] | (vr[a + 1] << 8));
      const y0 = s16(vr[a + 2] | (vr[a + 3] << 8));
      const pat = (vr[a + 4] | (vr[a + 5] << 8)) * 32;
      const w = 8 << (attr & 3), h = 8 << ((attr >> 2) & 3);
      const opts = vr[a + 7];
      const bpp8 = (opts & 1) !== 0, bank = opts & 0xf0;
      let row = l - y0;
      if (attr & 0x20) row = h - 1 - row;
      const rowAddr = pat + row * (bpp8 ? w : w >> 1);
      for (let i2 = 0; i2 < w; i2++) {
        const x = x0 + i2;
        if (x < 0 || x >= WIDTH) continue;
        const px = attr & 0x10 ? w - 1 - i2 : i2;
        let p: number;
        if (bpp8) p = vr[(rowAddr + px) & VRAM_MASK];
        else {
          const b = vr[(rowAddr + (px >> 1)) & VRAM_MASK];
          p = px & 1 ? b >> 4 : b & 0x0f;
          if (p) p |= bank;
        }
        if (p) line[x] = p;
      }
    }
  }

  /**
   * Draw a whole frame from the current state at once (no copper, no timing),
   * for showing the screen while the CPU is paused.
   */
  composeNow(): void {
    if (this.ctrl(REG.MODE) === 1) for (let l = 0; l < LINES; l++) this.renderLine(l);
    else for (let y = 0; y < SCREENHEIGHT; y++) this.renderConsoleRow(y);
    this.frameReady = true;
  }
}

function s16(v: number): number { return v & 0x8000 ? v - 0x10000 : v; }

/** Power-on palette: the console's 16 colours, a 6x6x6 colour cube, then 24 greys (like xterm-256). */
function defaultColour(i: number): number {
  if (i < 16) return CONSOLE_COLOURS[i];
  if (i < 232) {
    const n = i - 16, lv = [0, 6, 8, 0xa, 0xd, 0xf];
    return (lv[Math.floor(n / 36)] << 8) | (lv[Math.floor(n / 6) % 6] << 4) | lv[n % 6];
  }
  const g = Math.round(((i - 232) * 15) / 23);
  return (g << 8) | (g << 4) | g;
}
