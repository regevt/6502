// Tests for the graphics card's video chip (src/emu/videochip.ts, docs/graphics-card/).
import { PicoVga, SCREENWIDTH } from '../emu/picovga';
import { CTRL_ADDR, IRQ_RASTER, IRQ_VBLANK, LAYER, PALETTE_ADDR, REG, SPRITE_ADDR, VideoChip } from '../emu/videochip';

let fails = 0;
let current = '';
function check(cond: boolean, what: string): void {
  if (!cond) { fails++; console.log(`FAIL [${current}] ${what}`); }
}
function test(name: string, fn: () => void): void {
  current = name;
  const before = fails;
  fn();
  console.log(`${fails === before ? 'ok  ' : 'FAIL'} - ${name}`);
}

const newChip = () => new VideoChip(new PicoVga({ font: 0, bootScreen: false, cr2crlf: false, lf2crlf: false }), 1_000_000);

/** Set the address and write bytes through the 6502 registers. */
function poke(c: VideoChip, addr: number, ...bytes: number[]): void {
  c.write(1, addr >> 16); c.write(1, addr >> 8); c.write(1, addr);
  for (const b of bytes) c.write(2, b);
}
const ctrl = (c: VideoChip, off: number, ...bytes: number[]) => poke(c, CTRL_ADDR + off, ...bytes);
const setPal = (c: VideoChip, i: number, rgb: number) => poke(c, PALETTE_ADDR + i * 2, rgb & 0xff, rgb >> 8);
const rgba = (rgb: number) => {
  const r = ((rgb >> 8) & 15) * 17, g = ((rgb >> 4) & 15) * 17, b = (rgb & 15) * 17;
  return ((0xff << 24) | (b << 16) | (g << 8) | r) >>> 0;
};
/** Colour shown at logical pixel (x, y) of a mode 1 frame. */
const px = (c: VideoChip, x: number, y: number) => c.frame[y * 2 * SCREENWIDTH + x * 2];

/** Run until a full frame has been drawn. */
function frame(c: VideoChip): void {
  c.requestFrame();
  c.runToLine(0);
  c.runToLine(480);
}

/** Mode 1 with backdrop colour 1 = $123 and a 4bpp 64x32 tile layer 0 (map $4000, tiles $0000). */
function tileSetup(c: VideoChip): void {
  setPal(c, 1, 0x123);
  ctrl(c, REG.MODE, 1);
  ctrl(c, REG.BACKDROP, 1);
  ctrl(c, REG.LAYER0 + LAYER.CONFIG, 0x01 | (1 << 4), 0x00, 0x40, 0x00, 0x00, 0x00, 0x00);
}

test('ADDR shifts in three bytes and DATA auto-increments', () => {
  const c = newChip();
  poke(c, 0x1abcd, 0x11, 0x22);
  check(c.vram[0x1abcd] === 0x11 && c.vram[0x1abce] === 0x22, 'bytes stored in order');
  check(c.addr === 0x1abcf, `address advanced (${c.addr.toString(16)})`);
  c.write(1, 0xff); c.write(1, 0xff); c.write(1, 0xff);
  check(c.addr === 0x1ffff, 'address is 17 bits');
  c.write(2, 0x33);
  check(c.addr === 0, 'wraps at 128 KB');
});

test('register 0 is the console', () => {
  const c = newChip();
  const seen: number[] = [];
  c.onConsoleByte = b => seen.push(b);
  for (const ch of 'HI') c.write(0, ch.charCodeAt(0));
  check(c.console.text() === 'HI', 'text reached the console');
  check(seen.length === 2, 'console bytes reported');
});

test('mode 0 shows the console through palette entries 0-15', () => {
  const c = newChip();
  frame(c);
  check(c.frame[0] === rgba(0x000), 'black at power-on');
  setPal(c, 0, 0xf80);
  frame(c);
  check(c.frame[0] === rgba(0xf80), 'palette entry 0 changed the console background');
});

test('4bpp tiles: palette bank, flips and transparency', () => {
  const c = newChip();
  tileSetup(c);
  // tile 1: first row = pixels 1,2,0,0,0,0,0,0 (low nibble = left)
  poke(c, 1 * 32, 0x21, 0x00, 0x00, 0x00);
  setPal(c, 0x31, 0xf00); setPal(c, 0x32, 0x0f0);
  // map (0,0) = tile 1, bank 3; map (1,0) = tile 1, bank 3, h-flip
  poke(c, 0x4000, 0x01, 0x30, 0x01, 0x34);
  frame(c);
  check(px(c, 0, 0) === rgba(0xf00), 'pixel 0 = bank 3 colour 1');
  check(px(c, 1, 0) === rgba(0x0f0), 'pixel 1 = bank 3 colour 2');
  check(px(c, 2, 0) === rgba(0x123), 'colour 0 shows the backdrop');
  check(px(c, 15, 0) === rgba(0xf00) && px(c, 14, 0) === rgba(0x0f0), 'h-flipped tile mirrored');
  check(px(c, 0, 1) === rgba(0x123), 'row 1 of the tile is empty');
});

test('scrolling wraps around the map', () => {
  const c = newChip();
  tileSetup(c);
  poke(c, 1 * 32, 0x01, 0, 0, 0);
  setPal(c, 1, 0x123); setPal(c, 0x01 | 0x10, 0xfff);
  poke(c, 0x4000, 0x01, 0x10);           // tile 1 bank 1 at map (0,0)
  ctrl(c, REG.LAYER0 + LAYER.HSCROLL, 508 & 0xff, 508 >> 8, 0, 0);
  frame(c);
  check(px(c, 4, 0) === rgba(0xfff), 'map column 0 appears 4 pixels in after scrolling 508 of 512');
});

test('8bpp bitmap layer', () => {
  const c = newChip();
  ctrl(c, REG.MODE, 1);
  ctrl(c, REG.LAYER0 + LAYER.CONFIG, 0x05, 0, 0, 0, 0x00, 0x80, 0x00); // bitmap8 at $8000
  setPal(c, 200, 0xabc);
  poke(c, 0x8000 + 10 * 320 + 7, 200);
  frame(c);
  check(px(c, 7, 10) === rgba(0xabc), 'pixel (7,10)');
});

test('sprites: depth, numbering, flips, negative X', () => {
  const c = newChip();
  tileSetup(c);
  ctrl(c, REG.SPRITE_CTRL, 1);
  // layer 0: tile 1 solid colour 1 (bank 2) over the whole map row 0
  poke(c, 1 * 32, ...new Array(32).fill(0x11));
  setPal(c, 0x21, 0x00f);
  for (let x = 0; x < 64; x++) poke(c, 0x4000 + x * 2, 0x01, 0x20);
  // pattern at $6000: 8x8 4bpp, colour 1 everywhere except pixel 0 of row 0 = colour 2
  poke(c, 0x6000, 0x12, 0x11, 0x11, 0x11, ...new Array(28).fill(0x11));
  setPal(c, 0x41, 0xf00); setPal(c, 0x42, 0xff0); setPal(c, 0x51, 0x0f0);
  const sprite = (n: number, x: number, y: number, attr: number, bank: number) =>
    poke(c, SPRITE_ADDR + n * 8, x & 0xff, (x >> 8) & 0xff, y & 0xff, (y >> 8) & 0xff, 0x00, 0x03, attr, bank << 4);
  sprite(0, 10, 0, 0xc0, 4);         // in front, bank 4
  sprite(1, 12, 0, 0xc0, 5);         // in front, bank 5: under sprite 0 where they overlap
  sprite(2, 40, 0, 0x40, 4);         // behind layer 0: hidden
  sprite(3, -4, 20, 0xc0 | 0x10, 4); // h-flipped, half off the left edge
  frame(c);
  check(px(c, 10, 0) === rgba(0xff0), 'sprite 0 pixel 0 is colour 2');
  check(px(c, 13, 0) === rgba(0xf00), 'sprite 0 is on top of sprite 1');
  check(px(c, 19, 0) === rgba(0x0f0), 'sprite 1 shows past sprite 0');
  check(px(c, 40, 0) === rgba(0x00f), 'sprite behind the layer is hidden');
  check(px(c, 3, 20) === rgba(0xff0), 'flipped sprite: colour 2 at its right edge');
  check(px(c, 4, 20) === rgba(0x123), 'nothing past the sprite');
});

test('copper changes the palette part-way down the screen', () => {
  const c = newChip();
  ctrl(c, REG.MODE, 1);
  setPal(c, 0, 0x000);
  // at line 100: palette entry 0 = $0F0 (offset 0, two bytes)
  poke(c, 0x7000, 100, 0x00, 0x00, 0xf0, 100, 0x01, 0x00, 0x00, 255);
  ctrl(c, REG.COPPER_CTRL, 1, 0x00, 0x70, 0x00);
  frame(c);
  frame(c);
  check(px(c, 0, 100) === rgba(0x0f0), 'line 100 uses the new colour');
  // The palette keeps the value afterwards, so restoring it at line 0 is the list's job:
  poke(c, 0x7000, 0, 0x00, 0x00, 0x00, 0, 0x01, 0x00, 0x00, 100, 0x00, 0x00, 0xf0, 100, 0x01, 0x00, 0x00, 255);
  frame(c);
  check(px(c, 0, 99) === rgba(0x000), 'line 99 black when the list resets it at line 0');
  check(px(c, 0, 100) === rgba(0x0f0), 'line 100 green');
});

test('vertical blank and raster interrupts', () => {
  const c = newChip();
  c.runToLine(479);
  check(!c.irq(), 'no interrupt while disabled');
  ctrl(c, REG.IRQ_ENABLE, IRQ_VBLANK);
  c.write(3, 0xff);
  c.runToLine(480);
  check(c.irq(), 'vblank raises /IRQ at line 480');
  c.write(3, IRQ_VBLANK);
  check(!c.irq(), 'IRQ_ACK clears it');
  ctrl(c, REG.IRQ_ENABLE, IRQ_RASTER);
  ctrl(c, REG.RASTER_LINE, 50);
  c.runToLine(99);
  check(!c.irq(), 'not before line 50');
  c.runToLine(100);
  check(c.irq(), 'raster interrupt at line 50 (VGA line 100)');
  c.write(3, IRQ_RASTER);
  // ~16,683 cycles per frame at 1 MHz
  let cycles = 0;
  c.runToLine(0);
  while (!c.irq()) { c.tick(1); cycles++; }
  check(Math.abs(cycles - 100 * 31.78) < 40, `raster line timing (${cycles} cycles after line 0)`);
});

// ---------------------------------------------------------------- TV output and 3-3-3 colour

const tvChip = (output: 'tv50' | 'tv60', rgb333 = false) =>
  new VideoChip(new PicoVga({ font: 0, bootScreen: false, cr2crlf: false, lf2crlf: false }), 1_843_200, { output, rgb333 });

test('TV 50 Hz: 312 lines of 64 us, vblank after line 239', () => {
  const c = tvChip('tv50');
  check(c.frameLines === 312, `312 lines a frame (${c.frameLines})`);
  ctrl(c, REG.IRQ_ENABLE, IRQ_VBLANK);
  c.runToLine(239);
  check(!c.irq(), 'no vblank during the picture');
  c.runToLine(240);
  check(c.irq(), 'vblank at line 240');
  c.write(3, IRQ_VBLANK);
  let cycles = 0;
  while (!c.irq()) { c.tick(1); cycles++; }
  check(Math.abs(cycles - 1_843_200 / 50.08) < 10, `one frame is ~36,805 cycles (${cycles})`);
});

test('TV 60 Hz: 262 lines, raster line l is TV line l', () => {
  const c = tvChip('tv60');
  check(c.frameLines === 262, `262 lines a frame (${c.frameLines})`);
  ctrl(c, REG.IRQ_ENABLE, IRQ_RASTER);
  ctrl(c, REG.RASTER_LINE, 50);
  c.runToLine(49);
  check(!c.irq(), 'not before line 50');
  c.runToLine(50);
  check(c.irq(), 'raster interrupt at line 50');
  c.write(3, IRQ_RASTER);
  let cycles = 0;
  c.runToLine(0);
  while (!c.irq()) { c.tick(1); cycles++; }
  check(Math.abs(cycles - 50 * 64 * 1.8432) < 5, `50 lines of 64 us (${cycles} cycles)`);
});

test('TV: mode 1 frame drawn the same as on VGA', () => {
  const vga = newChip(), tv = tvChip('tv50');
  for (const c of [vga, tv]) { tileSetup(c); ctrl(c, REG.LAYER0 + LAYER.CONFIG, 0); }
  frame(vga);
  tv.requestFrame(); tv.runToLine(0); tv.runToLine(240);
  check(tv.frameReady, 'frame finished at line 240');
  check(px(tv, 10, 10) === rgba(0x123) && px(tv, 10, 10) === px(vga, 10, 10), 'backdrop colour');
});

test('TV: the console shows every other row', () => {
  const c = tvChip('tv50');
  const con = c.console as unknown as { display: Uint8Array };
  con.display.fill(0);
  con.display.fill(15, 2 * SCREENWIDTH, 3 * SCREENWIDTH);   // console row 2: white
  con.display.fill(9, 3 * SCREENWIDTH, 4 * SCREENWIDTH);    // console row 3: red, skipped
  c.requestFrame(); c.runToLine(0); c.runToLine(240);
  check(c.frame[2 * SCREENWIDTH] === rgba(0xfff) && c.frame[3 * SCREENWIDTH] === rgba(0xfff), 'TV line 1 shows console row 2');
  check(c.frame[6 * SCREENWIDTH] === rgba(0x000), 'console row 3 not shown');
});

test('3-3-3 colour: rounded as the firmware does', () => {
  const c = tvChip('tv50', true);
  tileSetup(c);
  ctrl(c, REG.LAYER0 + LAYER.CONFIG, 0);
  // $123: red 1 -> 0, green 2 -> 1 (36), blue 3 -> 1 (36)
  c.requestFrame(); c.runToLine(0); c.runToLine(240);
  const want = ((0xff << 24) | (36 << 16) | (36 << 8) | 0) >>> 0;
  check(px(c, 0, 0) === want, `$123 shows as 0,36,36 (${px(c, 0, 0).toString(16)})`);
  setPal(c, 1, 0xfff);
  c.requestFrame(); c.runToLine(0); c.runToLine(240);
  check(px(c, 0, 0) === rgba(0xfff), 'white stays white');
});

console.log(fails ? `${fails} check(s) failed` : 'all video chip checks passed');
process.exit(fails ? 1 : 0);
