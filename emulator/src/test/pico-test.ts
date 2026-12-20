// Tests for the Pico console emulation. The escape and sprite cases are ports of
// the firmware's own tests (JJ6502 Software/pico-code/tests/escape/escape_test.c
// and tests/sprite/repros.c); the text cases check printChar/handleByte behaviour.
import { PicoVga, SCREENWIDTH, SCREENHEIGHT } from '../emu/picovga';

let fails = 0, checks = 0;
let current = '';
function check(cond: boolean, what: string): void {
  checks++;
  if (!cond) { fails++; console.log(`FAIL [${current}] ${what}`); }
}
function test(name: string, fn: () => void): void {
  current = name;
  const before = fails;
  fn();
  console.log(`${fails === before ? 'ok  ' : 'FAIL'} - ${name}`);
}

const newVga = () => new PicoVga({ font: 0, bootScreen: false, cr2crlf: false, lf2crlf: false });
const feed = (v: PicoVga, s: string | number[]) => {
  for (const c of typeof s === 'string' ? [...s].map(ch => ch.charCodeAt(0)) : s) v.handleByte(c);
};
/** The firmware's packed byte i (two pixels, low nibble = left). */
const packed = (v: PicoVga, i: number) => (v.display[2 * i] & 0x0f) | ((v.display[2 * i + 1] & 0x0f) << 4);
const priv = (v: PicoVga) => v as unknown as {
  esc: string; fg: number; sprites: ({ height: number; width: number } | null)[]; tiles: ({ height: number; width: number } | null)[];
  payload: unknown;
};
const ESC = '\x1b';

// Internal colour -> an RGB332 value that converts back to it.
const TO_RGB332 = [0x00, 0xc0, 0x18, 0xd8, 0x03, 0xc3, 0x1b, 0xdb, 0x92, 0xe0, 0x1c, 0xfc, 0x13, 0xe3, 0x1f, 0xff];
const TRANSPARENT = 0xfb;

// ------------------------------------------------------------------ escape_test.c

test('parameterless extended commands end on the closing Z', () => {
  for (const s of ['[Z8Z', '[Z9Z', '[Z10Z', '[Z11Z', '[Z17Z', '[z9Z', '[zbZ']) {
    const v = newVga();
    feed(v, ESC + s);
    check(priv(v).esc === 'ready', `stuck after ${s}`);
  }
  const v = newVga();
  feed(v, `${ESC}[Z9ZA`);
  check(v.terminal[0] === 0x41, 'char after ESC[Z9Z is printed');
});

test('parameterised forms', () => {
  const v = newVga();
  feed(v, `${ESC}[Z9;0Z`); check(priv(v).esc === 'ready', 'Z9;0');
  feed(v, `${ESC}[za;Z`); check(priv(v).esc === 'ready', 'za;');
  feed(v, `${ESC}[Z10;1Z`); check(priv(v).esc === 'ready', 'Z10;1');
  feed(v, `${ESC}[Z2;13Z`); check(priv(v).fg === 13, 'fg 13');
  feed(v, `${ESC}[Z0;66Z`); check(v.terminal[0] === 0x42, 'raw char B');
  feed(v, `${ESC}[Z;67Z`); check(v.terminal[1] === 0x43, 'raw char C with empty command');
});

test('parameters saturate', () => {
  const v = newVga();
  feed(v, `${ESC}[Z9;99999999999Z`); check(priv(v).esc === 'ready', 'decimal');
  feed(v, `${ESC}[zFFFFFFFFFFFFFFFF;Z`); check(priv(v).esc === 'ready', 'hex');
  feed(v, `${ESC}[Z5;99999999999;99999999999;1;99999999999Z`); check(priv(v).esc === 'ready', 'vram set');
});

test('ESC[Z5 VRAM set', () => {
  const v = newVga();
  feed(v, `${ESC}[Z5;0;0;17;100Z`);
  check(packed(v, 0) === 0x11 && packed(v, 49) === 0x11 && packed(v, 50) === 0, '50 bytes of 0x11');
  feed(v, `${ESC}[Z5;0;0;255;400000Z`);
  feed(v, `${ESC}[Z5;0;479;51;400000Z`);
  const last = (SCREENWIDTH * SCREENHEIGHT) / 2 - 1;
  check(packed(v, last) === 51, 'last byte 51');
  check(packed(v, last - SCREENWIDTH / 2) === 255, 'row above untouched');
  feed(v, `${ESC}[Z5;99999999999;99999999999;1;10Z`);
  feed(v, `${ESC}[Z5;640;480;1;10Z`);
});

test('ESC[Z4 VRAM copy', () => {
  const v = newVga();
  feed(v, `${ESC}[Z5;0;0;17;100Z`);
  feed(v, `${ESC}[Z4;0;0;0;10;100Z`);
  const dst = (10 * SCREENWIDTH) / 2;
  check(packed(v, dst) === 0x11 && packed(v, dst + 49) === 0x11 && packed(v, dst + 50) === 0, 'copied 50 bytes');
  for (const s of ['[Z4;0;0;0;479;400000Z', '[Z4;0;479;0;0;400000Z', '[Z4;99999999999;0;0;0;10Z', '[Z4;0;0;640;480;10Z']) feed(v, ESC + s);
});

test('filled rect clips huge heights', () => {
  const v = newVga();
  const t0 = Date.now();
  v.drawFilledRect(0, 0, 10, 2000000000, 5);
  check(Date.now() - t0 < 500, 'fast');
  check(packed(v, 0) === 0x55 && packed(v, ((SCREENHEIGHT - 1) * SCREENWIDTH) / 2) === 0x55, 'filled to bottom');
  const w = newVga();
  w.drawFilledRect(0, -5, 10, 10, 5);
  check(packed(w, 0) === 0x55 && packed(w, (4 * SCREENWIDTH) / 2) === 0x55 && packed(w, (5 * SCREENWIDTH) / 2) === 0, 'rows -5..4');
  const x = newVga();
  feed(x, `${ESC}[Z24;0;0;10;99999999999;5Z`);
  check(packed(x, 0) === 0x55, 'via escape');
});

test('sprite and tile height limits consume the payload', () => {
  const v = newVga();
  const ff = (n: number) => new Array(n).fill(0xff);
  feed(v, `${ESC}[Z12;0;16;300Z`); feed(v, ff(16 * 300));
  check(priv(v).sprites[0] === null && !priv(v).payload, 'height 300 refused, consumed');
  feed(v, `${ESC}[Z12;1;16;256Z`); feed(v, ff(16 * 256));
  check(priv(v).sprites[1] === null && !priv(v).payload, 'height 256 refused, consumed');
  feed(v, `${ESC}[Z12;2;16;255Z`); feed(v, ff(16 * 255));
  check(priv(v).sprites[2]?.height === 255 && !priv(v).payload, 'height 255 loaded');
  feed(v, `${ESC}[Z18;0;16;300Z`); feed(v, ff(16 * 300));
  check(priv(v).tiles[0] === null && !priv(v).payload, 'tile 300 refused');
  feed(v, `${ESC}[Z18;1;16;255Z`); feed(v, ff(16 * 255));
  check(priv(v).tiles[1]?.height === 255 && !priv(v).payload, 'tile 255 loaded');
  feed(v, `${ESC}[Z12;7;65568;4Z`); feed(v, ff(16 * 4));
  check(priv(v).sprites[7]?.width === 16 && !priv(v).payload, 'odd width becomes 16');
  feed(v, 'A');
  check(v.terminal[0] === 0x41, 'text after payload prints');
});

// ------------------------------------------------------------------ repros.c

function spriteScene() {
  const v = newVga();
  const base = new Uint8Array(SCREENWIDTH * SCREENHEIGHT);
  for (let i = 0; i < base.length / 2; i++) { const b = (i * 7 + 1) & 0xff; base[2 * i] = b & 0x0f; base[2 * i + 1] = b >> 4; }
  v.display.set(base);
  const load = (sn: number, w: number, h: number, data: number[]) => {
    feed(v, `${ESC}[Z12;${sn};${w};${h}Z`);
    feed(v, data.map(c => (c === 0xff ? TRANSPARENT : TO_RGB332[c])));
  };
  const cmd = (s: string) => feed(v, `${ESC}[Z${s}Z`);
  const draw = (sn: number, x: number, y: number, erase = 0) => cmd(`13;${sn};${x + 1000};${y + 1000};${erase}`);
  const move = (sn: number, x: number, y: number) => cmd(`15;${sn};${x + 1000};${y + 1000}`);
  /** Painter's algorithm reference at true positions. */
  const ref = (vis: { d: number[]; w: number; h: number; x: number; y: number }[]) => {
    const out = base.slice();
    for (const s of vis) for (let r = 0; r < s.h; r++) for (let c = 0; c < s.w; c++) {
      const px = s.d[r * s.w + c]; if (px === 0xff) continue;
      const X = s.x + c, Y = s.y + r;
      if (X >= 0 && X < SCREENWIDTH && Y >= 0 && Y < SCREENHEIGHT) out[Y * SCREENWIDTH + X] = px;
    }
    return out;
  };
  const same = (want: Uint8Array) => { for (let i = 0; i < want.length; i++) if (v.display[i] !== want[i]) return i; return -1; };
  return { v, base, load, cmd, draw, move, ref, same };
}
const solid = (w: number, h: number, c: number) => new Array(w * h).fill(c);
const distinct = (w: number, h: number) => Array.from({ length: w * h }, (_, i) => 1 + (((Math.floor(i / w)) * 3 + (i % w) * 2) % 15));

test('edge clipping and erase round-trip', () => {
  for (const w of [16, 32]) {
    const h = 6, maxx = SCREENWIDTH - w, d = distinct(w, h);
    for (let x = -(w - 1); x <= SCREENWIDTH - 1; x++) {
      const S = spriteScene();
      S.load(1, w, h, d);
      S.draw(1, x, 3);
      const exact = x < 0 || x > maxx || (x & 1) === 0;
      if (exact && x % 3 === 0) {
        const diff = S.same(S.ref([{ d, w, h, x, y: 3 }]));
        check(diff < 0, `${w}w draw x=${x} differs at pixel ${diff}`);
      }
      S.cmd('14;1');
      check(S.same(S.base) < 0, `${w}w erase at x=${x} restores the background`);
    }
  }
});

test('odd x drops the rightmost column (firmware limitation)', () => {
  const S = spriteScene();
  S.load(0, 16, 4, solid(16, 4, 7));
  S.draw(0, 11, 20);
  const p = 20 * SCREENWIDTH + 11 + 15;
  check(S.v.display[p] === S.base[p] && S.base[p] !== 7, 'pixel (26,20) shows background');
  check(S.v.display[20 * SCREENWIDTH + 11] === 7, 'pixel (11,20) is the sprite');
});

test('partially off-screen sprite survives refresh', () => {
  const S = spriteScene(); const d = distinct(16, 6);
  S.load(0, 16, 6, d); S.draw(0, -5, 3);
  const want = S.ref([{ d, w: 16, h: 6, x: -5, y: 3 }]);
  check(S.same(want) < 0, 'drawn at x=-5');
  S.cmd('17');
  check(S.same(want) < 0, 'still at x=-5 after refresh');
});

test('sprite brought back from off-screen goes under a higher one', () => {
  const S = spriteScene(); const a = solid(16, 4, 1), b = solid(16, 4, 2);
  S.load(0, 16, 4, a); S.load(1, 16, 4, b);
  S.draw(0, 10, 20); S.draw(1, 30, 20);
  S.move(0, 200, 20); S.move(0, 25, 20);
  check(S.same(S.ref([{ d: a, w: 16, h: 4, x: 25, y: 20 }, { d: b, w: 16, h: 4, x: 30, y: 20 }])) < 0, 'B stays on top');
});

test('hide and free leave no hole in a higher sprite', () => {
  for (const op of ['16;0', 'free']) {
    const S = spriteScene(); const a = solid(16, 4, 1), b = solid(16, 4, 2);
    S.load(0, 16, 4, a); S.load(1, 16, 4, b);
    S.draw(0, 10, 20); S.draw(1, 18, 20);
    if (op === 'free') S.load(0, 16, 4, solid(16, 4, 3)); // reloading a slot frees the old sprite
    else S.cmd(op);
    check(S.same(S.ref([{ d: b, w: 16, h: 4, x: 18, y: 20 }])) < 0, `${op === 'free' ? 'free' : 'hide'}: B intact`);
  }
});

test('moving a lower sprite under a higher one keeps z-order', () => {
  const S = spriteScene(); const a = solid(16, 6, 1), b = solid(16, 6, 2);
  S.load(0, 16, 6, a); S.load(1, 16, 6, b);
  S.draw(0, 10, 20); S.draw(1, 30, 20); S.move(0, 20, 20);
  check(S.same(S.ref([{ d: a, w: 16, h: 6, x: 20, y: 20 }, { d: b, w: 16, h: 6, x: 30, y: 20 }])) < 0, 'A under B');
});

// ------------------------------------------------------------------ text (printChar)

test('text: CR, LF, tab, autowrap and scrolling', () => {
  const v = newVga();
  feed(v, 'AB\r\nC');
  check(v.text() === 'AB\nC', 'CRLF');
  feed(v, '\tX');
  check(v.tx === 6 && v.terminal[80 + 5] === 0x58, 'tab moves 4 columns');
  const w = newVga();
  feed(w, 'x'.repeat(80));
  check(w.tx === 0 && w.ty === 1, 'wraps right after column 80');
  const s = newVga();
  for (let i = 0; i < 31; i++) feed(s, `L${i}\r\n`);
  check(s.text().startsWith('L2\n') && s.ty === 29, 'scrolls at the bottom');
  const lf = newVga();
  feed(lf, 'AB\nC');
  check(lf.text() === 'AB\n  C', 'bare LF keeps the column (cr2crlf off)');
});

test('text: backspace erases and wraps to the previous line', () => {
  const v = newVga();
  feed(v, 'AB\x08');
  check(v.tx === 1 && v.terminal[1] === 0x20, 'erased B');
  feed(v, '\r\n\x08');
  check(v.tx === 79 && v.ty === 0, 'BS at column 0 goes to end of previous row');
});

test('text: 0x11-0x14 move the cursor; ESC[H, ESC[J, ESC[K', () => {
  const v = newVga();
  feed(v, `${ESC}[5;10H`);
  check(v.ty === 4 && v.tx === 9, 'ESC[5;10H');
  feed(v, '\x11\x14');
  check(v.ty === 3 && v.tx === 8, 'up, left');
  feed(v, '\x12\x13\x13');
  check(v.ty === 4 && v.tx === 10, 'down, right x2');
  feed(v, `${ESC}[HHELLO${ESC}[1;3H${ESC}[K`);
  check(v.text() === 'HE', 'erase to end of line');
  feed(v, `${ESC}[2J`);
  check(v.text() === '' && v.tx === 0 && v.ty === 0, 'clear screen homes');
});

test('text: SGR colours and pixels', () => {
  const v = new PicoVga({ font: 1, bootScreen: false, cr2crlf: false, lf2crlf: false }); // ACM: 0xDB is a full block
  feed(v, `${ESC}[31;44m`);
  feed(v, '\xdb'); // full block glyph
  check(v.display[0] === 1, 'fg red pixel');
  feed(v, `${ESC}[0m `);
  check(v.display[8 * 1 + 0] === 0, 'after reset, space is black');
  feed(v, `${ESC}[1;32m${ESC}[2J\xdb`);
  check(v.display[0] === 10, 'bold green is light green');
  feed(v, `${ESC}[Z20;100;200Z`);
  check(v.display[200 * SCREENWIDTH + 100] === 10, 'ESC[Z20 pixel in fg');
  feed(v, `${ESC}[Z22;0;300;9;300;12Z`);
  check(v.display[300 * SCREENWIDTH + 9] === 12 && v.display[300 * SCREENWIDTH + 10] === 0, 'line with explicit colour');
});

test('boot screen: blue, cursor at the top', () => {
  const v = new PicoVga({ font: 0, bootScreen: true, cr2crlf: false, lf2crlf: false });
  check(v.display[SCREENWIDTH * 479] === 4, 'background blue');
  check(v.tx === 0 && v.ty === 0, 'cursor on row 1 (banner removed in this build)');
  feed(v, 'X');
  check(v.display[3 * 16 * SCREENWIDTH] === 4, 'text background stays blue');
});

console.log(fails ? `${fails} of ${checks} checks failed` : `all ${checks} checks passed`);
process.exit(fails ? 1 : 0);
