// Run a program on the emulated machine without the app and save screenshots.
//
//   npm run shot -- <program.bin> <out.png> [seconds ...]
//
// Boots rom.bin with machine.json, loads the program at $0400, jumps to it and
// saves the screen at each given time (default 2 s) as <out>-<seconds>s.png.
import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { deflateSync } from 'node:zlib';
import { parseConfig } from '../emu/config';
import { Machine } from '../emu/machine';
import { SCREENHEIGHT, SCREENWIDTH } from '../emu/picovga';

const [progArg, outArg, ...times] = process.argv.slice(2);
if (!progArg || !outArg) {
  console.log('usage: video-shot <program.bin> <out.png> [seconds ...]');
  process.exit(2);
}
const configPath = resolve(__dirname, '../../machine.json');
const cfg = parseConfig(readFileSync(configPath, 'utf8'));
// VIDEO_OUTPUT=vga|tv50|tv60 overrides machine.json's vga.output.
const videoOutput = process.env.VIDEO_OUTPUT;
if (videoOutput && cfg.vga) cfg.vga.output = videoOutput as 'vga' | 'tv50' | 'tv60';
const m = new Machine(cfg, p => new Uint8Array(readFileSync(resolve(dirname(configPath), p))));
const chip = m.video;
if (!chip) { console.log('machine.json has no video chip (vga.videoChip)'); process.exit(2); }

m.reset();
m.run(cfg.clockHz * 0.5); // let the ROM start
const prog = readFileSync(resolve(progArg));
prog.forEach((b, i) => m.poke(0x0400 + i, b));
m.cpu.pc = 0x0400;

const start = m.cpu.cycles;
const out = resolve(outArg).replace(/\.png$/, '');
for (const t of (times.length ? times : ['2']).map(Number).sort((a, b) => a - b)) {
  const target = start + Math.round(cfg.clockHz * t);
  if (m.cpu.cycles < target) m.run(target - m.cpu.cycles);
  chip.frameReady = false;
  chip.requestFrame();
  while (!chip.frameReady) m.run(1000);
  const file = `${out}-${t}s.png`;
  writeFileSync(file, png(chip.frame, SCREENWIDTH, SCREENHEIGHT));
  console.log(`${file}  (PC=$${m.cpu.pc.toString(16)})`);
}

/** RGBA (0xAABBGGRR words) to a PNG file. */
function png(rgba: Uint32Array, w: number, h: number): Buffer {
  const raw = Buffer.alloc((w * 3 + 1) * h);
  for (let y = 0; y < h; y++) {
    const o = y * (w * 3 + 1);
    for (let x = 0; x < w; x++) {
      const c = rgba[y * w + x];
      raw[o + 1 + x * 3] = c & 0xff;
      raw[o + 2 + x * 3] = (c >> 8) & 0xff;
      raw[o + 3 + x * 3] = (c >> 16) & 0xff;
    }
  }
  const chunk = (type: string, data: Buffer) => {
    const len = Buffer.alloc(4); len.writeUInt32BE(data.length);
    const td = Buffer.concat([Buffer.from(type, 'ascii'), data]);
    const crc = Buffer.alloc(4); crc.writeUInt32BE(crc32(td));
    return Buffer.concat([len, td, crc]);
  };
  const ihdr = Buffer.alloc(13);
  ihdr.writeUInt32BE(w, 0); ihdr.writeUInt32BE(h, 4);
  ihdr[8] = 8; ihdr[9] = 2; // 8-bit RGB
  return Buffer.concat([
    Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]),
    chunk('IHDR', ihdr), chunk('IDAT', deflateSync(raw)), chunk('IEND', Buffer.alloc(0)),
  ]);
}

function crc32(buf: Buffer): number {
  let c = ~0;
  for (const b of buf) {
    c ^= b;
    for (let k = 0; k < 8; k++) c = c & 1 ? (c >>> 1) ^ 0xedb88320 : c >>> 1;
  }
  return ~c >>> 0;
}
