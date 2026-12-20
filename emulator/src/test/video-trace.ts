// Record what the video chip sees while a program runs, for checking the Pico
// firmware's renderer against this emulator (pico-video-chip/host/replay.c).
//
//   node dist/test/video-trace.js <program.bin> <out-dir> [seconds ...]
//
// Writes <out-dir>/trace.bin and, for each time, <out-dir>/frame-<n>.rgba (the
// emulator's 640x480 frame, little-endian 0xAABBGGRR words).
//
// trace.bin is the chip's input in order:
//   [reg 1-3, value]        a 6502 write to the chip (console writes are left out)
//   [0x80 | line>>8, line]  start of VGA line 0-524
//   [0xFF, n]               frame request: draw the next whole frame, then compare it with frame-n
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { parseConfig } from '../emu/config';
import { Machine } from '../emu/machine';

const [progArg, outArg, ...times] = process.argv.slice(2);
if (!progArg || !outArg) {
  console.log('usage: video-trace <program.bin> <out-dir> [seconds ...]');
  process.exit(2);
}
const configPath = resolve(__dirname, '../../machine.json');
const cfg = parseConfig(readFileSync(configPath, 'utf8'));
// The firmware check (host/replay.c) compares VGA frames in full 12-bit colour.
if (cfg.vga) { cfg.vga.output = 'vga'; cfg.vga.rgb333 = false; }
const m = new Machine(cfg, p => new Uint8Array(readFileSync(resolve(dirname(configPath), p))));
const chip = m.video;
if (!chip) { console.log('machine.json has no video chip (vga.videoChip)'); process.exit(2); }
mkdirSync(outArg, { recursive: true });

const trace: number[] = [];
const write = chip.write.bind(chip);
chip.write = (reg: number, v: number) => {
  if (reg & 3) trace.push(reg & 3, v & 0xff);
  write(reg, v);
};
const hooks = chip as unknown as { beginLine: (v: number) => void };
const beginLine = hooks.beginLine.bind(chip);
hooks.beginLine = (v: number) => { trace.push(0x80 | (v >> 8), v & 0xff); beginLine(v); };

m.reset();
m.run(cfg.clockHz * 0.5);
readFileSync(resolve(progArg)).forEach((b, i) => m.poke(0x0400 + i, b));
m.cpu.pc = 0x0400;

const start = m.cpu.cycles;
let n = 0;
for (const t of (times.length ? times : ['5']).map(Number).sort((a, b) => a - b)) {
  const target = start + Math.round(cfg.clockHz * t);
  if (m.cpu.cycles < target) m.run(target - m.cpu.cycles);
  chip.frameReady = false;
  chip.requestFrame();
  trace.push(0xff, n);
  while (!chip.frameReady) m.run(1000);
  writeFileSync(resolve(outArg, `frame-${n}.rgba`), Buffer.from(chip.frame.buffer));
  console.log(`frame-${n}: ${t}s`);
  n++;
}
writeFileSync(resolve(outArg, 'trace.bin'), Buffer.from(trace));
console.log(`trace.bin: ${trace.length} bytes`);
