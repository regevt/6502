// SD card emulation tests. Part 1 bit-bangs SPI through a VIA exactly the way
// programs/sd_test does (data with CLK low, CLK high, then read MISO). Part 2
// assembles programs/sd_test itself and runs it on the emulated machine.
import { execFileSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { parseConfig } from '../emu/config';
import { Machine } from '../emu/machine';
import { crc7, SdCard } from '../emu/sdcard';
import { Via6522 } from '../emu/via6522';

let failures = 0;
const ok = (cond: boolean, what: string, detail = '') => {
  if (cond) console.log(`ok   - ${what}`);
  else { failures++; console.log(`FAIL - ${what}${detail ? ': ' + detail : ''}`); }
};
const hex = (b: number[]) => b.map(x => x.toString(16).padStart(2, '0')).join(' ');

// A 64 KB image: block n starts with "BLOCK n", then a pattern.
function testImage(blocks = 128): Uint8Array {
  const img = new Uint8Array(blocks * 512);
  for (let b = 0; b < blocks; b++) {
    const text = `BLOCK ${b} `;
    for (let i = 0; i < 512; i++) img[b * 512 + i] = i < text.length ? text.charCodeAt(i) : (b + i) & 0xff;
  }
  return img;
}

// ------------------------------------------------------------------ part 1: SPI through the VIA

const CLK = 0x04, CS = 0x08, MISO = 0x10, MOSI = 0x20;

function rig(opts: { sdhc?: boolean; image?: Uint8Array | null } = {}) {
  const via = new Via6522('via');
  const sd = new SdCard(via, { port: 'A', cs: CS, clk: CLK, mosi: MOSI, miso: MISO });
  sd.sdhc = opts.sdhc ?? true;
  sd.image = opts.image === undefined ? testImage() : opts.image;
  via.write(1, CS | MOSI); // ORA: deselected, MOSI high
  via.write(3, CS | MOSI | CLK); // DDRA
  const writes: number[] = [];
  sd.onWrite = off => writes.push(off);
  let selected = false;
  const out = (v: number) => via.write(1, (selected ? 0 : CS) | v);
  /** sd_byte_send: one byte out and in, MSB first. */
  const xfer = (b: number) => {
    let r = 0;
    for (let i = 7; i >= 0; i--) {
      const bit = (b >> i) & 1 ? MOSI : 0;
      out(bit); out(bit | CLK);
      r = (r << 1) | ((via.read(1) & MISO) ? 1 : 0);
    }
    return r;
  };
  const select = (s: boolean) => { selected = s; out(MOSI); };
  /** Send a command; return the first non-$FF byte (R1) and the bytes after it. */
  const cmd = (index: number, arg: number, extra = 0, crc?: number) => {
    const c = [0x40 | index, (arg >>> 24) & 0xff, (arg >> 16) & 0xff, (arg >> 8) & 0xff, arg & 0xff];
    select(true); xfer(0xff);
    for (const b of c) xfer(b);
    xfer(crc ?? ((crc7(c) << 1) | 1));
    let r1 = 0xff;
    for (let i = 0; i < 16 && r1 === 0xff; i++) r1 = xfer(0xff);
    const rest: number[] = [];
    for (let i = 0; i < extra; i++) rest.push(xfer(0xff));
    return { r1, rest };
  };
  const end = () => { xfer(0xff); select(false); xfer(0xff); };
  const init = () => {
    const steps = [cmd(0, 0).r1]; end();
    steps.push(cmd(8, 0x1aa, 4).r1); end();
    let r = 1;
    for (let i = 0; i < 10 && r !== 0; i++) { cmd(55, 0); end(); r = cmd(41, 0x40000000).r1; end(); }
    steps.push(r);
    return steps;
  };
  /** Read data token + 512 bytes after a read command. */
  const readData = () => {
    let t = 0xff;
    for (let i = 0; i < 64 && t === 0xff; i++) t = xfer(0xff);
    const d: number[] = [];
    for (let i = 0; i < 512; i++) d.push(xfer(0xff));
    xfer(0xff); xfer(0xff); // CRC
    return { token: t, data: d };
  };
  return { via, sd, xfer, cmd, end, init, readData, select, writes };
}

{
  const r = rig();
  const steps = r.init();
  ok(steps[0] === 0x01 && steps[1] === 0x01 && steps[2] === 0x00, 'init: CMD0 idle, CMD8 accepted, ACMD41 ready', hex(steps));

  const c8 = rig(); c8.cmd(0, 0); c8.end();
  const if8 = c8.cmd(8, 0x1aa, 4); c8.end();
  ok(if8.r1 === 0x01 && hex(if8.rest) === '00 00 01 aa', 'CMD8 echoes the check pattern', hex(if8.rest));

  const ocr = r.cmd(58, 0, 4); r.end();
  ok(ocr.r1 === 0x00 && (ocr.rest[0] & 0xc0) === 0xc0, 'CMD58: powered up, CCS set (SDHC)', hex(ocr.rest));

  const rd = r.cmd(17, 5); const blk = r.readData(); r.end();
  ok(rd.r1 === 0x00 && blk.token === 0xfe && String.fromCharCode(...blk.data.slice(0, 7)) === 'BLOCK 5',
    'CMD17 reads block 5 (SDHC block address)');

  const wdata = Array.from({ length: 512 }, (_, i) => (i * 3) & 0xff);
  const wr = r.cmd(24, 9);
  r.xfer(0xff); r.xfer(0xfe); for (const b of wdata) r.xfer(b); r.xfer(0xff); r.xfer(0xff);
  let resp = 0xff; for (let i = 0; i < 8 && resp === 0xff; i++) resp = r.xfer(0xff);
  let busy = 0; while (r.xfer(0xff) === 0x00 && busy < 100) busy++;
  r.end();
  ok(wr.r1 === 0x00 && (resp & 0x1f) === 0x05 && r.writes[0] === 9 * 512, 'CMD24 writes block 9 (data accepted, then busy)', `r1 ${wr.r1} resp ${resp}`);
  r.cmd(17, 9); const back = r.readData(); r.end();
  ok(back.data.every((b, i) => b === wdata[i]), 'block 9 reads back what was written');

  r.cmd(18, 2); const m1 = r.readData(); const m2 = r.readData();
  const stop = r.cmd(12, 0); r.end();
  ok(String.fromCharCode(...m1.data.slice(0, 7)) === 'BLOCK 2' && String.fromCharCode(...m2.data.slice(0, 7)) === 'BLOCK 3' && stop.r1 === 0x00,
    'CMD18 streams blocks 2, 3 until CMD12');

  const bad = rig(); const b0 = bad.cmd(0, 0, 0, 0x00).r1; bad.end();
  ok(b0 === 0x09, 'CMD0 with a bad CRC is rejected (CRC error)', hex([b0]));

  const early = rig(); early.cmd(0, 0); early.end();
  const e17 = early.cmd(17, 0).r1; early.end();
  ok(e17 === 0x05, 'read before ACMD41 finishes is refused (idle + illegal)', hex([e17]));

  const none = rig({ image: null });
  ok(none.cmd(0, 0).r1 === 0xff, 'no card: nothing answers, MISO stays high');

  const sdsc = rig({ sdhc: false }); sdsc.init();
  sdsc.cmd(17, 4 * 512); const s4 = sdsc.readData(); sdsc.end();
  const ocr2 = sdsc.cmd(58, 0, 4); sdsc.end();
  ok(String.fromCharCode(...s4.data.slice(0, 7)) === 'BLOCK 4' && (ocr2.rest[0] & 0x40) === 0, 'SDSC: byte addresses, CCS clear');

  const csd = r.cmd(9, 0); const t = csd.r1 === 0 ? (() => { let x = 0xff; while (x === 0xff) x = r.xfer(0xff); return x; })() : 0;
  const reg: number[] = []; for (let i = 0; i < 16; i++) reg.push(r.xfer(0xff)); r.end();
  const cSize = ((reg[7] & 0x3f) << 16) | (reg[8] << 8) | reg[9];
  ok(t === 0xfe && reg[0] >> 6 === 1 && (cSize + 1) * 1024 === Math.max(1024, r.sd.blocks),
    'CMD9: CSD v2 with the image size', `C_SIZE ${cSize}`);
}

// ------------------------------------------------------------------ part 2: programs/sd_test on the machine

{
  const root = resolve(__dirname, '../../..');
  const src = join(root, '6502/programs/sd_test');
  const stubs = resolve(__dirname, '../../src/test/fixtures/sd-stubs.s');
  let ca65 = '';
  for (const c of ['ca65', '/opt/homebrew/bin/ca65', '/usr/local/bin/ca65']) {
    try { execFileSync(c, ['--version'], { stdio: 'ignore' }); ca65 = c; break; } catch { /* next */ }
  }
  if (!ca65 || !existsSync(src)) {
    console.log('skip - programs/sd_test on the machine (needs ca65 and 6502/programs/sd_test)');
  } else {
    const ld65 = ca65.replace(/ca65$/, 'ld65');
    const dir = mkdtempSync(join(tmpdir(), 'sdtest-'));
    writeFileSync(join(dir, 'sd_test.s'), readFileSync(src));
    execFileSync(ca65, ['--cpu', '65C02', '-o', join(dir, 'sd_test.o'), join(dir, 'sd_test.s')]);
    execFileSync(ca65, ['--cpu', '65C02', '-o', join(dir, 'stubs.o'), stubs]);
    execFileSync(ld65, ['-C', join(root, '6502/programs/program.cfg'), '-o', join(dir, 'sd_test.bin'), join(dir, 'sd_test.o'), join(dir, 'stubs.o')]);
    const bin = readFileSync(join(dir, 'sd_test.bin'));

    const cfgPath = resolve(__dirname, '../../machine.json');
    const cfg = parseConfig(readFileSync(cfgPath, 'utf8'));
    const m = new Machine(cfg, p => new Uint8Array(readFileSync(resolve(cfgPath, '..', p))), () => testImage());
    m.reset();
    for (let i = 0; i < 20; i++) m.run(100000); // let the ROM set up the VIA and ACIA
    let out = '';
    m.onSerialByte = b => { out += String.fromCharCode(b); };
    bin.forEach((b, i) => m.poke(0x0400 + i, b));
    m.cpu.pc = 0x0400;
    let result = '';
    for (let i = 0; i < 200 && result !== 'stopped'; i++) result = m.run(100000);
    ok(result === 'stopped' && !/reset failed/.test(out), 'sd_test: card initialises', result);
    ok(/42 4C 4F 43 4B 20 30 20/.test(out) && /BLOCK 0 /.test(out), 'sd_test: dumps block 0');
    ok(/42 4C 4F 43 4B 20 31 20/.test(out) && /BLOCK 1 /.test(out), 'sd_test: dumps block 1');
    if (failures) console.log(out.split('\n').slice(0, 6).join('\n'));
  }
}

console.log(failures ? `${failures} failed` : 'all passed');
process.exit(failures ? 1 : 0);
