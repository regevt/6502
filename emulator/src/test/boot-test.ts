// Headless check: boot rom.bin with machine.json, drive the PS/2 keyboard and
// the serial port, and look for the expected text on the VGA screen. Then check
// the PS/2-to-ASCII adapter emulation on its own.
import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { parseConfig } from '../emu/config';
import { Machine } from '../emu/machine';
import { Ps2Keyboard } from '../emu/ps2keyboard';
import { IRQ_CB1, Via6522 } from '../emu/via6522';

const configPath = resolve(process.argv[2] ?? resolve(__dirname, '../../machine.json'));
const cfg = parseConfig(readFileSync(configPath, 'utf8'));
// RAM keeps the config's power-up contents (random by default), as on the board.
const m = new Machine(cfg, p => new Uint8Array(readFileSync(resolve(dirname(configPath), p))));
m.reset();

const secs = (s: number) => m.run(Math.round(cfg.clockHz * s));
let failures = 0;

function expectScreen(what: string, re: RegExp, timeoutSecs = 5): void {
  for (let t = 0; t < timeoutSecs * 10; t++) {
    if (re.test(m.vga!.text())) { console.log(`ok   - ${what}`); return; }
    secs(0.1);
  }
  failures++;
  console.log(`FAIL - ${what}: ${re} not found. Screen:\n${m.vga!.text()}\n---`);
  console.log(`PC=$${m.cpu.pc.toString(16)}`);
}

// basic/min_mon.s goes straight to an EhBASIC cold start (no [C]old/[W]arm prompt).
expectScreen('EhBASIC cold start on the Pico screen', /Enhanced BASIC[\s\S]*Ready/);

m.keyboard!.type('PRINT 2+3*4\n');
expectScreen('PRINT via the keyboard (port B / CB1)', /^ ?14$/m);
// Wait for the prompt: while BASIC is still printing, its Ctrl+C check reads
// (and drops) any byte that arrives, as on the real machine.
expectScreen('Ready after the keyboard line', /^ ?14\s+Ready\s*$/m);

m.acia!.receive([...'PRINT 7*6\r'].map(c => c.charCodeAt(0)));
expectScreen('PRINT via ACIA serial', /^ ?42$/m);

m.keyboard!.type('FOR I=1 TO 3:PRINT I*I;:NEXT\n');
expectScreen('FOR loop', /1 +4 +9/);

m.keyboard!.type('print "Hello, World!"\n');
expectScreen('lower-case typing arrives as capitals', /^HELLO, WORLD!$/m);

m.keyboard!.type('10 GOTO 10\nRUN\n');
secs(0.5);
m.keyboard!.key('ControlLeft', true); m.keyboard!.key('KeyC', true);
m.keyboard!.key('KeyC', false); m.keyboard!.key('ControlLeft', false);
expectScreen('Ctrl+C breaks a running program', /Break in line 10/);

if (!/Ready/.test(m.serialTerm.text())) { failures++; console.log('FAIL - output is echoed on the ACIA too'); }
else console.log('ok   - output is echoed on the ACIA too');

// The ROM switch: flip to the high bank (the monitor in boot/boot.s) and reset.
if (m.romBanks().some(b => b.banks.includes('high'))) {
  m.selectRomBank('rom', 'high');
  m.reset();
  m.serialTerm.clear();
  secs(1);
  m.keyboard!.type('C000.C00F\n');
  secs(1);
  // The monitor ends lines with CR only, so with lf2crlf off the last line is what's left.
  const tail = m.serialTerm.text();
  if (/C008: 02 84 A9 1F 8D 03 84 60/.test(tail)) console.log('ok   - high ROM bank: monitor dumps memory');
  else { failures++; console.log(`FAIL - high ROM bank: serial shows\n${tail}\n---`); }
}

// The ATmega PS/2-to-ASCII adapter: what the 6502 reads on port B at each CB1 strobe.
{
  const via = new Via6522('via');
  via.write(2, 0x00);           // DDRB: inputs, as the ROM sets it
  const kb = new Ps2Keyboard(via, { ...cfg.keyboard!, via: 'via', mode: 'ascii', upperCase: false }, cfg.clockHz);
  const got: number[] = [];
  const pump = () => {
    for (let i = 0; i < 400000; i++) {
      kb.tick(1);
      if (via.ifr & IRQ_CB1) { got.push(via.read(0) & 0x7f); } // reading ORB clears the flag
    }
  };
  const want = (what: string, exp: number[]) => {
    const ok = got.length === exp.length && got.every((b, i) => b === exp[i]);
    if (ok) console.log(`ok   - ASCII adapter: ${what}`);
    else { failures++; console.log(`FAIL - ASCII adapter: ${what}: got ${got.map(b => '$' + b.toString(16)).join(' ')}`); }
    got.length = 0;
  };
  kb.type('Hi 5!\n'); pump();
  want('text, shift and Enter', [...'Hi 5!\r'].map(c => c.charCodeAt(0)));
  kb.key('ControlLeft', true); kb.key('KeyC', true); kb.key('KeyC', false); kb.key('ControlLeft', false); pump();
  want('Ctrl+C sends $03', [0x03]);
  for (const k of ['ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Backspace', 'Escape']) { kb.key(k, true); kb.key(k, false); }
  pump();
  want('arrows, backspace, escape', [0x0b, 0x0a, 0x08, 0x0c, 0x08, 0x1b]);
  kb.key('CapsLock', true); kb.key('CapsLock', false); kb.type('a1'); pump();
  want('Caps Lock affects letters only', [0x41, 0x31]);
  kb.key('F1', true); kb.key('F1', false); kb.key('NumpadDivide', true); kb.key('NumpadDivide', false); pump();
  want('keys with no table entry send nothing', []);

  const up = new Ps2Keyboard(via, { ...cfg.keyboard!, via: 'via', mode: 'ascii', upperCase: true }, cfg.clockHz);
  up.type('aZ1;\n');
  up.key('ControlLeft', true); up.key('KeyC', true); up.key('KeyC', false); up.key('ControlLeft', false);
  for (let i = 0; i < 400000; i++) { up.tick(1); if (via.ifr & IRQ_CB1) got.push(via.read(0) & 0x7f); }
  want('upperCase: letters become capitals, Ctrl+C still $03', [0x41, 0x5a, 0x31, 0x3b, 0x0d, 0x03]);
}

console.log(failures ? `${failures} failed` : 'all passed');
process.exit(failures ? 1 : 0);
