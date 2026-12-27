// Headless check: boot rom.bin with machine.json, drive the PS/2 keyboard and
// the serial port, and look for the expected text on the VGA screen. Then check
// the PS/2-to-ASCII adapter emulation on its own.
import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { parseConfig } from '../emu/config';
import { Machine } from '../emu/machine';
import { Ps2Keyboard } from '../emu/ps2keyboard';
import { IRQ_CA1, IRQ_CB1, Via6522 } from '../emu/via6522';

const configPath = resolve(process.argv[2] ?? resolve(__dirname, '../../machine.json'));
const cfg = parseConfig(readFileSync(configPath, 'utf8'));
// RAM keeps the config's power-up contents (random by default), as on the board.
const m = new Machine(cfg, p => new Uint8Array(readFileSync(resolve(dirname(configPath), p))));
if (m.romBanks().some(b => b.banks.includes('low'))) m.selectRomBank('rom', 'low'); // BASIC, whatever the config starts with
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
expectScreen('PRINT via the keyboard', /^ ?14$/m);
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

// The ROM switch: flip to the high bank (the shell and the monitor in boot/) and reset.
// This machine has no SD card: the shell must say so and still take commands.
if (m.romBanks().some(b => b.banks.includes('high'))) {
  m.selectRomBank('rom', 'high');
  m.reset();
  m.serialTerm.clear();
  secs(1);
  if (/No SD card[\s\S]*#\s*$/.test(m.serialTerm.text())) console.log('ok   - high ROM bank: the shell starts without a card');
  else { failures++; console.log(`FAIL - high ROM bank, shell: serial shows\n${m.serialTerm.text()}\n---`); }
  m.keyboard!.type('mon\n');
  secs(1);
  m.keyboard!.type('C000.C00F\n');
  secs(1);
  // The monitor ends lines with CR only, so with lf2crlf off the last line is what's left.
  const tail = m.serialTerm.text();
  if (/C008: 02 84 A9 1F 8D 03 84 60/.test(tail)) console.log('ok   - high ROM bank: monitor dumps memory');
  else { failures++; console.log(`FAIL - high ROM bank: serial shows\n${tail}\n---`); }
}

// The basic command: to BASIC in the other half of the ROM, and back with CALL 752 or a reset.
if (cfg.regions.some(r => r.bankSelect)) {
  const ok = (what: string, good: boolean) => {
    if (good) console.log(`ok   - ${what}`);
    else { failures++; console.log(`FAIL - ${what}: bank ${m.romBanks()[0].bank}, serial shows\n${m.serialTerm.text()}\n---`); }
  };
  const bank = () => m.romBanks()[0].bank;
  const text = () => m.serialTerm.text();
  m.selectRomBank('rom', 'high');
  m.reset();
  secs(1);
  for (let round = 1; round <= 3; round++) {
    m.serialTerm.clear();
    m.keyboard!.type('basic\n');
    secs(2);
    ok(`basic starts BASIC (${round})`, bank() === 'low' && /Bytes free/.test(text()));
    m.keyboard!.type('\n');
    secs(2);
    m.keyboard!.type('PRINT 6*7\n');
    secs(1);
    ok(`BASIC works (${round})`, /Ready[\s\S]*42/.test(text()));
    m.serialTerm.clear();
    m.keyboard!.type('10 PRINT 1\nSAVE "X"\n');
    secs(5);
    m.keyboard!.type('LIST\n');
    secs(1);
    ok(`SAVE without a card says so and keeps the program (${round})`, /No SD card\s+Ready\s+LIST\s+10 PRINT 1/.test(text()));
    m.serialTerm.clear();
    if (round < 3) { m.keyboard!.type('CALL 752\n'); secs(2); } else { m.reset(); secs(1); }
    ok(`${round < 3 ? 'CALL 752' : 'a reset'} goes back to the shell (${round})`, bank() === 'high' && /#\s*$/.test(text()));
    m.serialTerm.clear();
    m.keyboard!.type('help\n');
    secs(1);
    ok(`the shell takes commands after it (${round})`, text().length > 20);
  }
}

// The keyboard's two wires: the bits at each falling edge of the clock.
{
  const via = new Via6522('via');
  const kb = new Ps2Keyboard(via, { ...cfg.keyboard!, via: 'via', mode: 'ps2', dataPin: 0x80, dataPort: 'A', interrupt: 'CA1' }, cfg.clockHz);
  via.write(0x0c, 0x00);        // PCR: CA1 on the falling edge
  let bits = '';
  kb.key('KeyA', true); kb.key('KeyA', false);
  for (let i = 0; i < 20000; i++) { kb.tick(1); if (via.ifr & IRQ_CA1) bits += via.read(1) >> 7; }
  const want = '00011100001' + '00000111111' + '00011100001'; // $1C, $F0, $1C: 0, lowest bit first, odd parity, 1
  if (bits === want) console.log('ok   - PS/2 wires: a key down and up');
  else { failures++; console.log(`FAIL - PS/2 wires: got ${bits}, not ${want}`); }
}

// The ATmega PS/2-to-ASCII adapter: what the 6502 reads on port B at each CB1 strobe.
{
  const via = new Via6522('via');
  via.write(2, 0x00);           // DDRB: inputs, as the ROM sets it
  const kb = new Ps2Keyboard(via, { ...cfg.keyboard!, via: 'via', mode: 'ascii', upperCase: false, dataPort: 'B', interrupt: 'CB1' }, cfg.clockHz);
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
  want('arrows, backspace, escape', [0x0b, 0x0a, 0x1c, 0x0c, 0x08, 0x1b]);
  kb.key('CapsLock', true); kb.key('CapsLock', false); kb.type('a1'); pump();
  want('Caps Lock affects letters only', [0x41, 0x31]);
  kb.key('F1', true); kb.key('F1', false); kb.key('NumpadDivide', true); kb.key('NumpadDivide', false); pump();
  want('keys with no table entry send nothing', []);

  const up = new Ps2Keyboard(via, { ...cfg.keyboard!, via: 'via', mode: 'ascii', upperCase: true, dataPort: 'B', interrupt: 'CB1' }, cfg.clockHz);
  up.type('aZ1;\n');
  up.key('ControlLeft', true); up.key('KeyC', true); up.key('KeyC', false); up.key('ControlLeft', false);
  for (let i = 0; i < 400000; i++) { up.tick(1); if (via.ifr & IRQ_CB1) got.push(via.read(0) & 0x7f); }
  want('upperCase: letters become capitals, Ctrl+C still $03', [0x41, 0x5a, 0x31, 0x3b, 0x0d, 0x03]);
}

console.log(failures ? `${failures} failed` : 'all passed');
process.exit(failures ? 1 : 0);
