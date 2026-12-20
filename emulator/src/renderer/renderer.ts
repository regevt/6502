import './host';
import { hex2, hex4, MachineConfig, num, parseConfig } from '../emu/config';
import { disassemble } from '../emu/disasm';
import { Machine } from '../emu/machine';
import { Terminal } from '../emu/terminal';
import { PALETTE, SCREENHEIGHT, SCREENWIDTH } from '../emu/picovga';
import { FONT_NAMES } from '../emu/picoFonts';
import { Via6522 } from '../emu/via6522';
import { Acia6551 } from '../emu/acia6551';

const $ = <T extends HTMLElement = HTMLElement>(id: string) => document.getElementById(id) as T;


let machine: Machine | null = null;
let config: MachineConfig | null = null;
let configPath = '';
let running = true;
let speed: number | 'max' = 1;
let lastFrame = performance.now();
let cyclesThisSecond = 0;
let secondStart = performance.now();
let lastStop = '';
const heldKeys = new Set<string>();

// ---------------------------------------------------------------- setup

function showError(msg: string | null): void {
  const el = $('error');
  el.hidden = !msg;
  el.textContent = msg ?? '';
}

async function loadMachine(text: string, path: string): Promise<void> {
  const breakpoints = machine ? [...machine.breakpoints] : [];
  try {
    const cfg = parseConfig(text);
    // ROM images are read up front so the Machine can load them synchronously.
    const files = new Map<string, Uint8Array>();
    for (const r of cfg.regions) if (r.type === 'rom' && r.file) files.set(r.file, await window.host.readFile(r.file));
    // The SD image: the one inserted from the toolbar, else the config's (absent = no card).
    const sdPath = sdInserted ?? cfg.sdcard?.image ?? null;
    await sdSaving; // don't read the image back while blocks are still being saved
    const sdData = sdPath && sdInserted !== '' ? await window.host.readFileOptional(sdPath) : null;
    const m = new Machine(cfg, p => files.get(p)!, () => sdData);
    if (m.sd) {
      sdImagePath = sdData ? sdPath : null;
      m.onSdWrite = (off, data) => saveSdBlock(off, data);
    }
    for (const b of breakpoints) m.breakpoints.add(b);
    // Keep the switch where the user left it when the same config or ROM is reloaded.
    for (const { region, banks } of m.romBanks()) {
      const chosen = bankChoice.get(region);
      if (chosen && banks.includes(chosen)) m.selectRomBank(region, chosen);
    }
    m.reset();
    machine = m;
    config = cfg;
    configPath = path;
    showError(null);
    ($('config-text') as HTMLTextAreaElement).value = text;
    $('config-path').textContent = path;
    $('machine-name').textContent = cfg.name;
    setupScreen();
    renderMap();
    renderBreakpoints();
    renderRomBanks();
    renderSd();
    window.host.watchFiles([...files.keys()]);
    lastStop = '';
  } catch (e) {
    showError(`Could not build the machine from ${path}:\n${(e as Error).message}`);
  }
}

// ---------------------------------------------------------------- SD card

/** Image chosen with "Insert…" ('' = ejected); undefined = use the config's. */
let sdInserted: string | undefined;
let sdImagePath: string | null = null;

/** Save written blocks to the image file, in order. */
let sdSaving = Promise.resolve();
function saveSdBlock(offset: number, data: Uint8Array): void {
  const path = sdImagePath;
  if (!path) return;
  const copy = data.slice();
  sdSaving = sdSaving.then(() => window.host.writeFileAt(path, offset, copy)).catch(e => {
    showError(`Could not save SD card block to ${path}:\n${(e as Error).message}`);
  });
}

function renderSd(): void {
  const sd = machine?.sd;
  $('sd-group').hidden = !sd;
  if (!sd) return;
  const name = sdImagePath ? sdImagePath.split('/').pop() : null;
  $('sd-state').textContent = name ? `SD: ${name}` : 'SD: no card';
  $('sd-state').title = sdImagePath ? `${sdImagePath}\n${sd.state}` : 'No card in the socket';
  ($('btn-sd-eject') as HTMLButtonElement).disabled = !sdImagePath;
}

$('btn-sd-insert').onclick = async () => {
  const f = await window.host.chooseFile('Insert SD card image', ['img', 'bin', 'iso']);
  if (!f || !machine?.sd) return;
  sdInserted = f.path;
  sdImagePath = f.path;
  machine.sd.image = f.data;
  machine.sd.powerOn();
  renderSd();
};

$('btn-sd-eject').onclick = () => {
  if (!machine?.sd) return;
  sdInserted = '';
  sdImagePath = null;
  machine.sd.image = null;
  machine.sd.powerOn();
  renderSd();
};

// ---------------------------------------------------------------- ROM bank switch

const bankChoice = new Map<string, string>();
const bankSelect = $<HTMLSelectElement>('rom-bank');

function renderRomBanks(): void {
  const all = machine?.romBanks() ?? [];
  $('rom-bank-group').hidden = all.length === 0;
  bankSelect.replaceChildren();
  for (const { region, banks, bank } of all) {
    for (const b of banks) {
      const off = config?.regions.find(r => r.name === region)?.banks?.[b];
      const o = new Option(`${all.length > 1 ? region + ': ' : ''}${b} ($${hex4(num(off))})`, JSON.stringify([region, b]));
      o.selected = b === bank;
      bankSelect.add(o);
    }
  }
}

bankSelect.onchange = () => {
  if (!machine) return;
  const [region, bank] = JSON.parse(bankSelect.value) as [string, string];
  machine.selectRomBank(region, bank);
  bankChoice.set(region, bank);
  // Like flipping SW2 and pressing reset on the board.
  pressReset();
  renderRomBanks();
};

async function reloadFromDisk(): Promise<void> {
  const r = await window.host.loadConfig();
  if (!r) {
    showError('No machine config yet.\nChoose your machine.json with File › Open Machine Config… (or the Config tab).\nThe app remembers it for next time.');
    showTab('config');
    return;
  }
  await loadMachine(r.text, r.path);
}

// ---------------------------------------------------------------- VGA screen

const canvas = $<HTMLCanvasElement>('vga');
const ctx = canvas.getContext('2d', { alpha: false })!;

// RGBA (little-endian Uint32) for each of the firmware's 16 colours.
const PAL32 = new Uint32Array(PALETTE.map(([r, g, b]) => ((0xff << 24) | (b << 16) | (g << 8) | r) >>> 0));
const image = new ImageData(SCREENWIDTH, SCREENHEIGHT);
const image32 = new Uint32Array(image.data.buffer);

function setupScreen(): void {
  const v = config?.vga;
  canvas.width = SCREENWIDTH;
  canvas.height = SCREENHEIGHT;
  canvas.style.width = `${SCREENWIDTH * 1.5}px`;
  $('screen-info').textContent = v
    ? (v.videoChip ? 'Pico console + video chip' : 'Pico console')
      + (v.videoChip ? ` · ${({ vga: 'VGA 640×480 60 Hz', tv50: 'TV 240 lines 50 Hz', tv60: 'TV 240 lines 60 Hz' })[v.output ?? 'vga']}`
        + ((v.rgb333 ?? true) ? ' · 3-3-3 colour' : '') : ' · 640×480') + ` · font ${FONT_NAMES[v.font] ?? FONT_NAMES[0]} · ` + (v.region
      ? `on the bus: writes to ${v.region} ($${hex4(num(config!.regions.find(r => r.name === v.region)?.start))})`
      : `data on ${v.via} port ${v.dataPort}, latched on ${v.edge} edge of port ${v.strobePort} mask $${hex2(num(v.strobeMask))}`)
    : 'No VGA board in this config';
  if (machine?.vga) machine.vga.dirty = true;
  else { ctx.fillStyle = '#000'; ctx.fillRect(0, 0, canvas.width, canvas.height); }
}

// The Pico's own 500 ms cursor timer runs on wall-clock time, independent of the 6502.
setInterval(() => machine?.vga?.blink(), 500);

function drawScreen(): void {
  const chip = machine?.video;
  if (chip) {
    // The chip draws a frame line by line as the 6502 runs. While it is paused,
    // draw the current state in one go so typing into the console still shows.
    if (!running && !chip.frameReady && machine!.vga!.dirty) chip.composeNow();
    if (chip.frameReady) {
      chip.frameReady = false;
      machine!.vga!.dirty = false;
      image32.set(chip.frame);
      ctx.putImageData(image, 0, 0);
    }
    chip.requestFrame();
    return;
  }
  const v = machine?.vga;
  if (!v) return;
  v.vblank();
  if (!v.dirty) return;
  v.dirty = false;
  const src = v.display;
  for (let i = 0; i < src.length; i++) image32[i] = PAL32[src[i] & 0x0f];
  ctx.putImageData(image, 0, 0);
}

function releaseHeldKeys(): void {
  for (const code of heldKeys) machine?.keyboard?.key(code, false);
  heldKeys.clear();
}

canvas.addEventListener('focus', () => canvas.parentElement!.classList.add('focused'));
canvas.addEventListener('blur', () => { canvas.parentElement!.classList.remove('focused'); releaseHeldKeys(); });
canvas.addEventListener('keydown', e => {
  if (e.ctrlKey && e.shiftKey && e.code === 'KeyI') return; // leave DevTools shortcut alone
  if (e.ctrlKey && e.shiftKey && e.code === 'KeyV') { e.preventDefault(); pasteToKeyboard(); return; }
  if (machine?.keyboard?.key(e.code, true)) { heldKeys.add(e.code); e.preventDefault(); }
});
canvas.addEventListener('keyup', e => {
  if (heldKeys.delete(e.code)) { machine?.keyboard?.key(e.code, false); e.preventDefault(); }
});
canvas.addEventListener('paste', e => {
  const text = e.clipboardData?.getData('text');
  if (text) { machine?.keyboard?.type(text); e.preventDefault(); }
});
async function pasteToKeyboard(): Promise<void> {
  const text = await navigator.clipboard.readText().catch(() => '');
  if (text) machine?.keyboard?.type(text);
}

// ---------------------------------------------------------------- serial console

const serialEl = $('serial');
function drawSerial(): void {
  const t: Terminal | undefined = machine?.serialTerm;
  if (!t || !t.dirty) return;
  t.dirty = false;
  serialEl.textContent = t.text() || ' ';
  serialEl.scrollTop = serialEl.scrollHeight;
}
serialEl.addEventListener('keydown', e => {
  const acia = machine?.acia;
  if (!acia) return;
  let byte: number | null = null;
  if (e.key === 'Enter') byte = ($('serial-crlf') as HTMLInputElement).checked ? 0x0d : 0x0a;
  else if (e.key === 'Backspace') byte = 0x08;
  else if (e.key === 'Escape') byte = 0x1b;
  else if (e.key === 'Tab') byte = 0x09;
  else if (e.ctrlKey && e.key.length === 1 && /[a-z]/i.test(e.key)) byte = e.key.toUpperCase().charCodeAt(0) - 64;
  else if (e.key.length === 1 && !e.ctrlKey && !e.metaKey) byte = serialCase(e.key).charCodeAt(0);
  if (byte !== null) { acia.receive([byte]); e.preventDefault(); }
});
serialEl.addEventListener('paste', e => {
  const text = e.clipboardData?.getData('text');
  if (text && machine?.acia) { machine.acia.receive(textToSerial(serialCase(text))); e.preventDefault(); }
});
$('btn-serial-clear').onclick = () => { machine?.serialTerm.clear(); };

/** Typed or pasted serial input, in capitals when "Capitals" is ticked. */
function serialCase(text: string): string {
  return ($('serial-caps') as HTMLInputElement).checked ? text.replace(/[a-z]/g, c => c.toUpperCase()) : text;
}

function textToSerial(text: string): number[] {
  const cr = ($('serial-crlf') as HTMLInputElement).checked;
  return [...text.replace(/\r\n/g, '\n')].map(c => (c === '\n' ? (cr ? 0x0d : 0x0a) : c.charCodeAt(0) & 0xff));
}

// ---------------------------------------------------------------- run loop

function frame(now: number): void {
  const m = machine;
  if (m && running) {
    const dt = Math.min(now - lastFrame, 100);
    const before = m.cpu.cycles;
    let reason;
    if (speed === 'max') {
      const until = performance.now() + 12;
      do { reason = m.run(20000); } while (reason === 'budget' && performance.now() < until);
    } else {
      reason = m.run(Math.round((m.config.clockHz * dt * speed) / 1000));
    }
    cyclesThisSecond += m.cpu.cycles - before;
    if (reason === 'breakpoint') { pause(`Breakpoint at $${hex4(m.cpu.pc)}`); }
    else if (reason === 'stopped') { pause('CPU executed STP'); }
  }
  lastFrame = now;
  if (now - secondStart >= 500) {
    const mhz = (cyclesThisSecond / ((now - secondStart) / 1000)) / 1e6;
    $('speed-readout').textContent = running ? `${mhz.toFixed(2)} MHz` : '';
    cyclesThisSecond = 0;
    secondStart = now;
  }
  drawScreen();
  drawSerial();
  if (!$('tab-debug').hidden && (!running || now - lastDebugDraw > 200)) drawDebug(now);
  requestAnimationFrame(frame);
}

function updateRunState(): void {
  $('btn-run').textContent = running ? 'Pause' : 'Run';
  const pill = $('run-state');
  const stopped = machine?.cpu.stopped;
  pill.className = 'pill ' + (stopped ? 'stopped' : running ? 'running' : 'paused');
  pill.textContent = stopped ? 'Stopped (STP)' : running ? 'Running' : (lastStop || 'Paused');
}
function pause(reason = ''): void {
  running = false; lastStop = reason; updateRunState(); debugDirty = true;
  if (reason) $<HTMLButtonElement>('btn-run').focus();
  showTab('debug');
}
function resume(): void {
  if (!machine) return;
  machine.resumeFromBreak();
  running = true; lastStop = ''; lastFrame = performance.now(); updateRunState();
}

$('btn-run').onclick = () => (running ? pause() : resume());
$('btn-step').onclick = () => {
  if (!machine) return;
  if (running) pause();
  machine.step();
  debugDirty = true;
};
/** The Reset button: reset the CPU and start the VGA screen and serial terminal afresh. */
function pressReset(): void {
  if (!machine) return;
  machine.reset();
  machine.vga?.powerOn();
  machine.video?.powerOn();
  machine.serialTerm.clear();
  lastStop = '';
}

$('btn-reset').onclick = () => { pressReset(); debugDirty = true; updateRunState(); canvas.focus(); };
$<HTMLSelectElement>('speed').onchange = e => {
  const v = (e.target as HTMLSelectElement).value;
  speed = v === 'max' ? 'max' : parseFloat(v);
};
window.addEventListener('keydown', e => {
  if (document.activeElement === canvas || document.activeElement === serialEl) return;
  if (e.key === 'F9') { e.preventDefault(); running ? pause() : resume(); }
  if (e.key === 'F10') { e.preventDefault(); $('btn-step').click(); }
});

// ---------------------------------------------------------------- debugger

let lastDebugDraw = 0;
let debugDirty = true;
let memBase = 0;

function flag(name: string, on: number): string { return `<span class="${on ? 'on' : ''}">${name}</span>`; }

function drawDebug(now: number): void {
  const m = machine;
  if (!m) return;
  if (!running && !debugDirty) return;
  lastDebugDraw = now;
  debugDirty = false;
  const c = m.cpu;
  $('regs').innerHTML =
    `<span class="k">PC</span><span>$${hex4(c.pc)}</span><span class="k">SP</span><span>$01${hex2(c.sp)}</span>` +
    `<span class="k">A</span><span>$${hex2(c.a)}</span><span class="k">X</span><span>$${hex2(c.x)}</span>` +
    `<span class="k">Y</span><span>$${hex2(c.y)}</span><span class="k">P</span><span class="flags">` +
    flag('N', c.n) + flag('V', c.v) + '<span>-</span><span>-</span>' + flag('D', c.d) + flag('I', c.i) + flag('Z', c.z) + flag('C', c.c) +
    `</span><span class="k">Cycles</span><span>${c.cycles.toLocaleString()}</span>` +
    `<span class="k">IRQ</span><span>${c.irqLine ? 'asserted' : '—'}${c.waiting ? ' (WAI)' : ''}</span>`;

  // Disassembly from a little before PC: walk forward from PC-? isn't reliable, so start at PC.
  const lines: string[] = [];
  let a = c.pc;
  for (let i = 0; i < 18; i++) {
    const d = disassemble(x => m.peek(x), a);
    const bytes = d.bytes.map(hex2).join(' ').padEnd(9);
    const region = m.regionAt(a)?.name ?? '?';
    const bp = m.breakpoints.has(a) ? '●' : ' ';
    const text = `${bp} ${hex4(a)}  ${bytes} ${d.text.padEnd(18)} ${region}`;
    lines.push(a === c.pc ? `<span class="pc">${escapeHtml(text)}</span>` : m.breakpoints.has(a) ? `<span class="bp">${escapeHtml(text)}</span>` : escapeHtml(text));
    a = (a + d.length) & 0xffff;
  }
  $('disasm').innerHTML = lines.join('\n');

  const rows: string[] = [];
  for (let r = 0; r < 16; r++) {
    const base = (memBase + r * 16) & 0xffff;
    let hex = '', asc = '';
    for (let i = 0; i < 16; i++) {
      const v = m.peek(base + i);
      hex += hex2(v) + (i === 7 ? '  ' : ' ');
      asc += v >= 0x20 && v < 0x7f ? String.fromCharCode(v) : '.';
    }
    rows.push(`${hex4(base)}  ${hex} ${asc}`);
  }
  $('hexdump').textContent = rows.join('\n');

  const dev: string[] = [];
  for (const r of m.regions) {
    if (r.device instanceof Via6522) {
      const v = r.device;
      dev.push(`${r.name} (VIA @ $${hex4(r.start)})\n` +
        `  ORA $${hex2(v.ora)} DDRA $${hex2(v.ddra)}  ORB $${hex2(v.orb)} DDRB $${hex2(v.ddrb)}\n` +
        `  PA pins $${hex2(v.outputPins('A'))}  PB pins $${hex2(v.outputPins('B'))}\n` +
        `  IFR $${hex2(v.peek(0xd))} IER $${hex2(v.ier | 0x80)} PCR $${hex2(v.pcr)} ACR $${hex2(v.acr)}\n` +
        `  T1 $${hex4(v.t1c & 0xffff)} (latch $${hex4(v.t1l)})  T2 $${hex4(v.t2c & 0xffff)}`);
    } else if (r.device instanceof Acia6551) {
      const s = r.device;
      dev.push(`${r.name} (ACIA @ $${hex4(r.start)})\n` +
        `  STATUS $${hex2(s.peek(1))} CMD $${hex2(s.command)} CTRL $${hex2(s.control)}  rx queue ${s.pending()}`);
    }
  }
  if (m.keyboard) dev.push(`keyboard  ${m.keyboard.mode} mode, ${m.keyboard.pending()} scancode bytes queued`);
  if (m.sd) {
    const log = m.sd.log.slice(-8).map(l => `  ${l.cmd.padEnd(7)} ${l.arg.toString(16).padStart(8, '0')} -> ${l.response}`);
    dev.push(`SD card  ${m.sd.state}${sdImagePath ? `\n  image ${sdImagePath}` : ''}${log.length ? '\n  last commands:\n' + log.join('\n') : ''}`);
  }
  $('devices').textContent = dev.join('\n\n');
}

function escapeHtml(s: string): string { return s.replace(/&/g, '&amp;').replace(/</g, '&lt;'); }

function parseAddr(s: string): number | null {
  try { const v = num(s.trim().replace(/^(?![$%]|0x)/i, '$')); return v >= 0 && v <= 0xffff ? v : null; } catch { return null; }
}

function setMem(addr: number): void {
  memBase = addr & 0xfff0;
  ($('mem-addr') as HTMLInputElement).value = '$' + hex4(memBase);
  debugDirty = true;
}
$('mem-addr').addEventListener('change', e => { const v = parseAddr((e.target as HTMLInputElement).value); if (v !== null) setMem(v); });
$('mem-prev').onclick = () => setMem((memBase - 0x100) & 0xffff);
$('mem-next').onclick = () => setMem((memBase + 0x100) & 0xffff);
$('mem-pc').onclick = () => machine && setMem(machine.cpu.pc);
$('mem-sp').onclick = () => machine && setMem(0x100 | machine.cpu.sp);

function renderBreakpoints(): void {
  const ul = $('bp-list');
  ul.innerHTML = '';
  for (const b of [...(machine?.breakpoints ?? [])].sort((x, y) => x - y)) {
    const li = document.createElement('li');
    li.textContent = '$' + hex4(b);
    const x = document.createElement('button');
    x.textContent = '×';
    x.title = 'Remove';
    x.onclick = () => { machine?.breakpoints.delete(b); renderBreakpoints(); debugDirty = true; };
    li.append(x);
    ul.append(li);
  }
}
function addBreakpoint(): void {
  const input = $('bp-input') as HTMLInputElement;
  const v = parseAddr(input.value);
  if (v === null || !machine) return;
  machine.breakpoints.add(v);
  input.value = '';
  renderBreakpoints();
  debugDirty = true;
}
$('bp-add').onclick = addBreakpoint;
$('bp-input').addEventListener('keydown', e => { if (e.key === 'Enter') addBreakpoint(); });

// ---------------------------------------------------------------- memory map tab

const TYPE_COLORS: Record<string, string> = { ram: '#4cc38a', rom: '#4fa3ff', via: '#e5b452', acia: '#d27cf0', null: '#6b7280' };

function renderMap(): void {
  const m = machine!, cfg = config!;
  const rows = m.regions.map(r =>
    `<tr><td><span class="swatch" style="background:${TYPE_COLORS[r.type] ?? '#999'}"></span>${r.name}</td>` +
    `<td>${r.type.toUpperCase()}</td><td>$${hex4(r.start)}–$${hex4(r.end)}</td><td>${((r.end - r.start + 1) / 1024).toFixed(r.end - r.start + 1 < 1024 ? 2 : 0)} KiB</td></tr>`);
  $('map-table').innerHTML = `<tr><th>Name</th><th>Type</th><th>Range</th><th>Size</th></tr>${rows.join('')}`;
  const hw: string[] = [`Clock ${(cfg.clockHz / 1e6).toFixed(3)} MHz · unmapped reads $${hex2(num(cfg.unmappedValue, 0xff))}`];
  const rom = cfg.regions.find(r => r.type === 'rom');
  if (rom) hw.push(rom.banks
    ? `ROM image ${rom.file}, banks ${Object.entries(rom.banks).map(([b, o]) => `${b}=$${hex4(num(o))}`).join(", ")} (switch in the toolbar)`
    : `ROM image ${rom.file} from offset $${hex4(num(rom.offset, 0))}`);
  hw.push(`Vectors  NMI $${hex4(m.peek(0xfffa) | (m.peek(0xfffb) << 8))}  RESET $${hex4(m.peek(0xfffc) | (m.peek(0xfffd) << 8))}  IRQ $${hex4(m.peek(0xfffe) | (m.peek(0xffff) << 8))}`);
  if (cfg.keyboard) {
    const k = cfg.keyboard;
    hw.push(`${k.mode === 'ascii' ? 'PS/2 keyboard via ATmega ASCII adapter' : 'PS/2 keyboard (raw scancodes)'} → ${k.via} port ${k.dataPort}, strobe ${k.interrupt}` +
      (k.enablePort ? `, enabled by port ${k.enablePort} mask $${hex2(num(k.enableMask))} (${k.enableActiveHigh === false ? 'active low' : 'active high'})` : '') +
      (k.extendedPrefix ? ', sends E0 for extended keys' : ''));
  }
  if (cfg.serial) hw.push(`Serial console ↔ ${cfg.serial.acia}`);
  $('map-hw').textContent = hw.join('\n');
}

// ---------------------------------------------------------------- tabs, config, files

function showTab(name: string): void {
  document.querySelectorAll<HTMLButtonElement>('.tabs button').forEach(b => b.classList.toggle('active', b.dataset.tab === name));
  document.querySelectorAll<HTMLElement>('.tab').forEach(t => { t.hidden = t.id !== `tab-${name}`; });
  debugDirty = true;
}
document.querySelectorAll<HTMLButtonElement>('.tabs button').forEach(b => { b.onclick = () => showTab(b.dataset.tab!); });

$('cfg-apply').onclick = () => loadMachine(($('config-text') as HTMLTextAreaElement).value, configPath);
$('cfg-save').onclick = async () => {
  const text = ($('config-text') as HTMLTextAreaElement).value;
  try { parseConfig(text); } catch (e) { showError(`Not saved: ${(e as Error).message}`); return; }
  await window.host.saveConfig(text);
  await loadMachine(text, configPath);
};
async function openConfig(): Promise<void> {
  const r = await window.host.chooseConfig();
  if (r) await loadMachine(r.text, r.path);
}
$('cfg-open').onclick = openConfig;
$('config-text').addEventListener('keydown', e => {
  if (e.key === 'Tab') {
    e.preventDefault();
    const ta = e.target as HTMLTextAreaElement, s = ta.selectionStart;
    ta.setRangeText('  ', s, ta.selectionEnd, 'end');
  }
});

window.host.onFileChanged(async () => {
  if (!($('auto-reload') as HTMLInputElement).checked || !config) return;
  await loadMachine(($('config-text') as HTMLTextAreaElement).value, configPath);
  canvas.focus();
});

async function loadBinary(): Promise<void> {
  if (!machine) return;
  const f = await window.host.chooseFile('Load binary into memory', ['bin', 'prg', 'o65', 'rom']);
  if (!f) return;
  const dlg = $<HTMLDialogElement>('load-dialog');
  $('load-title').textContent = `Load ${f.path.split('/').pop()} (${f.data.length} bytes)`;
  dlg.returnValue = '';
  dlg.showModal();
  ($('load-addr') as HTMLInputElement).select();
  await new Promise(r => dlg.addEventListener('close', r, { once: true }));
  if (dlg.returnValue !== 'ok') return;
  const answer = ($('load-addr') as HTMLInputElement).value;
  const addr = parseAddr(answer);
  if (addr === null) { showError(`Not an address: ${answer}`); return; }
  for (let i = 0; i < f.data.length; i++) machine.poke(addr + i, f.data[i]);
  showError(null);
  if (($('load-run') as HTMLInputElement).checked) { machine.cpu.pc = addr; resume(); }
  debugDirty = true;
  canvas.focus();
}
async function typeFile(): Promise<void> {
  const f = await window.host.chooseFile('Type text file on the PS/2 keyboard', ['bas', 'txt']);
  if (f) { machine?.keyboard?.type(new TextDecoder().decode(f.data)); canvas.focus(); }
}
async function serialFile(): Promise<void> {
  const f = await window.host.chooseFile('Send text file to the ACIA', ['woz', 'txt', 'bas', 'hex']);
  if (f && machine?.acia) { machine.acia.receive(textToSerial(new TextDecoder().decode(f.data))); showTab('serial'); }
}
$('btn-load-bin').onclick = loadBinary;
$('btn-type-file').onclick = typeFile;
$('btn-serial-file').onclick = serialFile;

window.host.onMenu(action => {
  if (action === 'open-config') openConfig();
  else if (action === 'reload') reloadFromDisk();
  else if (action === 'load-binary') loadBinary();
  else if (action === 'type-file') typeFile();
  else if (action === 'serial-file') serialFile();
});

// ---------------------------------------------------------------- start

// Hook for automation (see --auto-type in main.ts) and for poking around in DevTools.
(window as unknown as { __emu: unknown }).__emu = {
  get machine() { return machine; },
  type: (text: string) => machine?.keyboard?.type(text),
};

reloadFromDisk().then(() => {
  updateRunState();
  canvas.focus();
  requestAnimationFrame(t => { lastFrame = t; frame(t); });
});
