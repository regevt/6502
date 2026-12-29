import './host';
import { asciiName, hex2, hex4, MachineConfig, num, parseConfig } from '../emu/config';
import { disassemble } from '../emu/disasm';
import { Machine } from '../emu/machine';
import { Terminal } from '../emu/terminal';
import { PALETTE, SCREENHEIGHT, SCREENWIDTH } from '../emu/picovga';
import { FONT_NAMES } from '../emu/picoFonts';
import { Via6522 } from '../emu/via6522';
import { Acia6551 } from '../emu/acia6551';
import { Fat, FatEntry } from '../emu/fat';
import { SymbolFile, SymbolTable } from '../emu/symbols';
import { DebugAdapter, StopKind } from './dap';
import { AudioOut } from './audio';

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
const audio = new AudioOut();

// ---------------------------------------------------------------- setup

function showError(msg: string | null): void {
  const el = $('error');
  el.hidden = !msg;
  el.textContent = msg ?? '';
}

/** The ROM images the machine was built from, to tell a real change from a rewrite. */
let romFiles = new Map<string, Uint8Array>();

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
    romFiles = files;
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
    m.onSerialByte = b => dap.serial(b);
    m.onBankChange = () => { renderRomBanks(); loadRomSymbols(); }; // the "basic" command, and back
    machine = m;
    config = cfg;
    configPath = path;
    showError(null);
    ($('config-text') as HTMLTextAreaElement).value = text;
    $('config-path').textContent = path;
    $('machine-name').textContent = cfg.name;
    $('volume-group').hidden = !m.sound;
    setupScreen();
    renderMap();
    renderBreakpoints();
    renderRomBanks();
    renderSd();
    loadRomSymbols();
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
  if (!$('tab-sdfiles').hidden) renderSdFiles();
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

// ---------------------------------------------------------------- SD card files

/** The folder shown in the SD card tab: root first, then each folder opened. */
let sdfPath: { cluster: number; name: string }[] = [];
let sdfImage: Uint8Array | null = null;

const esc = (s: string) => s.replace(/[&<>"]/g, c => `&#${c.charCodeAt(0)};`);
const sizeText = (n: number) => (n < 10240 ? `${n} B` : n < 10485760 ? `${(n / 1024).toFixed(0)} KB` : `${(n / 1048576).toFixed(1)} MB`);

/** The card's file system, or a reason there is none. */
function sdFs(): Fat | string {
  const img = machine?.sd?.image;
  if (!machine?.sd) return 'This machine has no SD card socket.';
  if (!img) return 'No card in the socket. Use Insert… in the toolbar.';
  if (img !== sdfImage) { sdfImage = img; sdfPath = []; $('sdf-note').textContent = ''; } // another card: start at its root
  try { return new Fat(img); } catch (e) { return (e as Error).message; }
}

function renderSdFiles(): void {
  const fs = sdFs();
  const table = $('sdf-table');
  const ok = typeof fs !== 'string';
  for (const id of ['sdf-add', 'sdf-mkdir', 'sdf-refresh']) ($(id) as HTMLButtonElement).disabled = !ok;
  if (!ok) { $('sdf-info').textContent = fs; $('sdf-path').textContent = ''; table.replaceChildren(); return; }
  if (!sdfPath.length) sdfPath = [{ cluster: fs.rootCluster, name: '' }];
  const name = sdImagePath?.split('/').pop() ?? '';
  $('sdf-info').textContent = `${name}: FAT${fs.type}${fs.label && fs.label !== 'NO NAME' ? ` "${fs.label}"` : ''}, ${sizeText(fs.freeBytes())} free`;

  // Path: / > GAMES > ... (each part goes back to that folder)
  const path = $('sdf-path');
  path.replaceChildren();
  sdfPath.forEach((p, i) => {
    const a = document.createElement('a');
    a.textContent = i === 0 ? '/' : `${p.name}/`;
    a.onclick = () => { sdfPath = sdfPath.slice(0, i + 1); renderSdFiles(); };
    path.append(a);
  });

  const dir = sdfPath[sdfPath.length - 1].cluster;
  let entries: FatEntry[];
  try { entries = fs.list(dir); } catch (e) { $('sdf-info').textContent = (e as Error).message; table.replaceChildren(); return; }
  const rows: string[] = ['<tr><th>Name</th><th class="num">Size</th><th>Modified</th><th></th></tr>'];
  if (sdfPath.length > 1) rows.push('<tr class="dir" data-up="1"><td class="name">..</td><td></td><td></td><td></td></tr>');
  entries.forEach((e, i) => {
    const p2 = (n: number) => String(n).padStart(2, '0');
    const m = e.modified; // FAT keeps local time
    const when = m ? `${m.getFullYear()}-${p2(m.getMonth() + 1)}-${p2(m.getDate())} ${p2(m.getHours())}:${p2(m.getMinutes())}` : '';
    const title = e.name !== e.shortName ? ` title="8.3 name: ${esc(e.shortName)}"` : '';
    rows.push(`<tr class="${e.isDir ? 'dir' : ''}" data-i="${i}"><td class="name"${title}>${esc(e.name)}${e.isDir ? '/' : ''}</td>` +
      `<td class="num">${e.isDir ? '' : sizeText(e.size)}</td><td>${when}</td><td class="act">` +
      `${e.isDir ? '' : '<button data-act="save">Save…</button>'}<button data-act="del">Delete</button></td></tr>`);
  });
  if (!entries.length) rows.push('<tr><td colspan="4" class="hint">Empty. Add files, or drop them here.</td></tr>');
  table.innerHTML = rows.join('');

  table.querySelectorAll<HTMLTableRowElement>('tr').forEach(tr => {
    if (tr.dataset.up) { tr.onclick = () => { sdfPath.pop(); renderSdFiles(); }; return; }
    if (tr.dataset.i === undefined) return;
    const e = entries[Number(tr.dataset.i)];
    if (e.isDir) tr.querySelector<HTMLElement>('td.name')!.onclick = () => { sdfPath.push({ cluster: e.firstCluster, name: e.name }); renderSdFiles(); };
    tr.querySelectorAll<HTMLButtonElement>('button').forEach(b => {
      b.onclick = async ev => {
        ev.stopPropagation();
        if (b.dataset.act === 'save') await window.host.saveFileAs(`Save ${e.name} from the SD card`, e.name, fs.readFile(e), 'sd-save');
        else if (confirm(`Delete ${e.name}${e.isDir ? ' and everything in it' : ''} from the SD card?`)) sdfChange(f => f.remove(e));
      };
    });
  });
}

/** Run a change on the card's file system and save the changed blocks to the image file. */
function sdfChange(change: (fs: Fat, dir: number) => void): void {
  const fs = sdFs();
  if (typeof fs === 'string') return;
  try {
    change(fs, sdfPath[sdfPath.length - 1].cluster);
  } catch (e) {
    showError(`SD card: ${(e as Error).message}`);
  }
  for (const [off, data] of fs.takeDirty()) saveSdBlock(off, data);
  renderSdFiles();
}

function addSdFiles(files: { name: string; data: Uint8Array }[]): void {
  if (!files.length) return;
  const renamed: string[] = [];
  sdfChange((fs, dir) => {
    for (const f of files) {
      const stored = fs.writeFile(dir, f.name, f.data);
      if (stored.toUpperCase() !== f.name.toUpperCase()) renamed.push(`${f.name} → ${stored}`);
    }
  });
  $('sdf-note').textContent = renamed.length ? `Stored with 8.3 names: ${renamed.join(', ')}` : '';
}

$('sdf-add').onclick = async () => {
  const files = await window.host.chooseFiles('Add files to the SD card', 'sd-add');
  addSdFiles(files.map(f => ({ name: f.path.split('/').pop()!, data: f.data })));
};
$('sdf-refresh').onclick = () => renderSdFiles();
$('sdf-mkdir').onclick = async () => {
  const dlg = $<HTMLDialogElement>('name-dialog');
  const input = $<HTMLInputElement>('name-input');
  input.value = '';
  dlg.returnValue = '';
  dlg.showModal();
  await new Promise(r => dlg.addEventListener('close', r, { once: true }));
  const name = input.value.trim();
  if (dlg.returnValue === 'ok' && name) sdfChange((fs, dir) => { fs.mkdir(dir, name); });
};

// Drop files from the desktop onto the list. A drop anywhere else does nothing
// (Electron would otherwise open the file in the window).
for (const ev of ['dragover', 'drop']) window.addEventListener(ev, e => e.preventDefault());
const drop = $('sdf-drop');
drop.addEventListener('dragover', e => { e.preventDefault(); drop.classList.add('drop'); });
drop.addEventListener('dragleave', () => drop.classList.remove('drop'));
drop.addEventListener('drop', async e => {
  e.preventDefault();
  drop.classList.remove('drop');
  const files = [...(e.dataTransfer?.files ?? [])];
  addSdFiles(await Promise.all(files.map(async f => ({ name: f.name, data: new Uint8Array(await f.arrayBuffer()) }))));
});

// ---------------------------------------------------------------- ROM bank switch

// Filled from the saved settings at start-up, so the switch survives restarts.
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
  window.host.setRomBank(region, bank);
  // Like flipping SW2 and pressing reset on the board.
  pressReset();
  renderRomBanks();
  loadRomSymbols();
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
let serialMouseDown = false;
serialEl.addEventListener('mousedown', () => { serialMouseDown = true; });
window.addEventListener('mouseup', () => { serialMouseDown = false; });

/** The selected text when the selection is inside the serial panel, else ''. */
function serialSelection(): string {
  const sel = window.getSelection();
  if (!sel || sel.isCollapsed || !sel.anchorNode || !serialEl.contains(sel.anchorNode)) return '';
  return sel.toString();
}

function drawSerial(): void {
  const t: Terminal | undefined = machine?.serialTerm;
  if (!t || !t.dirty) return;
  // Redrawing replaces the text and would drop a selection: wait until it is copied or cleared.
  if (serialMouseDown || serialSelection()) return;
  t.dirty = false;
  // Follow new output only when already at the bottom, so scrolling back to read stays put.
  const atBottom = serialEl.scrollHeight - serialEl.scrollTop - serialEl.clientHeight < 4;
  serialEl.textContent = t.text() || ' ';
  if (atBottom) serialEl.scrollTop = serialEl.scrollHeight;
}

async function copySerial(): Promise<void> {
  const text = serialSelection() || machine?.serialTerm.text() || '';
  if (!text) return;
  await navigator.clipboard.writeText(text);
  window.getSelection()?.removeAllRanges(); // lets paused output show again
  const b = $('btn-serial-copy');
  b.textContent = 'Copied';
  setTimeout(() => { b.textContent = 'Copy'; }, 1000);
}
$('btn-serial-copy').onclick = () => { copySerial(); serialEl.focus(); };
serialEl.addEventListener('keydown', e => {
  // Ctrl+Shift+C copies, as in terminal programs (Ctrl+C goes to the 6502 as $03).
  if (e.ctrlKey && e.shiftKey && e.key.toLowerCase() === 'c') { copySerial(); e.preventDefault(); return; }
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

/** Run the machine for the time since the last tick (and stop it at breakpoints and steps). */
function tick(now: number): void {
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
    audio.pump(m.sound, speed);
    if (reason === 'breakpoint') { pause(`Breakpoint at $${hex4(m.cpu.pc)}`, 'breakpoint'); }
    else if (reason === 'stepover' || reason === 'step') { pause(`Paused at $${hex4(m.cpu.pc)}`, 'step'); }
    else if (reason === 'stopped') { pause('CPU executed STP', 'exception'); }
  }
  lastFrame = now;
  if (now - secondStart >= 500) {
    const mhz = (cyclesThisSecond / ((now - secondStart) / 1000)) / 1e6;
    $('speed-readout').textContent = running ? `${mhz.toFixed(2)} MHz` : '';
    cyclesThisSecond = 0;
    secondStart = now;
  }
}

/** Each screen frame: run the machine, then draw. */
function frame(now: number): void {
  tick(now);
  drawScreen();
  drawSerial();
  if (!$('tab-debug').hidden && (!running || now - lastDebugDraw > 200)) drawDebug(now);
  requestAnimationFrame(frame);
}

// Chromium gives no frames to a hidden or covered window (VS Code in front while
// debugging): then this timer runs the machine instead. The screen catches up
// when the window shows again.
setInterval(() => {
  const now = performance.now();
  if (now - lastFrame > 50) tick(now);
}, 16);

function updateRunState(): void {
  $('btn-run').textContent = running ? 'Pause' : 'Run';
  const pill = $('run-state');
  const stopped = machine?.cpu.stopped;
  pill.className = 'pill ' + (stopped ? 'stopped' : running ? 'running' : 'paused');
  pill.textContent = stopped ? 'Stopped (STP)' : running ? 'Running' : (lastStop || 'Paused');
}
function pause(reason = '', kind: StopKind = 'pause'): void {
  if (machine) { machine.stepOverTo = null; machine.stopWhen = null; }
  const was = running;
  running = false; lastStop = reason; updateRunState(); debugDirty = true;
  if (reason && !dap.isConnected) $<HTMLButtonElement>('btn-run').focus();
  showTab('debug');
  if (was || kind !== 'pause') dap.stopped(kind, reason);
}
function resume(): void {
  if (!machine) return;
  machine.resumeFromBreak();
  const was = running;
  running = true; lastStop = ''; lastFrame = performance.now(); updateRunState();
  if (!was) dap.continued();
}

$('btn-run').onclick = () => (running ? pause() : resume());
/**
 * Step over: a JSR runs the whole subroutine and stops at the next instruction
 * (or at a breakpoint inside it); anything else is a plain step.
 */
function stepOver(): void {
  if (!machine) return;
  if (running) pause();
  const c = machine.cpu;
  if (machine.peek(c.pc) !== 0x20) { machine.step(); lastStop = ''; updateRunState(); debugDirty = true; dap.stopped('step', ''); return; }
  const sp = c.sp;
  const next = (c.pc + 3) & 0xffff;
  machine.step();                       // the JSR itself
  machine.stepOverTo = { addr: next, sp };
  running = true; lastStop = ''; lastFrame = performance.now(); updateRunState();
}
$('btn-stepover').onclick = stepOver;
$('btn-step').onclick = () => {
  if (!machine) return;
  if (running) pause();
  machine.step();
  lastStop = ''; updateRunState();
  debugDirty = true;
  dap.stopped('step', '');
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
const volumeEl = $<HTMLInputElement>('volume');
volumeEl.oninput = () => { audio.volume = Number(volumeEl.value) / 100; };
volumeEl.onchange = () => { window.host.setUiSetting('volume', Number(volumeEl.value)); canvas.focus(); };
window.host.uiSettings().then(u => {
  if (typeof u.volume === 'number') { volumeEl.value = String(u.volume); audio.volume = u.volume / 100; }
});
window.addEventListener('keydown', e => {
  if (document.activeElement === canvas || document.activeElement === serialEl) return;
  // F5 (or F9) run/pause, F10 step, F11 step over.
  if (e.key === 'F5' || e.key === 'F9') { e.preventDefault(); running ? pause() : resume(); }
  if (e.key === 'F10') { e.preventDefault(); $('btn-step').click(); }
  if (e.key === 'F11') { e.preventDefault(); stepOver(); }
});

// ---------------------------------------------------------------- side panel width

/** Drag the bar between the screen and the side panel; the width is kept between runs. */
const SIDE_DEFAULT = 520, SIDE_MIN = 360, SCREEN_MIN = 320;
function setSideWidth(w: number, save = true): void {
  const max = Math.max(SIDE_MIN, window.innerWidth - SCREEN_MIN);
  const px = Math.round(Math.min(Math.max(w, SIDE_MIN), max));
  $('side').style.width = `${px}px`;
  if (save) window.host.setUiSetting('sideWidth', px);
}
{
  window.host.uiSettings().then(u => { if (typeof u.sideWidth === 'number') setSideWidth(u.sideWidth, false); });
  const bar = $('splitter');
  bar.addEventListener('pointerdown', e => {
    e.preventDefault();
    bar.classList.add('dragging');
    document.body.classList.add('resizing');
    const move = (ev: PointerEvent) => setSideWidth(window.innerWidth - ev.clientX);
    const up = (ev: PointerEvent) => {
      setSideWidth(window.innerWidth - ev.clientX);
      window.removeEventListener('pointermove', move);
      window.removeEventListener('pointerup', up);
      bar.classList.remove('dragging');
      document.body.classList.remove('resizing');
    };
    window.addEventListener('pointermove', move);
    window.addEventListener('pointerup', up);
  });
  bar.addEventListener('dblclick', () => setSideWidth(SIDE_DEFAULT));
  // A smaller window still leaves the screen some room.
  window.addEventListener('resize', () => setSideWidth($('side').getBoundingClientRect().width, false));
}

// ---------------------------------------------------------------- debugger

/**
 * Collapsible Debugger sections: each heading and what follows it, up to the
 * next heading, become one section. Click the heading to fold it; the folded
 * ones are kept between runs.
 */
{
  const folded = new Set<string>();
  const applyAll: (() => void)[] = [];
  const tab = $('tab-debug');
  for (const h of [...tab.querySelectorAll(':scope > h3')] as HTMLElement[]) {
    const name = h.textContent ?? '';
    const sec = document.createElement('section');
    sec.className = 'fold';
    sec.dataset.name = name;
    const body = document.createElement('div');
    body.className = 'fold-body';
    while (h.nextElementSibling && h.nextElementSibling.tagName !== 'H3') body.append(h.nextElementSibling);
    // Sections with a listing (disassembly, memory, devices) take the spare height.
    if (body.querySelector('pre')) sec.classList.add('grow');
    h.replaceWith(sec);
    sec.append(h, body);
    h.tabIndex = 0;
    h.title = 'Click to fold or unfold';
    const apply = () => {
      sec.classList.toggle('folded', folded.has(name));
      h.setAttribute('aria-expanded', String(!folded.has(name)));
      // The first folded one (in page order) takes the space above, so the folded ones sit at the bottom.
      const secs = [...tab.querySelectorAll(':scope > .fold')];
      for (const s of secs) s.classList.remove('first-folded');
      secs.find(s => s.classList.contains('folded'))?.classList.add('first-folded');
      debugDirty = true;
    };
    const toggle = () => {
      if (folded.has(name)) folded.delete(name); else folded.add(name);
      window.host.setUiSetting('debugFolded', [...folded]);
      apply();
    };
    h.addEventListener('click', toggle);
    h.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); toggle(); } });
    applyAll.push(apply);
  }
  window.host.uiSettings().then(u => {
    if (Array.isArray(u.debugFolded)) for (const n of u.debugFolded) if (typeof n === 'string') folded.add(n);
    for (const a of applyAll) a();
  });
}

let lastDebugDraw = 0;
let debugDirty = true;
let memBase = 0;

/** How many text lines fit in a listing that grows with its section (at least 4; `fallback` while it's hidden). */
function rowsThatFit(el: HTMLElement, fallback: number): number {
  if (!el.clientHeight) return fallback;
  const cs = getComputedStyle(el);
  const line = parseFloat(cs.lineHeight) || 17;
  const inner = el.clientHeight - parseFloat(cs.paddingTop) - parseFloat(cs.paddingBottom);
  return Math.max(4, Math.floor(inner / line));
}
// Redraw the listings when their size changes (dragging the panel, folding, resizing the window).
{
  const ro = new ResizeObserver(() => { debugDirty = true; });
  for (const id of ['disasm', 'hexdump']) ro.observe($(id));
}

function flag(name: string, on: number): string { return `<span class="${on ? 'on' : ''}">${name}</span>`; }

function drawDebug(now: number): void {
  const m = machine;
  if (!m) return;
  if (!running && !debugDirty) return;
  lastDebugDraw = now;
  debugDirty = false;
  const c = m.cpu;
  const byte = (v: number) => `<span class="byte">$${hex2(v)} <span class="chr">${escapeHtml(asciiName(v))}</span></span>`;
  $('regs').innerHTML =
    `<span class="k">PC</span><span>$${hex4(c.pc)}</span><span class="k">SP</span><span>$01${hex2(c.sp)}</span>` +
    `<span class="k">A</span>${byte(c.a)}<span class="k">X</span>${byte(c.x)}` +
    `<span class="k">Y</span>${byte(c.y)}<span class="k">P</span><span class="flags">` +
    flag('N', c.n) + flag('V', c.v) + '<span>-</span><span>-</span>' + flag('D', c.d) + flag('I', c.i) + flag('Z', c.z) + flag('C', c.c) +
    `</span><span class="k">Cycles</span><span>${c.cycles.toLocaleString()}</span>` +
    `<span class="k">IRQ</span><span>${c.irqLine ? 'asserted' : '—'}${c.waiting ? ' (WAI)' : ''}</span>`;

  // Where PC is: the nearest label and the source line, from the loaded .dbg files.
  const pcLine = symbols.lineAt(c.pc);
  const pcName = symbols.describe(c.pc);
  $('where').innerHTML = pcName || pcLine
    ? `${pcName ? `<b>${escapeHtml(pcName)}</b>` : ''}${pcName && pcLine ? '  ·  ' : ''}${pcLine ? escapeHtml(`${baseName(pcLine.file)}:${pcLine.line}`) : ''}`
    : '';

  // Disassembly from PC (walking back from PC isn't reliable), with a "name:" line at each label.
  const lines: string[] = [];
  let a = c.pc;
  const disasmRows = rowsThatFit($('disasm'), 18);
  while (lines.length < disasmRows) {
    const label = symbols.nameAt(a);
    if (label) lines.push(`<span class="lbl">${escapeHtml(label)}:</span>`);
    // Operands: a name, or a label plus an offset (io_block_id+1, io_buffer+22): within 512 bytes, the size of a block.
    const d = disassemble(x => m.peek(x), a, x => symbols.describe(x, 512));
    const bytes = d.bytes.map(hex2).join(' ').padEnd(9);
    const src = symbols.lineAt(a);
    const where = src ? `${baseName(src.file)}:${src.line}` : m.regionAt(a)?.name ?? '?';
    const bp = m.breakpoints.has(a) ? '●' : ' ';
    const text = `${bp} ${hex4(a)}  ${bytes} ${d.text.padEnd(30)} `;
    const line = escapeHtml(text) + `<span class="src">${escapeHtml(where)}</span>`;
    lines.push(a === c.pc ? `<span class="pc">${line}</span>` : m.breakpoints.has(a) ? `<span class="bp">${line}</span>` : line);
    a = (a + d.length) & 0xffff;
  }
  $('disasm').innerHTML = lines.slice(0, disasmRows).join('\n');

  const rows: string[] = [];
  const memRows = rowsThatFit($('hexdump'), 16);
  for (let r = 0; r < memRows; r++) {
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
  if (m.sound) {
    const s = m.sound, r = s.regs, off = (bit: number) => (r[7] >> bit) & 1;
    const lines = ['A', 'B', 'C'].map((name, ch) => {
      const src = [off(ch) ? '' : `tone ${s.toneHz(ch).toFixed(1)} Hz`, off(ch + 3) ? '' : 'noise'].filter(Boolean).join(' + ') || 'no tone or noise';
      return `  ${name}  volume ${r[8 + ch] & 0x10 ? `envelope (${s.envelopeLevel()})` : r[8 + ch]}, ${src}`;
    });
    dev.push(`AY-3-8910  ${s.mode}, register ${s.address < 0 ? 'none (bits 4-7 were set)' : s.address}\n` +
      `  R0-7   ${[...r.slice(0, 8)].map(hex2).join(' ')}\n  R8-15  ${[...r.slice(8)].map(hex2).join(' ')}\n${lines.join('\n')}` +
      (s.longWrites ? `\n  ! ${s.longWrites} write pulses longer than the chip's 10 µs limit` : '') +
      (s.conflicts ? `\n  ! ${s.conflicts} reads while the VIA's data pins were outputs` : ''));
  }
  $('devices').textContent = dev.join('\n\n');
}

function escapeHtml(s: string): string { return s.replace(/&/g, '&amp;').replace(/</g, '&lt;'); }

function parseAddr(s: string): number | null {
  try { const v = num(s.trim().replace(/^(?![$%]|0x)/i, '$')); return v >= 0 && v <= 0xffff ? v : null; } catch { return null; }
}

const baseName = (p: string) => p.split('/').pop() ?? p;

/** An address typed by the user: $C000, 0xC000, %..., a symbol name, or plain hex (C000). */
function resolveAddr(s: string): number | null {
  const t = s.trim();
  if (!t) return null;
  if (/^([$%]|0x)/i.test(t)) return parseAddr(t);
  return symbols.lookup(t) ?? parseAddr(t);
}

function setMem(addr: number): void {
  memBase = addr & 0xfff0;
  ($('mem-addr') as HTMLInputElement).value = '$' + hex4(memBase);
  debugDirty = true;
}
$('mem-addr').addEventListener('change', e => {
  const input = e.target as HTMLInputElement;
  const v = resolveAddr(input.value);
  if (v !== null) setMem(v); else { showError(`Not an address or a known name: ${input.value}`); input.value = '$' + hex4(memBase); }
});
$('mem-prev').onclick = () => setMem((memBase - 0x100) & 0xffff);
$('mem-next').onclick = () => setMem((memBase + 0x100) & 0xffff);
$('mem-pc').onclick = () => machine && setMem(machine.cpu.pc);
$('mem-sp').onclick = () => machine && setMem(0x100 | machine.cpu.sp);

function renderBreakpoints(): void {
  const ul = $('bp-list');
  ul.innerHTML = '';
  for (const b of [...(machine?.breakpoints ?? [])].sort((x, y) => x - y)) {
    const li = document.createElement('li');
    const name = symbols.describe(b);
    li.textContent = '$' + hex4(b) + (name ? `  ${name}` : '');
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
  const v = resolveAddr(input.value);
  if (v === null) { if (input.value.trim()) showError(`Not an address or a known name: ${input.value.trim()}`); return; }
  if (!machine) return;
  showError(null);
  machine.breakpoints.add(v);
  input.value = '';
  renderBreakpoints();
  debugDirty = true;
}
$('bp-add').onclick = addBreakpoint;
$('bp-input').addEventListener('keydown', e => { if (e.key === 'Enter') addBreakpoint(); });

// ---------------------------------------------------------------- symbols

/** Symbols for the debugger: the ROM's (from the config, by bank), the last loaded program's, and any loaded by hand. */
let romSyms: SymbolFile[] = [];
let progSyms: SymbolFile | null = null;
let extraSyms: SymbolFile[] = [];
const symbols = new SymbolTable();

function rebuildSymbols(): void {
  symbols.set([...romSyms, ...extraSyms, ...(progSyms ? [progSyms] : [])]);
  const names = [...romSyms.map(f => `${baseName(f.path)} (ROM)`), ...extraSyms.map(f => baseName(f.path)), ...(progSyms ? [baseName(progSyms.path)] : [])];
  $('sym-info').textContent = names.length
    ? `${names.join(' · ')}: ${symbols.count} names`
    : 'None. Load binary… also loads the .dbg file next to it; or use Load .dbg…';
  renderBreakpoints();
  debugDirty = true;
  dap.symbolsChanged();
}

/** Read a .dbg file; null when it doesn't exist or can't be read. */
async function readSymbols(path: string): Promise<SymbolFile | null> {
  const data = await window.host.readFileOptional(path).catch(() => null);
  if (!data) return null;
  try { return new SymbolFile(path, new TextDecoder().decode(data)); }
  catch (e) { showError(`Symbols: ${(e as Error).message}`); return null; }
}

/** The symbols the config gives for the selected ROM banks. */
async function loadRomSymbols(): Promise<void> {
  const files: SymbolFile[] = [];
  for (const r of config?.regions ?? []) {
    if (r.type !== 'rom' || !r.symbols) continue;
    const bank = machine?.romBanks().find(b => b.region === r.name)?.bank;
    const path = typeof r.symbols === 'string' ? r.symbols : bank !== undefined ? r.symbols[bank] : undefined;
    const f = path ? await readSymbols(path) : null;
    if (f) files.push(f);
  }
  romSyms = files;
  rebuildSymbols();
}

$('sym-load').onclick = async () => {
  const f = await window.host.chooseFile('Load symbols (ld65 debug file)', ['dbg'], 'symbols');
  if (!f) return;
  try { extraSyms = [...extraSyms.filter(s => s.path !== f.path), new SymbolFile(f.path, new TextDecoder().decode(f.data))]; }
  catch (e) { showError(`Symbols: ${(e as Error).message}`); return; }
  rebuildSymbols();
};
$('sym-clear').onclick = () => { progSyms = null; extraSyms = []; rebuildSymbols(); };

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
    hw.push(k.mode === 'ps2' ? `PS/2 keyboard → ${k.via}: clock ${k.interrupt}, data port ${k.dataPort} pin ${Math.log2(num(k.dataPin, 1))}`
      : `${k.mode === 'ascii' ? 'PS/2 keyboard via ATmega ASCII adapter' : 'PS/2 keyboard (raw scancodes)'} → ${k.via} port ${k.dataPort}, strobe ${k.interrupt}` +
      (k.enablePort ? `, enabled by port ${k.enablePort} mask $${hex2(num(k.enableMask))} (${k.enableActiveHigh === false ? 'active low' : 'active high'})` : '') +
      (k.extendedPrefix ? ', sends E0 for extended keys' : ''));
  }
  if (cfg.sound) {
    const s = cfg.sound, pin = (v: string | number) => `P${s.controlPort}${Math.log2(num(v))}`;
    hw.push(`AY-3-8910 → ${s.via}: data port ${s.dataPort}, BDIR ${pin(s.bdir)}, BC1 ${pin(s.bc1)}, clock ${(cfg.clockHz / 1e6).toFixed(4)} MHz`);
  }
  if (cfg.serial) hw.push(`Serial console ↔ ${cfg.serial.acia}`);
  $('map-hw').textContent = hw.join('\n');
}

// ---------------------------------------------------------------- tabs, config, files

function showTab(name: string): void {
  document.querySelectorAll<HTMLButtonElement>('.tabs button').forEach(b => b.classList.toggle('active', b.dataset.tab === name));
  document.querySelectorAll<HTMLElement>('.tab').forEach(t => { t.hidden = t.id !== `tab-${name}`; });
  debugDirty = true;
  if (name === 'sdfiles') renderSdFiles();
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

window.host.onFileChanged(async path => {
  if (!($('auto-reload') as HTMLInputElement).checked || !config) return;
  // A build may write the same bytes again: then keep the machine (and the program in RAM).
  const old = romFiles.get(path);
  if (old) {
    try {
      const now = await window.host.readFile(path);
      if (now.length === old.length && now.every((b, i) => b === old[i])) return;
    } catch { /* unreadable now: reload, and let loadMachine report it */ }
  }
  await loadMachine(($('config-text') as HTMLTextAreaElement).value, configPath);
  canvas.focus();
});

/** The last binary loaded, for Reload. */
let lastBinary: { path: string; addr: number; setPc: boolean } | null = null;

async function loadBinary(): Promise<void> {
  if (!machine) return;
  const f = await window.host.chooseFile('Load binary into memory', ['bin', 'prg', 'o65', 'rom'], 'binary');
  if (!f) return;
  const dlg = $<HTMLDialogElement>('load-dialog');
  $('load-title').textContent = `Load ${baseName(f.path)} (${f.data.length} bytes)`;
  dlg.returnValue = '';
  dlg.showModal();
  ($('load-addr') as HTMLInputElement).select();
  await new Promise(r => dlg.addEventListener('close', r, { once: true }));
  if (dlg.returnValue !== 'ok') return;
  const answer = ($('load-addr') as HTMLInputElement).value;
  const addr = parseAddr(answer);
  if (addr === null) { showError(`Not an address: ${answer}`); return; }
  await putBinary(f.path, f.data, addr, ($('load-run') as HTMLInputElement).checked);
}

/**
 * Reset the machine, then load the last binary again from disk: same address,
 * same "Set PC" choice, fresh symbols. With "Set PC" the program starts once
 * the ROM has set up the hardware and reached the monitor's prompt, as if
 * "addr R" had been typed there.
 */
async function reloadBinary(): Promise<void> {
  if (!machine || !lastBinary) return;
  let data: Uint8Array;
  try { data = await window.host.readFile(lastBinary.path); }
  catch (e) { showError(`Reload: ${(e as Error).message}`); return; }
  const { path, addr, setPc } = lastBinary;
  pressReset();
  if (setPc) runToMonitor();
  await putBinary(path, data, addr, false);
  rememberBinary(path, addr, setPc);    // putBinary saved it without "Set PC"
  if (setPc) {
    startProgram(addr);
    if (!running) { lastStop = `Paused at $${hex4(addr)}`; updateRunState(); }
  } else updateRunState();
}

/** Keep the binary for Reload, and say on the button what Reload will do. */
function rememberBinary(path: string, addr: number, setPc: boolean): void {
  lastBinary = { path, addr, setPc };
  const reload = $<HTMLButtonElement>('btn-reload-bin');
  reload.disabled = false;
  reload.title = `Reset, then load ${baseName(path)} again at $${hex4(addr)}${setPc ? ' and run it' : ''}`;
}

/** Run the ROM's reset code until it reaches the shell's prompt (in an older ROM, the monitor's: GETLINE). */
function runToMonitor(): void {
  const m = machine;
  const prompt = symbols.lookup('shell_next_command') ?? symbols.lookup('GETLINE');
  if (!m || prompt === undefined) return;
  for (let cycles = 0; cycles < 20_000_000 && m.cpu.pc !== prompt; ) cycles += m.step();
}

async function putBinary(path: string, data: Uint8Array, addr: number, setPc: boolean): Promise<void> {
  if (!machine) return;
  for (let i = 0; i < data.length; i++) machine.poke(addr + i, data[i]);
  showError(null);
  // Its symbols: the .dbg file of the same name next to it (as the programs Makefile writes).
  progSyms = await readSymbols(path.replace(/\.[^./]*$/, '') + '.dbg');
  rebuildSymbols();
  rememberBinary(path, addr, setPc);
  // Set PC; a paused machine stays paused there (to step from the first instruction).
  if (setPc) {
    machine.cpu.pc = addr;
    if (running) resume(); else { lastStop = `Paused at $${hex4(addr)}`; updateRunState(); }
  }
  debugDirty = true;
  canvas.focus();
}
async function typeFile(): Promise<void> {
  const f = await window.host.chooseFile('Type text file on the PS/2 keyboard', ['bas', 'txt']);
  if (f) { machine?.keyboard?.type(new TextDecoder().decode(f.data)); canvas.focus(); }
}
async function serialFile(): Promise<void> {
  const f = await window.host.chooseFile('Send text file to the ACIA', ['woz', 'txt', 'bas', 'hex'], 'serial');
  if (f && machine?.acia) { machine.acia.receive(textToSerial(new TextDecoder().decode(f.data))); showTab('serial'); }
}
$('btn-load-bin').onclick = loadBinary;
$('btn-reload-bin').onclick = reloadBinary;
$('btn-type-file').onclick = typeFile;
$('btn-serial-file').onclick = serialFile;

window.host.onMenu(action => {
  if (action === 'open-config') openConfig();
  else if (action === 'reload') reloadFromDisk();
  else if (action === 'load-binary') loadBinary();
  else if (action === 'reload-binary') reloadBinary();
  else if (action === 'type-file') typeFile();
  else if (action === 'serial-file') serialFile();
});

// ---------------------------------------------------------------- VS Code debugging

/**
 * Get a loaded program going: its RTS returns to the shell (in an older ROM,
 * to the monitor's command line, GETLINE), on a fresh stack.
 */
function startProgram(addr: number): void {
  const m = machine;
  if (!m) return;
  const c = m.cpu;
  c.waiting = false; c.interruptDepth = 0; c.d = 0;
  const back = symbols.lookup('shell_return') ?? symbols.lookup('GETLINE');
  if (back !== undefined) {
    c.sp = 0xff;
    const r = (back - 1) & 0xffff;
    m.poke(0x1ff, r >> 8); m.poke(0x1fe, r & 0xff);
    c.sp = 0xfd;
  }
  c.pc = addr;
  debugDirty = true;
}

const dap: DebugAdapter = new DebugAdapter({
  machine: () => machine,
  symbols,
  isRunning: () => running,
  pause: (text, kind) => pause(text, kind),
  halt: () => { if (machine) { machine.stopWhen = null; machine.stepOverTo = null; } running = false; updateRunState(); debugDirty = true; },
  resume: () => resume(),
  refresh: text => { lastStop = text; updateRunState(); renderBreakpoints(); debugDirty = true; },
  load: async (path, addr) => {
    const data = await window.host.readFile(path);
    await putBinary(path, data, addr, false);
  },
  start: addr => { startProgram(addr); lastStop = `Paused at $${hex4(addr)}`; updateRunState(); showTab('debug'); },
  send: json => window.host.dapSend(json),
});
window.host.onDapMessage(json => dap.receive(json));
window.host.onDapClosed(() => dap.closed());

// ---------------------------------------------------------------- start

// Hook for automation (see --auto-type in main.ts) and for poking around in DevTools.
(window as unknown as { __emu: unknown }).__emu = {
  get machine() { return machine; },
  type: (text: string) => machine?.keyboard?.type(text),
};

window.host.romBanks()
  .then(saved => { for (const [region, bank] of Object.entries(saved)) bankChoice.set(region, bank); })
  .catch(() => { /* start with the config's banks */ })
  .then(reloadFromDisk).then(() => {
  updateRunState();
  canvas.focus();
  requestAnimationFrame(t => { lastFrame = t; frame(t); });
});
