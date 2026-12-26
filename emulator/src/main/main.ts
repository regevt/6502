// Electron main process: window, menu, and file access for the renderer.
import { app, BrowserWindow, dialog, ipcMain, Menu } from 'electron';
import { readFileSync, writeFileSync, watch, FSWatcher, existsSync, mkdirSync, openSync, writeSync, closeSync } from 'node:fs';
import { dirname, isAbsolute, resolve, join } from 'node:path';
import { createServer, Socket } from 'node:net';

function argValue(flag: string): string | undefined {
  const i = process.argv.indexOf(flag);
  return i >= 0 ? process.argv[i + 1] : undefined;
}

// Which machine.json to use, in order: --config <file> or a .json argument,
// the config opened last time, then (when running from source) emulator/machine.json.
// settings.json in the app's user-data folder holds what the app remembers
// between runs: the last config, ROM bank switches and last-used folders.
const settingsFile = () => join(app.getPath('userData'), 'settings.json');
function readSettings(): Record<string, unknown> {
  try {
    const s = JSON.parse(readFileSync(settingsFile(), 'utf8'));
    return s && typeof s === 'object' ? s : {};
  } catch { return {}; }
}
function writeSetting(key: string, value: unknown): void {
  try {
    const s = readSettings();
    s[key] = value;
    mkdirSync(dirname(settingsFile()), { recursive: true });
    writeFileSync(settingsFile(), JSON.stringify(s, null, 2));
  } catch { /* not fatal */ }
}
function lastConfig(): string | undefined {
  const p = readSettings().lastConfig;
  return typeof p === 'string' ? p : undefined;
}
const rememberConfig = (p: string) => writeSetting('lastConfig', p);
/** Last folder a file was chosen from, per kind of file ("binary", "serial"). */
function lastFolder(kind: string): string | undefined {
  const f = readSettings().folders as Record<string, unknown> | undefined;
  const p = f?.[kind];
  return typeof p === 'string' && existsSync(p) ? p : undefined;
}
function rememberFolder(kind: string, folder: string): void {
  const f = readSettings().folders;
  writeSetting('folders', { ...(f && typeof f === 'object' ? f : {}), [kind]: folder });
}
function initialConfig(): string {
  const arg = argValue('--config') ?? process.argv.slice(1).find(a => a.endsWith('.json') && existsSync(a));
  if (arg) return resolve(arg);
  const last = lastConfig();
  if (last && existsSync(last)) return last;
  return app.isPackaged ? '' : join(app.getAppPath(), 'machine.json');
}

let configPath = '';
let win: BrowserWindow | null = null;
let watchers: FSWatcher[] = [];

const resolvePath = (p: string) => (isAbsolute(p) ? p : resolve(dirname(configPath), p));

function createWindow(): void {
  win = new BrowserWindow({
    width: 1500,
    height: 920,
    backgroundColor: '#15171c',
    title: '6502 Emulator',
    icon: join(__dirname, 'icon.png'),
    webPreferences: {
      preload: join(__dirname, 'preload.js'),
      contextIsolation: true,
      sandbox: true,
      nodeIntegration: false,
      // Keep full speed behind other windows: VS Code steps and runs the machine
      // while this window is covered.
      backgroundThrottling: false,
    },
  });
  win.loadFile(join(__dirname, 'index.html'));

  // Automation for checking the UI without a person:
  //   --auto-type "text"      types text on the emulated PS/2 keyboard after boot
  //   --tab debug           switches the side panel (serial, debug, map, config)
  //   --screenshot out.png  saves the window to a PNG, then quits
  const typeText = argValue('--auto-type');
  const shot = argValue('--screenshot');
  const tab = argValue('--tab');
  if (typeText || shot) {
    win.webContents.once('did-finish-load', async () => {
      const wait = (ms: number) => new Promise(r => setTimeout(r, ms));
      await wait(1500);
      if (typeText) {
        const text = typeText.replace(/\\n/g, '\n');
        await win!.webContents.executeJavaScript(`window.__emu.type(${JSON.stringify(text)})`);
        await wait(1000 + text.length * 40);
      }
      if (tab) {
        await win!.webContents.executeJavaScript(`document.querySelector('[data-tab=${JSON.stringify(tab)}]')?.click()`);
        await wait(500);
      }
      if (shot) {
        const img = await win!.webContents.capturePage();
        writeFileSync(resolve(shot), img.toPNG());
        app.quit();
      }
    });
  }
}

function send(channel: string, ...args: unknown[]): void { win?.webContents.send(channel, ...args); }

function buildMenu(): void {
  // No Ctrl+R / F5 reload accelerators: those keys belong to the emulated keyboard.
  Menu.setApplicationMenu(Menu.buildFromTemplate([
    {
      label: 'File',
      submenu: [
        { label: 'Open Machine Config…', click: () => send('menu', 'open-config') },
        { label: 'Reload Machine', click: () => send('menu', 'reload') },
        { type: 'separator' },
        { label: 'Load Binary into Memory…', click: () => send('menu', 'load-binary') },
        { label: 'Reload Binary', click: () => send('menu', 'reload-binary') },
        { label: 'Type Text File on Keyboard…', click: () => send('menu', 'type-file') },
        { label: 'Send Text File to Serial…', click: () => send('menu', 'serial-file') },
        { type: 'separator' },
        { role: 'quit' },
      ],
    },
    {
      label: 'View',
      submenu: [
        { label: 'Toggle Developer Tools', accelerator: 'CmdOrCtrl+Shift+I', click: () => win?.webContents.toggleDevTools() },
        { type: 'separator' },
        { role: 'resetZoom' }, { role: 'zoomIn' }, { role: 'zoomOut' },
        { type: 'separator' },
        // Shift+F11: plain F11 is the debugger's step over.
        { role: 'togglefullscreen', accelerator: 'Shift+F11' },
      ],
    },
  ]));
}

ipcMain.handle('config:load', () => {
  if (!configPath || !existsSync(configPath)) return null;
  rememberConfig(configPath);
  return { path: configPath, text: readFileSync(configPath, 'utf8') };
});
ipcMain.handle('config:save', (_e, text: string) => { writeFileSync(configPath, text); return configPath; });
ipcMain.handle('config:choose', async () => {
  const r = await dialog.showOpenDialog(win!, {
    title: 'Open machine config', defaultPath: configPath ? dirname(configPath) : app.getPath('home'),
    filters: [{ name: 'Machine config', extensions: ['json'] }],
  });
  if (r.canceled || !r.filePaths[0]) return null;
  configPath = r.filePaths[0];
  rememberConfig(configPath);
  return { path: configPath, text: readFileSync(configPath, 'utf8') };
});
ipcMain.handle('settings:romBanks', () => {
  const b = readSettings().romBanks;
  return b && typeof b === 'object' ? b : {};
});
// Layout choices of the window (side panel width, folded Debugger sections).
ipcMain.handle('settings:ui', () => {
  const u = readSettings().ui;
  return u && typeof u === 'object' ? u : {};
});
ipcMain.handle('settings:setUi', (_e, key: string, value: unknown) => {
  const u = readSettings().ui;
  writeSetting('ui', { ...(u && typeof u === 'object' ? u : {}), [key]: value });
});
ipcMain.handle('settings:setRomBank', (_e, region: string, bank: string) => {
  const b = readSettings().romBanks;
  writeSetting('romBanks', { ...(b && typeof b === 'object' ? b : {}), [region]: bank });
});
ipcMain.handle('file:read', (_e, p: string) => {
  const full = resolvePath(p);
  if (!existsSync(full)) throw new Error(`File not found: ${full}`);
  return new Uint8Array(readFileSync(full));
});
ipcMain.handle('file:readOptional', (_e, p: string) => {
  const full = resolvePath(p);
  return existsSync(full) ? new Uint8Array(readFileSync(full)) : null;
});
ipcMain.handle('file:writeAt', (_e, p: string, offset: number, data: Uint8Array) => {
  const fd = openSync(resolvePath(p), 'r+');
  try { writeSync(fd, data, 0, data.length, offset); } finally { closeSync(fd); }
});
ipcMain.handle('file:choose', async (_e, title: string, extensions: string[], folderKind?: string) => {
  const remembered = folderKind ? lastFolder(folderKind) : undefined;
  const r = await dialog.showOpenDialog(win!, {
    title, defaultPath: remembered ?? (configPath ? resolve(dirname(configPath), '..') : app.getPath('home')),
    filters: [{ name: 'Files', extensions }, { name: 'All files', extensions: ['*'] }],
  });
  if (r.canceled || !r.filePaths[0]) return null;
  const path = r.filePaths[0];
  if (folderKind) rememberFolder(folderKind, dirname(path));
  return { path, data: new Uint8Array(readFileSync(path)) };
});
ipcMain.handle('file:chooseMany', async (_e, title: string, folderKind: string) => {
  const r = await dialog.showOpenDialog(win!, {
    title, defaultPath: lastFolder(folderKind) ?? app.getPath('home'), properties: ['openFile', 'multiSelections'],
  });
  if (r.canceled || !r.filePaths.length) return [];
  rememberFolder(folderKind, dirname(r.filePaths[0]));
  return r.filePaths.map(p => ({ path: p, data: new Uint8Array(readFileSync(p)) }));
});
ipcMain.handle('file:saveAs', async (_e, title: string, name: string, data: Uint8Array, folderKind: string) => {
  const r = await dialog.showSaveDialog(win!, { title, defaultPath: join(lastFolder(folderKind) ?? app.getPath('home'), name) });
  if (r.canceled || !r.filePath) return null;
  writeFileSync(r.filePath, data);
  rememberFolder(folderKind, dirname(r.filePath));
  return r.filePath;
});
ipcMain.handle('file:watch', (_e, paths: string[]) => {
  for (const w of watchers) w.close();
  watchers = [];
  let timer: NodeJS.Timeout | undefined;
  for (const p of paths) {
    const full = resolvePath(p);
    if (!existsSync(full)) continue;
    // Watch the directory: `make` replaces the file, which ends a file watch.
    const dir = dirname(full), base = full.slice(dir.length + 1);
    watchers.push(watch(dir, (_ev, name) => {
      if (name !== base) return;
      clearTimeout(timer);
      timer = setTimeout(() => { if (existsSync(full)) send('file:changed', p); }, 400);
    }));
  }
});

// ---------------------------------------------------------------- VS Code debugging
// A TCP port (6502, or --dap-port N; 0 turns it off) where VS Code's debugger
// connects. Messages are Debug Adapter Protocol: a "Content-Length: n" header,
// a blank line, then n bytes of JSON. The adapter itself runs in the renderer
// (src/renderer/dap.ts), next to the machine; this only moves the JSON.
let dapClient: Socket | null = null;
function startDapServer(): void {
  const port = Number(argValue('--dap-port') ?? 6502);
  if (!port) return;
  const server = createServer(sock => {
    // One debugger at a time, the newest: an old connection (a port check that
    // hasn't closed yet, a debugger that died) is dropped. The adapter hears that
    // it is gone before any message of the new one; the old socket's late close
    // event then finds it is no longer the client and does nothing.
    if (dapClient) {
      const old = dapClient;
      dapClient = null;
      send('dap:closed');
      old.destroy();
    }
    dapClient = sock;
    let buf = Buffer.alloc(0);
    sock.on('data', (d: Buffer) => {
      buf = Buffer.concat([buf, d]);
      for (;;) {
        const end = buf.indexOf('\r\n\r\n');
        if (end < 0) break;
        const len = Number(/Content-Length:\s*(\d+)/i.exec(buf.subarray(0, end).toString('ascii'))?.[1]);
        if (!Number.isFinite(len)) { buf = buf.subarray(end + 4); continue; }
        if (buf.length < end + 4 + len) break;
        send('dap:message', buf.subarray(end + 4, end + 4 + len).toString('utf8'));
        buf = buf.subarray(end + 4 + len);
      }
    });
    const gone = () => { if (dapClient === sock) { dapClient = null; send('dap:closed'); } };
    sock.on('close', gone);
    sock.on('error', gone);
  });
  server.on('error', e => console.error(`VS Code debugging: port ${port} not available (${e.message})`));
  server.listen(port, '127.0.0.1');
}
ipcMain.on('dap:send', (_e, json: string) => {
  if (!dapClient) return;
  const body = Buffer.from(json, 'utf8');
  dapClient.write(`Content-Length: ${body.length}\r\n\r\n`);
  dapClient.write(body);
});

app.whenReady().then(() => {
  configPath = initialConfig();
  buildMenu();
  createWindow();
  startDapServer();
});
app.on('window-all-closed', () => app.quit());
