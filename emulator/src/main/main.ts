// Electron main process: window, menu, and file access for the renderer.
import { app, BrowserWindow, dialog, ipcMain, Menu } from 'electron';
import { readFileSync, writeFileSync, watch, FSWatcher, existsSync, mkdirSync, openSync, writeSync, closeSync } from 'node:fs';
import { dirname, isAbsolute, resolve, join } from 'node:path';

function argValue(flag: string): string | undefined {
  const i = process.argv.indexOf(flag);
  return i >= 0 ? process.argv[i + 1] : undefined;
}

// Which machine.json to use, in order: --config <file> or a .json argument,
// the config opened last time, then (when running from source) emulator/machine.json.
const settingsFile = () => join(app.getPath('userData'), 'settings.json');
function lastConfig(): string | undefined {
  try { return JSON.parse(readFileSync(settingsFile(), 'utf8')).lastConfig; } catch { return undefined; }
}
function rememberConfig(p: string): void {
  try {
    mkdirSync(dirname(settingsFile()), { recursive: true });
    writeFileSync(settingsFile(), JSON.stringify({ lastConfig: p }, null, 2));
  } catch { /* not fatal */ }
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
        { role: 'togglefullscreen' },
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
ipcMain.handle('file:choose', async (_e, title: string, extensions: string[]) => {
  const r = await dialog.showOpenDialog(win!, {
    title, defaultPath: configPath ? resolve(dirname(configPath), '..') : app.getPath('home'),
    filters: [{ name: 'Files', extensions }, { name: 'All files', extensions: ['*'] }],
  });
  if (r.canceled || !r.filePaths[0]) return null;
  const path = r.filePaths[0];
  return { path, data: new Uint8Array(readFileSync(path)) };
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

app.whenReady().then(() => {
  configPath = initialConfig();
  buildMenu();
  createWindow();
});
app.on('window-all-closed', () => app.quit());
