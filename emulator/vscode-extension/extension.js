// VS Code side of the emulator's debugger. The debug adapter itself runs inside
// the emulator (emulator/src/renderer/dap.ts) and listens on a TCP port; this
// extension only tells VS Code where to find it, and starts the emulator first
// when the launch configuration says how.
'use strict';
const vscode = require('vscode');
const net = require('node:net');
const path = require('node:path');
const { spawn } = require('node:child_process');
const { MemoryView } = require('./memory');

const TYPE = '6502emu';
const fs = require('node:fs');

/** Source files a program is built from: sd_test.s -> sd_test.bin. */
const SOURCE = /\.(s|asm|a65)$/i;
/** The program source edited last (the Output panel, a terminal or launch.json may have the focus at F5). */
let lastSource;
function noteEditor(ed) {
  const u = ed?.document?.uri;
  if (u && u.scheme === 'file' && SOURCE.test(u.fsPath)) lastSource = u.fsPath;
}
/** ${command:6502emu.program}: the .bin built from the source file edited last. */
function programForLastSource() {
  if (!lastSource) for (const ed of vscode.window.visibleTextEditors) noteEditor(ed);
  if (!lastSource) throw new Error('Open the program\'s .s file first: the debugger runs the .bin built from it.');
  return lastSource.replace(SOURCE, '.bin');
}

/** True when something accepts connections on host:port. */
function listening(host, port) {
  return new Promise(resolve => {
    const s = net.connect({ host, port });
    s.once('connect', () => { s.destroy(); resolve(true); });
    s.once('error', () => resolve(false));
    s.setTimeout(1000, () => { s.destroy(); resolve(false); });
  });
}

const output = () => (output.ch ??= vscode.window.createOutputChannel('6502 Emulator'));

async function startEmulator(command, cwd, host, port) {
  output().appendLine(`Starting the emulator: ${command}`);
  // VS Code runs extensions with ELECTRON_RUN_AS_NODE=1; passed on, it would make
  // the emulator's Electron start as plain Node (no window, no ipcMain).
  const env = { ...process.env };
  delete env.ELECTRON_RUN_AS_NODE;
  const child = spawn(command, { cwd, env, shell: true, detached: true, stdio: ['ignore', 'pipe', 'pipe'] });
  child.stdout.on('data', d => output().append(d.toString()));
  child.stderr.on('data', d => output().append(d.toString()));
  child.unref();
  // The first start may build it (npm install, esbuild): wait up to a minute.
  for (let i = 0; i < 120; i++) {
    if (await listening(host, port)) return;
    if (child.exitCode !== null) break;
    await new Promise(r => setTimeout(r, 500));
  }
  output().show(true);
  throw new Error(`The emulator didn't open its debug port ${port}. See the "6502 Emulator" output.`);
}

class Factory {
  async createDebugAdapterDescriptor(session) {
    const c = session.configuration;
    const host = c.host || '127.0.0.1';
    const port = c.port || 6502;
    // Checked here, after the preLaunchTask has built it.
    if (c.request === 'launch' && c.program && !fs.existsSync(c.program)) {
      throw new Error(`${path.basename(c.program)} not found (${c.program}): build it first.`);
    }
    if (!(await listening(host, port))) {
      if (!c.emulator) {
        throw new Error(`The emulator isn't running (nothing on port ${port}). Start it, or give "emulator" in launch.json to start it from here.`);
      }
      const cwd = session.workspaceFolder?.uri.fsPath ?? (c.program ? path.dirname(c.program) : undefined);
      await startEmulator(c.emulator, cwd, host, port);
    }
    return new vscode.DebugAdapterServer(port, host);
  }
}

class Configs {
  /** F5 with no launch.json: debug the program built from the source file edited last. */
  resolveDebugConfiguration(folder, config) {
    if (!config.type && !config.request && !config.name) {
      return { type: TYPE, request: 'launch', name: 'Debug in the emulator', program: '${command:6502emu.program}' };
    }
    return config;
  }
  /** After VS Code has filled in ${workspaceFolder} and the like: a relative program is in the workspace folder. */
  resolveDebugConfigurationWithSubstitutedVariables(folder, config) {
    if (config.request === 'launch' && config.program && !path.isAbsolute(config.program) && folder) {
      config.program = path.join(folder.uri.fsPath, config.program);
    }
    return config;
  }
}

function activate(context) {
  noteEditor(vscode.window.activeTextEditor);
  context.subscriptions.push(
    vscode.window.onDidChangeActiveTextEditor(noteEditor),
    vscode.commands.registerCommand('6502emu.program', programForLastSource),
    vscode.debug.registerDebugAdapterDescriptorFactory(TYPE, new Factory()),
    vscode.debug.registerDebugConfigurationProvider(TYPE, new Configs()),
    ...new MemoryView(context, TYPE).register(),
  );
}

module.exports = { activate, deactivate() {} };
