// The Memory panel in the Run and Debug side bar: a hex dump that follows a name,
// an address or a register, marks the bytes that changed since the last stop, and
// lets you edit them. The page in it (memory.html) says what it wants to see; this
// side reads the memory over the debug connection.
'use strict';
const vscode = require('vscode');
const fs = require('node:fs');
const path = require('node:path');
const crypto = require('node:crypto');

const LIVE_MS = 500;       // how often the panel is read again while the program runs
const hex4 = v => v.toString(16).toUpperCase().padStart(4, '0');

class MemoryView {
  constructor(context, type) {
    this.context = context;
    this.type = type;
    this.view = undefined;
    this.session = undefined;
    this.running = true;
    this.before = null;    // all of memory at the stop before this one...
    this.now = null;       // ...and at the last stop, to see what changed
    this.want = { expr: context.workspaceState.get('memory.expr', '$0000'), offset: 0, count: 128 };
    this.reading = false;
    this.again = false;
  }

  register() {
    const timer = setInterval(() => { if (this.running && this.session && this.view?.visible) this.refresh(); }, LIVE_MS);
    return [
      vscode.window.registerWebviewViewProvider('6502emu.memory', this),
      vscode.debug.registerDebugAdapterTrackerFactory(this.type, {
        createDebugAdapterTracker: session => ({ onDidSendMessage: m => this.onMessage(session, m) }),
      }),
      vscode.debug.onDidTerminateDebugSession(s => {
        if (s !== this.session) return;
        this.session = undefined;
        this.refresh();
      }),
      { dispose: () => clearInterval(timer) },
    ];
  }

  // ------------------------------------------------------------ the debugger's side

  onMessage(session, m) {
    if (session !== this.session) {
      this.session = session;
      this.running = true;
      this.before = this.now = null;
    }
    if (m.type === 'event' && m.event === 'stopped') { this.running = false; this.stopped(session); }
    else if (m.type === 'event' && m.event === 'continued') { this.running = true; this.refresh(); }
    else if (m.type === 'response' && m.command === 'continue') this.running = true;
    else if (m.type === 'event' && m.event === 'memory') this.refresh();
    else if (m.type === 'response' && m.command === 'setVariable') this.refresh();
  }

  /** Keep a copy of all memory at every stop. */
  async stopped(session) {
    try {
      const all = await this.read(session, 0, 0x10000);
      if (session !== this.session) return;
      this.before = this.now;
      this.now = all;
    } catch { /* the session is ending */ }
    this.refresh();
  }

  async read(session, address, count) {
    const r = await session.customRequest('readMemory', { memoryReference: '0x' + hex4(address), offset: 0, count });
    return Buffer.from(r.data ?? '', 'base64');
  }

  /** The address of what was typed: a name, a number, name+3, or a register (sp, pc). */
  async address(session, expr) {
    const r = await session.customRequest('evaluate', { expression: expr, context: 'watch' });
    if (r.memoryReference !== undefined) return parseInt(r.memoryReference, 16);
    const m = /^\$([0-9A-F]+)/i.exec(r.result);
    if (!m) throw new Error(`Not an address: ${expr}`);
    return parseInt(m[1], 16);
  }

  // ------------------------------------------------------------ the page's side

  resolveWebviewView(view) {
    this.view = view;
    view.webview.options = { enableScripts: true };
    const nonce = crypto.randomBytes(16).toString('hex');
    view.webview.html = fs.readFileSync(path.join(__dirname, 'memory.html'), 'utf8').replaceAll('NONCE', nonce);
    view.webview.onDidReceiveMessage(m => this.onPage(m));
    view.onDidChangeVisibility(() => this.refresh());
    view.onDidDispose(() => { this.view = undefined; });
  }

  async onPage(m) {
    if (m.type === 'ready') { this.view?.webview.postMessage({ type: 'start', expr: this.want.expr }); return; }
    if (m.type === 'want') {
      this.want = { expr: m.expr, offset: m.offset, count: m.count };
      this.context.workspaceState.update('memory.expr', m.expr);
      this.refresh();
    } else if (m.type === 'write' && this.session) {
      try {
        await this.session.customRequest('writeMemory', {
          memoryReference: '0x' + hex4(m.address), offset: 0, data: Buffer.from([m.value]).toString('base64'),
        });
      } catch (e) { vscode.window.showErrorMessage(`Memory: ${e.message}`); }
      this.refresh();
    }
  }

  /** Read what the page wants and send it; one read at a time. */
  async refresh() {
    if (!this.view?.visible) return;
    if (this.reading) { this.again = true; return; }
    this.reading = true;
    try {
      do {
        this.again = false;
        this.view?.webview.postMessage(await this.dump());
      } while (this.again);
    } finally { this.reading = false; }
  }

  async dump() {
    const { expr, offset, count } = this.want, session = this.session;
    if (!session) return { type: 'none' };
    try {
      const at = await this.address(session, expr);
      const base = Math.max(0, Math.min(at + offset, 0x10000 - count));
      const bytes = await this.read(session, base, count);
      // Stopped: changed since the stop before. Running: changed since the last stop.
      const old = this.running ? this.now : this.before;
      const changed = [];
      if (old) for (let i = 0; i < bytes.length; i++) if (bytes[i] !== old[base + i]) changed.push(i);
      return { type: 'dump', expr, at, base, bytes: [...bytes], changed };
    } catch (e) {
      return { type: 'error', expr, text: e.message };
    }
  }
}

module.exports = { MemoryView };
