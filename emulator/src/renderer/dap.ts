// VS Code debugging: the Debug Adapter Protocol (DAP), spoken over a TCP port
// the main process opens (6502 by default). VS Code connects through the small
// extension in emulator/vscode-extension and drives the machine from the editor:
// breakpoints in .s files, stepping by source line, registers, watch
// expressions, memory and disassembly. The emulator's own controls keep working,
// and VS Code is told when they stop or run the machine.
//
// Protocol: https://microsoft.github.io/debug-adapter-protocol/specification

import { asciiName, hex2, hex4 } from '../emu/config';
import { disassemble } from '../emu/disasm';
import type { Machine } from '../emu/machine';
import type { SymbolTable, SourceLine } from '../emu/symbols';

/** A, X or Y: $41 (65) 'A' */
const byteText = (v: number) => `$${hex2(v)} (${v}) ${asciiName(v)}`.trimEnd();

/** What the adapter needs from the emulator window. */
export interface DapHost {
  machine(): Machine | null;
  readonly symbols: SymbolTable;
  isRunning(): boolean;
  /** Stop the machine; the emulator then calls stopped(). */
  pause(text: string, reason: StopKind): void;
  /** Stop the machine without telling VS Code (while launching). */
  halt(): void;
  /** Run the machine; the emulator then calls continued(). */
  resume(): void;
  /** After a single instruction run here: redraw the emulator's debugger. */
  refresh(text: string): void;
  /** Load a binary and the .dbg file next to it. */
  load(path: string, addr: number): Promise<void>;
  /** Set the CPU up as the monitor's "addr R" would, ready to run the program. */
  start(addr: number): void;
  send(json: string): void;
}

export type StopKind = 'breakpoint' | 'step' | 'pause' | 'entry' | 'exception' | 'instruction breakpoint' | 'function breakpoint';

interface Request { seq: number; type: 'request'; command: string; arguments?: any }

const THREAD = 1;
const REGISTERS = 1;     // variablesReference of the Registers scope

export class DebugAdapter {
  private seq = 1;
  private connected = false;
  private configured = false;
  private stopOnEntry = false;
  private startAfterConfig = false;
  // Breakpoints as VS Code asked for them, resolved to addresses whenever the symbols change.
  private sourceBps = new Map<string, { id: number; line: number }[]>();
  private functionBps: { id: number; name: string }[] = [];
  private instructionBps: { id: number; addr: number }[] = [];
  private nextBpId = 1;
  /** Addresses this adapter put in machine.breakpoints (the ones the user set in the emulator stay). */
  private owned = new Set<number>();
  private serialOut = '';
  private serialTimer: ReturnType<typeof setTimeout> | null = null;

  constructor(private readonly host: DapHost) {}

  // ------------------------------------------------------------ transport

  /** A message from VS Code (the JSON body). */
  receive(json: string): void {
    let msg: Request;
    try { msg = JSON.parse(json); } catch { return; }
    if (msg.type !== 'request') return;
    this.connected = true;
    Promise.resolve()
      .then(() => this.handle(msg))
      .then(body => this.respond(msg, true, body))
      .catch((e: Error) => this.respond(msg, false, undefined, e.message));
  }

  /** VS Code went away: forget its breakpoints and steps, and leave the machine running. */
  closed(): void {
    if (!this.connected) return;
    this.connected = false;
    this.configured = false;
    this.sourceBps.clear(); this.functionBps = []; this.instructionBps = [];
    this.applyBreakpoints();
    const m = this.host.machine();
    if (m) m.stopWhen = null;
    if (!this.host.isRunning()) this.host.resume();
  }

  get isConnected(): boolean { return this.connected; }

  private respond(req: Request, success: boolean, body?: unknown, message?: string): void {
    this.post({ type: 'response', request_seq: req.seq, command: req.command, success, ...(message ? { message } : {}), ...(body ? { body } : {}) });
  }
  private event(event: string, body?: unknown): void {
    if (this.connected) this.post({ type: 'event', event, ...(body ? { body } : {}) });
  }
  private post(m: Record<string, unknown>): void { this.host.send(JSON.stringify({ seq: this.seq++, ...m })); }

  // ------------------------------------------------------------ the emulator tells us

  /** The machine stopped (breakpoint, step, pause, STP). */
  stopped(kind: StopKind, text: string): void {
    if (!this.configured) return;
    this.event('stopped', { reason: kind, description: text || undefined, threadId: THREAD, allThreadsStopped: true });
  }
  /** The machine runs again. */
  continued(): void {
    if (this.configured) this.event('continued', { threadId: THREAD, allThreadsContinued: true });
  }
  /** A byte the ACIA sent: shown in VS Code's Debug Console. */
  serial(b: number): void {
    if (!this.configured) return;
    if (b === 0x0d) return;
    this.serialOut += b === 0x0a || (b >= 0x20 && b < 0x7f) ? String.fromCharCode(b) : '';
    if (!this.serialTimer) this.serialTimer = setTimeout(() => {
      this.serialTimer = null;
      if (this.serialOut) this.event('output', { category: 'stdout', output: this.serialOut });
      this.serialOut = '';
    }, 40);
  }
  /** New symbols (a program loaded or reloaded): put the breakpoints where their lines now are. */
  symbolsChanged(): void {
    if (!this.connected) return;
    for (const [path, list] of this.sourceBps) for (const b of list) {
      this.event('breakpoint', { reason: 'changed', breakpoint: this.resolveSource(path, b) });
    }
    this.applyBreakpoints();
  }

  // ------------------------------------------------------------ requests

  private async handle(req: Request): Promise<unknown> {
    const a = req.arguments ?? {};
    const m = this.host.machine();
    switch (req.command) {
      case 'initialize':
        return {
          supportsConfigurationDoneRequest: true,
          supportsFunctionBreakpoints: true,
          supportsInstructionBreakpoints: true,
          supportsSteppingGranularity: true,
          supportsReadMemoryRequest: true,
          supportsWriteMemoryRequest: true,
          supportsDisassembleRequest: true,
          supportsEvaluateForHovers: true,
          supportsSetVariable: true,
        };

      case 'launch': {
        // Load a program and get it ready to run, as Load binary + "400R" would.
        this.stopOnEntry = !!a.stopOnEntry;
        this.startAfterConfig = true;
        this.host.halt();
        if (a.program) {
          const addr = parseNumber(String(a.address ?? '$0400'));
          if (addr === undefined) throw new Error(`Not an address: ${a.address}`);
          await this.host.load(String(a.program), addr);
          if (a.start !== false) this.host.start(addr);
          else this.stopOnEntry = false;     // loaded only: run on, type "400R" in the emulator
        }
        this.event('initialized');
        return undefined;
      }
      case 'attach':
        // Debug whatever the machine is doing now.
        this.stopOnEntry = false;
        this.startAfterConfig = false;
        this.event('initialized');
        return undefined;

      case 'configurationDone':
        this.configured = true;
        if (this.stopOnEntry) {
          this.host.halt();
          this.stopped('entry', 'Paused at the program start');
        } else if (this.startAfterConfig || this.host.isRunning()) {
          this.host.resume();
        } else {
          this.stopped('pause', 'Paused');
        }
        return undefined;

      case 'disconnect':
        this.closed();
        return undefined;

      case 'threads':
        return { threads: [{ id: THREAD, name: '6502' }] };

      case 'setBreakpoints': {
        const path: string = a.source?.path ?? '';
        const lines: number[] = (a.breakpoints ?? []).map((b: { line: number }) => b.line);
        const old = this.sourceBps.get(path) ?? [];
        const list = lines.map(line => ({ id: old.find(o => o.line === line)?.id ?? this.nextBpId++, line }));
        if (list.length) this.sourceBps.set(path, list); else this.sourceBps.delete(path);
        this.applyBreakpoints();
        return { breakpoints: list.map(b => this.resolveSource(path, b)) };
      }
      case 'setFunctionBreakpoints': {
        this.functionBps = (a.breakpoints ?? []).map((b: { name: string }) => ({ id: this.nextBpId++, name: b.name }));
        this.applyBreakpoints();
        return {
          breakpoints: this.functionBps.map(b => {
            const addr = this.lookupName(b.name);
            return addr === undefined
              ? { id: b.id, verified: false, message: `No symbol named ${b.name}` }
              : { id: b.id, verified: true, instructionReference: ref(addr), ...this.sourceOf(addr) };
          }),
        };
      }
      case 'setInstructionBreakpoints': {
        this.instructionBps = (a.breakpoints ?? []).map((b: { instructionReference: string; offset?: number }) =>
          ({ id: this.nextBpId++, addr: ((parseNumber(b.instructionReference) ?? 0) + (b.offset ?? 0)) & 0xffff }));
        this.applyBreakpoints();
        return { breakpoints: this.instructionBps.map(b => ({ id: b.id, verified: true, instructionReference: ref(b.addr) })) };
      }

      case 'continue':
        if (m) m.stopWhen = null;
        this.host.resume();
        return { allThreadsContinued: true };
      case 'pause':
        this.host.pause('Paused', 'pause');
        return undefined;
      case 'next':
        this.step('over', a.granularity);
        return undefined;
      case 'stepIn':
        this.step('in', a.granularity);
        return undefined;
      case 'stepOut':
        this.step('out', a.granularity);
        return undefined;

      case 'stackTrace': {
        const frames = this.frames();
        const start = a.startFrame ?? 0;
        const count = a.levels ? Math.min(a.levels, frames.length - start) : frames.length - start;
        return { stackFrames: frames.slice(start, start + count), totalFrames: frames.length };
      }
      case 'scopes':
        return { scopes: [{ name: 'Registers', presentationHint: 'registers', variablesReference: REGISTERS, expensive: false }] };
      case 'variables':
        return { variables: a.variablesReference === REGISTERS && m ? this.registers(m) : [] };
      case 'setVariable': {
        if (!m || a.variablesReference !== REGISTERS) throw new Error('Only registers can be set');
        const v = this.evalNumber(String(a.value));
        if (v === undefined) throw new Error(`Not a number: ${a.value}`);
        const c = m.cpu;
        switch (String(a.name).toUpperCase()) {
          case 'A': c.a = v & 0xff; break;
          case 'X': c.x = v & 0xff; break;
          case 'Y': c.y = v & 0xff; break;
          case 'SP': c.sp = v & 0xff; break;
          case 'PC': c.pc = v & 0xffff; break;
          case 'P': c.setP(v & 0xff); break;
          default: throw new Error(`${a.name} can't be set`);
        }
        this.host.refresh('');
        return { value: this.registers(m).find(r => r.name === String(a.name).toUpperCase())?.value ?? '' };
      }
      case 'evaluate':
        return this.evaluate(String(a.expression ?? ''), a.context);

      case 'readMemory': {
        if (!m) throw new Error('No machine');
        const base = ((parseNumber(a.memoryReference) ?? 0) + (a.offset ?? 0)) & 0xffff;
        const count = Math.max(0, Math.min(a.count ?? 0, 0x10000 - base));
        const bytes = new Uint8Array(count);
        for (let i = 0; i < count; i++) bytes[i] = m.peek(base + i);
        return { address: ref(base), data: toBase64(bytes), unreadableBytes: (a.count ?? 0) - count };
      }
      case 'writeMemory': {
        if (!m) throw new Error('No machine');
        const base = ((parseNumber(a.memoryReference) ?? 0) + (a.offset ?? 0)) & 0xffff;
        const data = fromBase64(String(a.data ?? ''));
        for (let i = 0; i < data.length && base + i <= 0xffff; i++) m.poke(base + i, data[i]);
        this.host.refresh('');
        this.event('memory', { memoryReference: ref(base), offset: 0, count: data.length });
        return { bytesWritten: data.length };
      }
      case 'disassemble':
        return { instructions: this.disassemble(a) };

      default:
        throw new Error(`${req.command} is not supported`);
    }
  }

  /** The source line of an address, when VS Code can open its file (a full path). */
  private line(addr: number): SourceLine | undefined {
    const l = this.host.symbols.lineAt(addr);
    return l && /^(\/|[a-z]:[\\/])/i.test(l.file) ? l : undefined;
  }

  // ------------------------------------------------------------ breakpoints

  private resolveSource(path: string, b: { id: number; line: number }): Record<string, unknown> {
    const hit = this.host.symbols.addressesForLine(path, b.line);
    if (!hit) return { id: b.id, verified: false, line: b.line, message: 'No code for this line in the loaded symbols (load the program, or rebuild it)' };
    return { id: b.id, verified: true, line: hit.line, instructionReference: ref(hit.addrs[0]) };
  }

  /** Put exactly the wanted addresses in machine.breakpoints, leaving the user's own alone. */
  private applyBreakpoints(): void {
    const m = this.host.machine();
    const want = new Set<number>();
    for (const [path, list] of this.sourceBps) for (const b of list) {
      for (const a of this.host.symbols.addressesForLine(path, b.line)?.addrs ?? []) want.add(a);
    }
    for (const b of this.functionBps) { const a = this.lookupName(b.name); if (a !== undefined) want.add(a); }
    for (const b of this.instructionBps) want.add(b.addr);
    if (!m) { this.owned.clear(); return; }
    for (const a of this.owned) if (!want.has(a)) { m.breakpoints.delete(a); this.owned.delete(a); }
    for (const a of want) if (!m.breakpoints.has(a)) { m.breakpoints.add(a); this.owned.add(a); }
    this.host.refresh('');
  }

  // ------------------------------------------------------------ stepping

  /**
   * Step by source line (the default) or by instruction. "over" runs calls
   * (JSR ... RTS) to the end; "in" stops at the first line of a call; "out"
   * runs to the return. Interrupt handlers are run through, never stopped in.
   */
  private step(kind: 'in' | 'over' | 'out', granularity?: string): void {
    const m = this.host.machine();
    if (!m) return;
    const cpu = m.cpu, sym = this.host.symbols;
    const line0 = this.line(cpu.pc);
    const byInstruction = granularity === 'instruction' || !line0;

    if (byInstruction && kind === 'in') {
      m.step();
      this.host.refresh('');
      this.stopped('step', '');
      return;
    }
    if (byInstruction && kind === 'over' && m.peek(cpu.pc) !== 0x20) {
      m.step();
      this.host.refresh('');
      this.stopped('step', '');
      return;
    }

    const pc0 = cpu.pc, int0 = cpu.interruptDepth;
    const same = (l: SourceLine) => !!line0 && l.file === line0.file && l.line === line0.line;
    let depth = 0;                 // calls entered (JSR) minus returned (RTS) since the step began
    let prevOp = -1, prevPc = pc0, prevInt = int0, first = true;

    m.stopWhen = () => {
      const pc = cpu.pc, int = cpu.interruptDepth;
      if (first) { first = false; prevOp = m.peek(pc); prevPc = pc; prevInt = int; return false; }
      // What the last instruction did (only counted when no interrupt came in between).
      const fellThrough = pc === ((prevPc + disassemble(a => m.peek(a), prevPc).length) & 0xffff);
      if (int === prevInt) { if (prevOp === 0x20) depth++; else if (prevOp === 0x60) depth--; }
      const jumped = int === prevInt && !fellThrough && prevOp !== 0x20 && prevOp !== 0x60;
      prevOp = m.peek(pc); prevPc = pc; prevInt = int;
      if (int !== int0) return false;                       // in an interrupt handler
      if (byInstruction) return kind === 'out' ? depth < 0 : depth <= 0 && pc === ((pc0 + 3) & 0xffff);
      const l = this.line(pc);
      if (!l) return false;                                 // no source line here: go on
      if (kind === 'out') return depth < 0;
      if (depth < 0) return true;                           // returned from the function
      if (kind === 'over' && depth > 0) return false;       // inside a call
      if (!same(l)) return true;                            // a new line
      return jumped && sym.isLineStart(pc);                 // a loop back to this line's start
    };
    this.host.resume();
  }


  // ------------------------------------------------------------ call stack

  /**
   * The call stack, worked out from the 6502 stack: every pair of bytes that is
   * a return address just after a JSR is taken as a call. (The 6502 keeps no
   * frame pointers, so this is a good guess, not a certainty.)
   */
  private frames(): Record<string, unknown>[] {
    const m = this.host.machine();
    if (!m) return [];
    const frames: Record<string, unknown>[] = [this.frame(0, m.cpu.pc)];
    const shell = this.host.symbols.lookup('shell_return');
    const monitor = this.host.symbols.lookup('GETLINE');
    let i = (m.cpu.sp + 1) & 0xff;
    while (i > 0 && i < 0xff && frames.length < 32) {
      const ret = ((m.peek(0x100 + i) | (m.peek(0x100 + i + 1) << 8)) + 1) & 0xffff;
      const call = (ret - 3) & 0xffff;
      if (ret === shell || ret === monitor) {
        // Where a program returns: the shell (started from VS Code) or the monitor (started with "R").
        frames.push({ ...this.frame(frames.length, ret), name: ret === shell ? 'shell' : 'monitor' });
        break;
      }
      if (m.peek(call) === 0x20 && this.host.symbols.describe(call, 4096) !== undefined) {
        frames.push(this.frame(frames.length, call));
        i += 2;
      } else i += 1;
    }
    return frames;
  }

  private frame(index: number, addr: number): Record<string, unknown> {
    const sym = this.host.symbols;
    const line = this.line(addr);
    const name = (sym.describe(addr, 4096) ?? `$${hex4(addr)}`).replace(/\+\d+$/, '');
    return {
      id: index + 1,
      name,
      line: line?.line ?? 0,
      column: line ? 1 : 0,
      instructionPointerReference: ref(addr),
      ...(line ? { source: { name: line.file.split('/').pop(), path: line.file } } : { presentationHint: 'subtle' }),
    };
  }

  private sourceOf(addr: number): Record<string, unknown> {
    const l = this.line(addr);
    return l ? { source: { name: l.file.split('/').pop(), path: l.file }, line: l.line } : {};
  }

  // ------------------------------------------------------------ registers, expressions

  private registers(m: Machine): Record<string, unknown>[] {
    const c = m.cpu, sym = this.host.symbols;
    const flags = 'NV-BDIZC'.split('').map((f, i) => (c.getP(0) >> (7 - i)) & 1 ? f : f.toLowerCase()).join('');
    const where = sym.describe(c.pc);
    return [
      { name: 'PC', value: `$${hex4(c.pc)}${where ? `  ${where}` : ''}`, variablesReference: 0, memoryReference: ref(c.pc) },
      { name: 'A', value: byteText(c.a), variablesReference: 0 },
      { name: 'X', value: byteText(c.x), variablesReference: 0 },
      { name: 'Y', value: byteText(c.y), variablesReference: 0 },
      { name: 'SP', value: `$01${hex2(c.sp)}`, variablesReference: 0, memoryReference: ref(0x100 + ((c.sp + 1) & 0xff)) },
      { name: 'P', value: `$${hex2(c.getP(0))}  ${flags.replace('b', '-').replace('B', '-')}`, variablesReference: 0 },
      { name: 'Cycles', value: c.cycles.toLocaleString(), variablesReference: 0 },
    ];
  }

  /**
   * Watch, hover and Debug Console expressions:
   *   a x y sp pc p            registers
   *   io_block_id, $0400, 1024, name+22, @loop    an address: shows the byte there
   *   ...,w  ...,l  ...,s  ...,16    as a 16- or 32-bit value, a string, or 16 bytes
   */
  private evaluate(expr: string, context?: string): Record<string, unknown> {
    const m = this.host.machine();
    if (!m) throw new Error('No machine');
    const [body, fmtRaw] = expr.split(',').map(s => s.trim());
    const fmt = (fmtRaw ?? '').toLowerCase();
    const reg = this.register(m, body);
    if (reg !== undefined) {
      const result = /^[axy]$/i.test(body) ? byteText(reg) : `$${reg > 0xff ? hex4(reg) : hex2(reg)} (${reg})`;
      return { result, variablesReference: 0 };
    }
    const addr = this.evalNumber(body);
    if (addr === undefined) throw new Error(context === 'hover' ? '' : `Unknown name or address: ${body}`);
    const at = (i: number) => m.peek((addr + i) & 0xffff);
    let result: string;
    if (fmt === 'w') { const v = at(0) | (at(1) << 8); result = `$${hex4(v)} (${v})`; }
    else if (fmt === 'l') { const v = (at(0) | (at(1) << 8) | (at(2) << 16) | (at(3) << 24)) >>> 0; result = `$${v.toString(16).toUpperCase().padStart(8, '0')} (${v})`; }
    else if (fmt === 's') { let s = ''; for (let i = 0; i < 80 && at(i); i++) s += String.fromCharCode(at(i)); result = JSON.stringify(s); }
    else if (/^\d+$/.test(fmt)) { const n = Math.min(+fmt, 256); result = Array.from({ length: n }, (_, i) => hex2(at(i))).join(' '); }
    else result = `$${hex2(at(0))} (${at(0)})`;
    return { result: `${result}  @ $${hex4(addr & 0xffff)}`, variablesReference: 0, memoryReference: ref(addr & 0xffff) };
  }

  private register(m: Machine, name: string): number | undefined {
    const c = m.cpu;
    switch (name.toLowerCase()) {
      case 'a': return c.a; case 'x': return c.x; case 'y': return c.y;
      case 'sp': return 0x100 + c.sp; case 'pc': return c.pc; case 'p': return c.getP(0);
    }
    return undefined;
  }

  /** name, $hex, 0xhex, %bin, decimal, joined with + and -. */
  private evalNumber(s: string): number | undefined {
    const parts = s.replace(/\s+/g, '').split(/(?=[+-])/);
    let total = 0;
    for (const p of parts) {
      const sign = p.startsWith('-') ? -1 : 1;
      const t = p.replace(/^[+-]/, '');
      const v = parseNumber(t) ?? this.lookupName(t);
      if (v === undefined) return undefined;
      total += sign * v;
    }
    return parts.length ? total & 0xffff : undefined;
  }

  private lookupName(name: string): number | undefined {
    return this.host.symbols.lookup(name);
  }

  // ------------------------------------------------------------ disassembly

  private disassemble(a: { memoryReference: string; offset?: number; instructionOffset?: number; instructionCount: number }): Record<string, unknown>[] {
    const m = this.host.machine();
    if (!m) return [];
    const peek = (x: number) => m.peek(x & 0xffff);
    const sym = this.host.symbols;
    const at = ((parseNumber(a.memoryReference) ?? 0) + (a.offset ?? 0)) & 0xffff;
    const before = Math.max(0, -(a.instructionOffset ?? 0));
    const skip = Math.max(0, a.instructionOffset ?? 0);
    // Instructions before `at`: walk forward from a little earlier, from a start that lands exactly on `at`.
    const back: number[] = [];
    if (before) {
      for (let tryStart = Math.max(0, at - before * 3); tryStart < at; tryStart++) {
        const seen: number[] = [];
        let p = tryStart;
        while (p < at) { seen.push(p); p += disassemble(peek, p).length; }
        if (p === at) { back.push(...seen.slice(-before)); break; }
      }
    }
    const addrs: number[] = [...back];
    let p = at;
    for (let i = 0; i < skip; i++) p = (p + disassemble(peek, p).length) & 0xffff;
    while (addrs.length < a.instructionCount) { addrs.push(p); p = (p + disassemble(peek, p).length) & 0xffff; }
    // Fewer instructions before `at` than asked for (start of memory): pad the front.
    const pad = Math.max(0, before - back.length);
    const out: Record<string, unknown>[] = Array.from({ length: pad }, (_, i) => ({ address: ref(Math.max(0, at - pad + i)), instruction: '??', presentationHint: 'invalid' }));
    let lastLine = '';
    for (const x of addrs.slice(0, a.instructionCount - pad)) {
      const d = disassemble(peek, x, y => sym.nameAt(y));
      const l = this.line(x);
      const key = l ? `${l.file}:${l.line}` : '';
      out.push({
        address: ref(x),
        instructionBytes: d.bytes.map(hex2).join(' '),
        instruction: d.text,
        ...(sym.nameAt(x) ? { symbol: sym.nameAt(x) } : {}),
        ...(l && key !== lastLine ? { location: { name: l.file.split('/').pop(), path: l.file }, line: l.line } : {}),
      });
      lastLine = key;
    }
    return out;
  }
}

/** "0x0400": how memory and instruction addresses go to VS Code. */
function ref(addr: number): string { return '0x' + hex4(addr & 0xffff); }

/** $hex, 0xhex, %bin or decimal. */
function parseNumber(s: string): number | undefined {
  const t = s.trim();
  if (/^\$[0-9a-f]+$/i.test(t)) return parseInt(t.slice(1), 16);
  if (/^0x[0-9a-f]+$/i.test(t)) return parseInt(t.slice(2), 16);
  if (/^%[01]+$/.test(t)) return parseInt(t.slice(1), 2);
  if (/^\d+$/.test(t)) return parseInt(t, 10);
  return undefined;
}

function toBase64(b: Uint8Array): string {
  let s = '';
  for (let i = 0; i < b.length; i += 0x8000) s += String.fromCharCode(...b.subarray(i, i + 0x8000));
  return btoa(s);
}
function fromBase64(s: string): Uint8Array {
  const bin = atob(s);
  return Uint8Array.from(bin, ch => ch.charCodeAt(0));
}
