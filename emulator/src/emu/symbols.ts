// Symbols and source lines from ld65 debug files (`ld65 --dbgfile x.dbg`), for
// the debugger: names for addresses, addresses for names, and the source line
// each instruction came from.
//
// The file is lines of `type<TAB>key=value,key=value,...`. Used here:
//   sym   name, val, type=lab|equ|imp, scope or parent (for cheap locals "@x"), seg
//   scope id, mod (the object file it is in, in link order: the program is 0)
//   seg   id, start
//   span  id, seg, start (in the segment), size
//   file  id, name
//   line  file, line, span=a+b+...

export interface SourceLine { file: string; line: number }

interface Sym { name: string; value: number; kind: 'lab' | 'equ' }

/** One loaded debug file. */
export class SymbolFile {
  readonly symbols: Sym[] = [];
  /** The same symbols, ordered so that where a name occurs twice, the one to use comes last. */
  readonly byPriority: Sym[];
  /** Address -> source line, for every byte covered by a line. */
  readonly lines = new Map<number, SourceLine>();
  /** "file\nline" -> the addresses where that line's code starts (a line can be in several pieces). */
  readonly lineStarts = new Map<string, number[]>();

  constructor(readonly path: string, text: string) {
    const records: [string, Record<string, string>][] = [];
    for (const raw of text.split('\n')) {
      const tab = raw.indexOf('\t');
      if (tab < 0) continue;
      records.push([raw.slice(0, tab), parseFields(raw.slice(tab + 1))]);
    }
    if (!records.some(([t]) => t === 'version')) throw new Error(`${path}: not an ld65 debug file`);
    const num = (s: string | undefined) => (s === undefined ? NaN : s.startsWith('0x') ? parseInt(s.slice(2), 16) : parseInt(s, 10));

    const segStart = new Map<number, number>();
    const spans = new Map<number, { start: number; size: number }>();
    const files = new Map<number, string>();
    const symName = new Map<number, string>();
    const symScope = new Map<number, number>();
    const scopeMod = new Map<number, number>();
    for (const [t, f] of records) {
      if (t === 'seg') segStart.set(num(f.id), num(f.start));
      else if (t === 'file') files.set(num(f.id), f.name);
      else if (t === 'scope') scopeMod.set(num(f.id), num(f.mod));
      else if (t === 'sym') { symName.set(num(f.id), f.name); symScope.set(num(f.id), num(f.scope)); }
    }
    const found: { sym: Sym; order: number }[] = [];
    for (const [t, f] of records) {
      if (t === 'span') spans.set(num(f.id), { start: (segStart.get(num(f.seg)) ?? 0) + num(f.start), size: num(f.size) });
    }
    for (const [t, f] of records) {
      if (t !== 'sym' || (f.type !== 'lab' && f.type !== 'equ') || f.val === undefined) continue;
      const value = num(f.val);
      if (!(value >= 0 && value <= 0xffff)) continue;
      // Cheap locals ("@loop") are named after their parent: "send_byte@loop".
      const parent = f.parent !== undefined ? symName.get(num(f.parent)) : undefined;
      const name = parent && f.name.startsWith('@') ? parent + f.name : f.name;
      // A program is linked with the ROM's labels (rom_defs.o: labels in no segment),
      // and may use the same names itself: its own must win, then the library's.
      const mod = scopeMod.get(num(f.scope ?? String(symScope.get(num(f.parent))))) ?? 0;
      const order = f.type === 'lab' && f.seg === undefined ? -Infinity : -mod;
      const sym: Sym = { name, value, kind: f.type };
      this.symbols.push(sym);
      found.push({ sym, order });
    }
    found.sort((a, b) => (a.order < b.order ? -1 : a.order > b.order ? 1 : 0));
    this.byPriority = found.map(({ sym }) => sym);
    // Source lines: type 0 (or none), an assembly line. The smallest span wins
    // where spans nest (a macro inside a line).
    const rank = new Map<number, number>();   // per address: minus the span size
    for (const [t, f] of records) {
      if (t !== 'line' || !f.span) continue;
      const type = f.type === undefined ? 0 : num(f.type);
      if (type !== 0) continue;   // 2 = macro expansion: its line is the macro's
      const file = files.get(num(f.file));
      if (!file) continue;
      for (const id of f.span.split('+')) {
        const s = spans.get(num(id));
        if (!s || !s.size) continue;
        const r = -s.size;
        for (let a = s.start; a < s.start + s.size && a <= 0xffff; a++) {
          if ((rank.get(a) ?? -Infinity) >= r) continue;
          rank.set(a, r);
          this.lines.set(a, { file, line: num(f.line) });
        }
      }
    }
    // Where each line's code starts: the first address of every run of that line.
    for (const a of [...this.lines.keys()].sort((x, y) => x - y)) {
      const l = this.lines.get(a)!;
      const p = this.lines.get(a - 1);
      if (!p || p.file !== l.file || p.line !== l.line) {
        const key = l.file + '\n' + l.line;
        const list = this.lineStarts.get(key);
        if (list) list.push(a); else this.lineStarts.set(key, [a]);
      }
    }
  }
}

/** Split "a=1,name="x,y",b=2" into fields; quoted values may hold commas. */
function parseFields(s: string): Record<string, string> {
  const out: Record<string, string> = {};
  let i = 0;
  while (i < s.length) {
    const eq = s.indexOf('=', i);
    if (eq < 0) break;
    const key = s.slice(i, eq);
    let val: string;
    if (s[eq + 1] === '"') {
      const end = s.indexOf('"', eq + 2);
      val = s.slice(eq + 2, end < 0 ? s.length : end);
      i = (end < 0 ? s.length : end + 1) + 1; // skip the closing quote and the comma
    } else {
      const comma = s.indexOf(',', eq + 1);
      val = s.slice(eq + 1, comma < 0 ? s.length : comma);
      i = comma < 0 ? s.length : comma + 1;
    }
    out[key] = val;
  }
  return out;
}

/** All loaded debug files together. Later files win where they disagree. */
export class SymbolTable {
  private files: SymbolFile[] = [];
  private byAddr = new Map<number, string>();
  private labels: { value: number; name: string }[] = [];   // global labels (code and data), by address
  private byName = new Map<string, number>();
  private byLowerName = new Map<string, number>();

  constructor(files: SymbolFile[] = []) { this.set(files); }

  get empty(): boolean { return this.files.length === 0; }
  get count(): number { return this.byName.size; }

  set(files: SymbolFile[]): void {
    this.files = files;
    this.byAddr.clear(); this.byName.clear(); this.byLowerName.clear();
    const rank = new Map<number, number>();
    const labels = new Map<number, string>();
    for (const f of files) {
      for (const s of f.byPriority) {
        this.byName.set(s.name, s.value);
        this.byLowerName.set(s.name.toLowerCase(), s.value);
      }
      for (const s of f.symbols) {
        // Name shown for an address: a label beats a constant; a global beats a
        // local "x@y"; otherwise the later file wins.
        const r = (s.kind === 'lab' ? 2 : 0) + (s.name.includes('@') ? 0 : 1);
        if ((rank.get(s.value) ?? -1) <= r) { rank.set(s.value, r); this.byAddr.set(s.value, s.name); }
        if (s.kind === 'lab' && !s.name.includes('@')) labels.set(s.value, s.name);
      }
    }
    this.labels = [...labels].map(([value, name]) => ({ value, name })).sort((a, b) => a.value - b.value);
  }

  /** The name for exactly this address. */
  nameAt(addr: number): string | undefined { return this.byAddr.get(addr); }

  /** "name" or "name+3": the nearest label at or below addr, at most `within` bytes below. */
  describe(addr: number, within = 256): string | undefined {
    const exact = this.byAddr.get(addr);
    if (exact) return exact;
    let lo = 0, hi = this.labels.length - 1, best = -1;
    while (lo <= hi) { const mid = (lo + hi) >> 1; if (this.labels[mid].value <= addr) { best = mid; lo = mid + 1; } else hi = mid - 1; }
    if (best < 0) return undefined;
    const l = this.labels[best];
    return addr - l.value < within ? `${l.name}+${addr - l.value}` : undefined;
  }

  /** Address of a name: exact, then any case, then a unique local ("@loop"). */
  lookup(name: string): number | undefined {
    const exact = this.byName.get(name) ?? this.byLowerName.get(name.toLowerCase());
    if (exact !== undefined) return exact;
    if (name.startsWith('@')) {
      const hits = [...this.byName].filter(([n]) => n.toLowerCase().endsWith(name.toLowerCase()));
      if (hits.length === 1) return hits[0][1];
    }
    return undefined;
  }

  /**
   * Where to stop for a breakpoint on file:line: the start addresses of that
   * line, or of the next line below it with code (within 20 lines). `line` is
   * the line actually used. A file is matched by its full path, else by its name
   * when only one loaded file has that name.
   */
  addressesForLine(file: string, line: number): { line: number; addrs: number[] } | undefined {
    const name = this.matchFile(file);
    if (!name) return undefined;
    for (let l = line; l < line + 20; l++) {
      const addrs: number[] = [];
      for (const f of this.files) addrs.push(...(f.lineStarts.get(name + '\n' + l) ?? []));
      if (addrs.length) return { line: l, addrs: [...new Set(addrs)].sort((x, y) => x - y) };
    }
    return undefined;
  }

  /** The loaded source file a path refers to. */
  private matchFile(path: string): string | undefined {
    const norm = (p: string) => p.replace(/\\/g, '/');
    const want = norm(path);
    const all = new Set<string>();
    for (const f of this.files) for (const l of f.lines.values()) all.add(l.file);
    for (const f of all) if (norm(f) === want) return f;
    const base = want.split('/').pop()!.toLowerCase();
    const same = [...all].filter(f => norm(f).split('/').pop()!.toLowerCase() === base);
    return same.length === 1 ? same[0] : undefined;
  }

  /** True when a line's code starts at addr (a breakpoint or a loop back would land here). */
  isLineStart(addr: number): boolean {
    const l = this.lineAt(addr);
    if (!l) return false;
    const p = this.lineAt(addr - 1);
    return !p || p.file !== l.file || p.line !== l.line;
  }

  /** The source line an address belongs to. */
  lineAt(addr: number): SourceLine | undefined {
    for (let i = this.files.length - 1; i >= 0; i--) {
      const l = this.files[i].lines.get(addr);
      if (l) return l;
    }
    return undefined;
  }
}
