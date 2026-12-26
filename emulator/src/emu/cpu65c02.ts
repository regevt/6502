// WDC 65C02 CPU core, including RMB/SMB/BBR/BBS, WAI and STP.

export interface CpuBus {
  read(addr: number): number;
  write(addr: number, value: number): void;
}

type Op = () => void;
type AddrFn = () => number;

export class CPU65C02 {
  a = 0; x = 0; y = 0; sp = 0xfd; pc = 0;
  // Status flags, each 0 or 1.
  n = 0; v = 0; d = 0; i = 1; z = 0; c = 0;
  cycles = 0;
  /** Level-sensitive IRQ input, driven by the machine from device state. */
  irqLine = false;
  /** Set to request an NMI (edge). */
  nmiPending = false;
  /** Set by WAI until an interrupt arrives. */
  waiting = false;
  /** Set by STP until reset. */
  stopped = false;
  /** Interrupts (IRQ, NMI, BRK) entered and not yet left by RTI: lets the debugger tell a handler from the code it interrupted. */
  interruptDepth = 0;

  private readonly ops: Op[];
  private readonly cyc: number[];

  constructor(private readonly bus: CpuBus) {
    const [ops, cyc] = this.buildTable();
    this.ops = ops;
    this.cyc = cyc;
  }

  private rd(a: number): number { return this.bus.read(a & 0xffff); }
  private wr(a: number, v: number): void { this.bus.write(a & 0xffff, v & 0xff); }
  private rd16(a: number): number { return this.rd(a) | (this.rd(a + 1) << 8); }
  private rd16zp(a: number): number { return this.rd(a & 0xff) | (this.rd((a + 1) & 0xff) << 8); }
  private fetch(): number { const v = this.rd(this.pc); this.pc = (this.pc + 1) & 0xffff; return v; }
  private fetch16(): number { const v = this.rd16(this.pc); this.pc = (this.pc + 2) & 0xffff; return v; }
  private push(v: number): void { this.wr(0x100 | this.sp, v); this.sp = (this.sp - 1) & 0xff; }
  private pull(): number { this.sp = (this.sp + 1) & 0xff; return this.rd(0x100 | this.sp); }

  /** Status register as pushed to the stack; `b` sets the B flag. */
  getP(b = 1): number {
    return (this.n << 7) | (this.v << 6) | 0x20 | (b << 4) | (this.d << 3) | (this.i << 2) | (this.z << 1) | this.c;
  }
  setP(p: number): void {
    this.n = (p >> 7) & 1; this.v = (p >> 6) & 1; this.d = (p >> 3) & 1;
    this.i = (p >> 2) & 1; this.z = (p >> 1) & 1; this.c = p & 1;
  }
  private nz(v: number): number { v &= 0xff; this.n = v >> 7; this.z = v === 0 ? 1 : 0; return v; }

  reset(): void {
    this.sp = 0xfd; this.i = 1; this.d = 0;
    this.waiting = false; this.stopped = false; this.nmiPending = false;
    this.interruptDepth = 0;
    this.pc = this.rd16(0xfffc);
    this.cycles += 7;
  }

  private interrupt(vector: number, brk: boolean): void {
    this.push(this.pc >> 8); this.push(this.pc & 0xff);
    this.push(this.getP(brk ? 1 : 0));
    this.i = 1; this.d = 0;
    this.pc = this.rd16(vector);
    this.cycles += 7;
    this.interruptDepth++;
  }

  /** Executes one instruction, or services a pending interrupt. Returns cycles used. */
  step(): number {
    const start = this.cycles;
    if (this.stopped) { this.cycles += 1; return 1; }
    if (this.nmiPending) {
      this.nmiPending = false; this.waiting = false;
      this.interrupt(0xfffa, false);
      return this.cycles - start;
    }
    if (this.irqLine) {
      this.waiting = false;
      if (!this.i) { this.interrupt(0xfffe, false); return this.cycles - start; }
    }
    if (this.waiting) { this.cycles += 1; return 1; }
    const op = this.fetch();
    this.cycles += this.cyc[op];
    this.ops[op]();
    return this.cycles - start;
  }

  // ---- addressing modes: each returns the effective address ----
  private aImm(): number { const a = this.pc; this.pc = (this.pc + 1) & 0xffff; return a; }
  private aZp(): number { return this.fetch(); }
  private aZpx(): number { return (this.fetch() + this.x) & 0xff; }
  private aZpy(): number { return (this.fetch() + this.y) & 0xff; }
  private aAbs(): number { return this.fetch16(); }
  private aAbsIdx(idx: number, penalty: boolean): number {
    const b = this.fetch16(); const a = (b + idx) & 0xffff;
    if (penalty && ((a ^ b) & 0xff00)) this.cycles++;
    return a;
  }
  private aIzx(): number { return this.rd16zp(this.fetch() + this.x); }
  private aIzy(penalty: boolean): number {
    const b = this.rd16zp(this.fetch()); const a = (b + this.y) & 0xffff;
    if (penalty && ((a ^ b) & 0xff00)) this.cycles++;
    return a;
  }
  private aIzp(): number { return this.rd16zp(this.fetch()); }

  // ---- ALU ----
  private adc(m: number): void {
    if (this.d) {
      let lo = (this.a & 0x0f) + (m & 0x0f) + this.c;
      let hi = (this.a & 0xf0) + (m & 0xf0);
      if (lo > 0x09) lo += 0x06;
      if (lo > 0x0f) hi += 0x10;
      this.v = ((~(this.a ^ m) & (this.a ^ hi)) & 0x80) ? 1 : 0;
      if (hi > 0x90) hi += 0x60;
      this.c = hi > 0xff ? 1 : 0;
      this.a = this.nz((lo & 0x0f) | (hi & 0xf0));
      this.cycles++; // 65C02 takes one extra cycle in decimal mode
    } else {
      const r = this.a + m + this.c;
      this.v = ((~(this.a ^ m) & (this.a ^ r)) & 0x80) ? 1 : 0;
      this.c = r > 0xff ? 1 : 0;
      this.a = this.nz(r);
    }
  }
  private sbc(m: number): void {
    if (this.d) {
      const borrow = 1 - this.c;
      const bin = this.a - m - borrow;
      this.v = (((this.a ^ m) & (this.a ^ bin)) & 0x80) ? 1 : 0;
      const lo = (this.a & 0x0f) - (m & 0x0f) - borrow;
      let r = bin;
      if (r < 0) r -= 0x60;
      if (lo < 0) r -= 0x06;
      this.c = bin >= 0 ? 1 : 0;
      this.a = this.nz(r & 0xff);
      this.cycles++;
    } else {
      this.adc(m ^ 0xff);
    }
  }
  private cmp(r: number, m: number): void { const t = r - m; this.c = t >= 0 ? 1 : 0; this.nz(t); }
  private asl(v: number): number { this.c = (v >> 7) & 1; return this.nz(v << 1); }
  private lsr(v: number): number { this.c = v & 1; return this.nz(v >> 1); }
  private rol(v: number): number { const c = this.c; this.c = (v >> 7) & 1; return this.nz((v << 1) | c); }
  private ror(v: number): number { const c = this.c; this.c = v & 1; return this.nz((v >> 1) | (c << 7)); }
  private branch(cond: boolean | number): void {
    const off = this.fetch();
    if (cond) {
      const t = (this.pc + ((off << 24) >> 24)) & 0xffff;
      this.cycles += ((t ^ this.pc) & 0xff00) ? 2 : 1;
      this.pc = t;
    }
  }

  private buildTable(): [Op[], number[]] {
    const ops: (Op | undefined)[] = new Array(256);
    const cyc: number[] = new Array(256).fill(1);
    const def = (op: number, c: number, fn: Op) => { ops[op] = fn; cyc[op] = c; };

    const M: Record<string, AddrFn> = {
      imm: () => this.aImm(), zp: () => this.aZp(), zpx: () => this.aZpx(), zpy: () => this.aZpy(),
      abs: () => this.aAbs(),
      absx: () => this.aAbsIdx(this.x, true), absy: () => this.aAbsIdx(this.y, true),
      absxw: () => this.aAbsIdx(this.x, false), absyw: () => this.aAbsIdx(this.y, false),
      izx: () => this.aIzx(), izy: () => this.aIzy(true), izyw: () => this.aIzy(false), izp: () => this.aIzp(),
    };
    const group = (list: [string, number, number][], fn: (addr: number) => void) => {
      for (const [m, op, c] of list) { const am = M[m]; def(op, c, () => fn(am())); }
    };

    // Loads and stores
    group([['imm', 0xa9, 2], ['zp', 0xa5, 3], ['zpx', 0xb5, 4], ['abs', 0xad, 4], ['absx', 0xbd, 4], ['absy', 0xb9, 4], ['izx', 0xa1, 6], ['izy', 0xb1, 5], ['izp', 0xb2, 5]],
      a => { this.a = this.nz(this.rd(a)); });
    group([['imm', 0xa2, 2], ['zp', 0xa6, 3], ['zpy', 0xb6, 4], ['abs', 0xae, 4], ['absy', 0xbe, 4]],
      a => { this.x = this.nz(this.rd(a)); });
    group([['imm', 0xa0, 2], ['zp', 0xa4, 3], ['zpx', 0xb4, 4], ['abs', 0xac, 4], ['absx', 0xbc, 4]],
      a => { this.y = this.nz(this.rd(a)); });
    group([['zp', 0x85, 3], ['zpx', 0x95, 4], ['abs', 0x8d, 4], ['absxw', 0x9d, 5], ['absyw', 0x99, 5], ['izx', 0x81, 6], ['izyw', 0x91, 6], ['izp', 0x92, 5]],
      a => this.wr(a, this.a));
    group([['zp', 0x86, 3], ['zpy', 0x96, 4], ['abs', 0x8e, 4]], a => this.wr(a, this.x));
    group([['zp', 0x84, 3], ['zpx', 0x94, 4], ['abs', 0x8c, 4]], a => this.wr(a, this.y));
    group([['zp', 0x64, 3], ['zpx', 0x74, 4], ['abs', 0x9c, 4], ['absxw', 0x9e, 5]], a => this.wr(a, 0));

    // ORA AND EOR ADC CMP SBC share one addressing layout
    const alu = (base: number, fn: (m: number) => void) => group([
      ['imm', base + 0x09, 2], ['zp', base + 0x05, 3], ['zpx', base + 0x15, 4], ['abs', base + 0x0d, 4],
      ['absx', base + 0x1d, 4], ['absy', base + 0x19, 4], ['izx', base + 0x01, 6], ['izy', base + 0x11, 5], ['izp', base + 0x12, 5],
    ], a => fn(this.rd(a)));
    alu(0x00, m => { this.a = this.nz(this.a | m); });
    alu(0x20, m => { this.a = this.nz(this.a & m); });
    alu(0x40, m => { this.a = this.nz(this.a ^ m); });
    alu(0x60, m => this.adc(m));
    alu(0xc0, m => this.cmp(this.a, m));
    alu(0xe0, m => this.sbc(m));

    group([['imm', 0xe0, 2], ['zp', 0xe4, 3], ['abs', 0xec, 4]], a => this.cmp(this.x, this.rd(a)));
    group([['imm', 0xc0, 2], ['zp', 0xc4, 3], ['abs', 0xcc, 4]], a => this.cmp(this.y, this.rd(a)));

    // BIT (immediate form only affects Z)
    group([['zp', 0x24, 3], ['zpx', 0x34, 4], ['abs', 0x2c, 4], ['absx', 0x3c, 4]], a => {
      const m = this.rd(a); this.z = (this.a & m) === 0 ? 1 : 0; this.n = (m >> 7) & 1; this.v = (m >> 6) & 1;
    });
    def(0x89, 2, () => { const m = this.fetch(); this.z = (this.a & m) === 0 ? 1 : 0; });

    // Shifts and rotates
    const shift = (base: number, fn: (v: number) => number) => {
      def(base + 0x0a, 2, () => { this.a = fn(this.a); });
      group([['zp', base + 0x06, 5], ['zpx', base + 0x16, 6], ['abs', base + 0x0e, 6], ['absx', base + 0x1e, 6]],
        a => this.wr(a, fn(this.rd(a))));
    };
    shift(0x00, v => this.asl(v));
    shift(0x20, v => this.rol(v));
    shift(0x40, v => this.lsr(v));
    shift(0x60, v => this.ror(v));

    // INC / DEC
    group([['zp', 0xe6, 5], ['zpx', 0xf6, 6], ['abs', 0xee, 6], ['absxw', 0xfe, 7]], a => this.wr(a, this.nz(this.rd(a) + 1)));
    group([['zp', 0xc6, 5], ['zpx', 0xd6, 6], ['abs', 0xce, 6], ['absxw', 0xde, 7]], a => this.wr(a, this.nz(this.rd(a) - 1)));
    def(0x1a, 2, () => { this.a = this.nz(this.a + 1); });
    def(0x3a, 2, () => { this.a = this.nz(this.a - 1); });

    // TSB / TRB
    group([['zp', 0x04, 5], ['abs', 0x0c, 6]], a => { const m = this.rd(a); this.z = (m & this.a) ? 0 : 1; this.wr(a, m | this.a); });
    group([['zp', 0x14, 5], ['abs', 0x1c, 6]], a => { const m = this.rd(a); this.z = (m & this.a) ? 0 : 1; this.wr(a, m & ~this.a); });

    // Transfers and register increments
    def(0xaa, 2, () => { this.x = this.nz(this.a); });
    def(0x8a, 2, () => { this.a = this.nz(this.x); });
    def(0xa8, 2, () => { this.y = this.nz(this.a); });
    def(0x98, 2, () => { this.a = this.nz(this.y); });
    def(0xba, 2, () => { this.x = this.nz(this.sp); });
    def(0x9a, 2, () => { this.sp = this.x; });
    def(0xe8, 2, () => { this.x = this.nz(this.x + 1); });
    def(0xca, 2, () => { this.x = this.nz(this.x - 1); });
    def(0xc8, 2, () => { this.y = this.nz(this.y + 1); });
    def(0x88, 2, () => { this.y = this.nz(this.y - 1); });

    // Stack
    def(0x48, 3, () => this.push(this.a));
    def(0x68, 4, () => { this.a = this.nz(this.pull()); });
    def(0xda, 3, () => this.push(this.x));
    def(0xfa, 4, () => { this.x = this.nz(this.pull()); });
    def(0x5a, 3, () => this.push(this.y));
    def(0x7a, 4, () => { this.y = this.nz(this.pull()); });
    def(0x08, 3, () => this.push(this.getP(1)));
    def(0x28, 4, () => this.setP(this.pull()));

    // Flags
    def(0x18, 2, () => { this.c = 0; }); def(0x38, 2, () => { this.c = 1; });
    def(0x58, 2, () => { this.i = 0; }); def(0x78, 2, () => { this.i = 1; });
    def(0xd8, 2, () => { this.d = 0; }); def(0xf8, 2, () => { this.d = 1; });
    def(0xb8, 2, () => { this.v = 0; });

    // Branches
    def(0x10, 2, () => this.branch(!this.n)); def(0x30, 2, () => this.branch(this.n));
    def(0x50, 2, () => this.branch(!this.v)); def(0x70, 2, () => this.branch(this.v));
    def(0x90, 2, () => this.branch(!this.c)); def(0xb0, 2, () => this.branch(this.c));
    def(0xd0, 2, () => this.branch(!this.z)); def(0xf0, 2, () => this.branch(this.z));
    def(0x80, 3, () => {
      const off = this.fetch(); const t = (this.pc + ((off << 24) >> 24)) & 0xffff;
      if ((t ^ this.pc) & 0xff00) this.cycles++;
      this.pc = t;
    });

    // Jumps, subroutines, interrupts
    def(0x4c, 3, () => { this.pc = this.fetch16(); });
    def(0x6c, 6, () => { this.pc = this.rd16(this.fetch16()); });
    def(0x7c, 6, () => { this.pc = this.rd16((this.fetch16() + this.x) & 0xffff); });
    def(0x20, 6, () => {
      const t = this.fetch16(); const r = (this.pc - 1) & 0xffff;
      this.push(r >> 8); this.push(r & 0xff); this.pc = t;
    });
    def(0x60, 6, () => { const lo = this.pull(); const hi = this.pull(); this.pc = (((hi << 8) | lo) + 1) & 0xffff; });
    def(0x40, 6, () => {
      this.setP(this.pull()); const lo = this.pull(); const hi = this.pull(); this.pc = (hi << 8) | lo;
      if (this.interruptDepth > 0) this.interruptDepth--;
    });
    def(0x00, 0, () => { this.pc = (this.pc + 1) & 0xffff; this.interrupt(0xfffe, true); });

    def(0xea, 2, () => {});
    def(0xcb, 3, () => { this.waiting = true; });   // WAI
    def(0xdb, 3, () => { this.stopped = true; });   // STP

    // RMB / SMB / BBR / BBS
    for (let b = 0; b < 8; b++) {
      const bit = 1 << b;
      def(0x07 + (b << 4), 5, () => { const a = this.fetch(); this.wr(a, this.rd(a) & ~bit); });
      def(0x87 + (b << 4), 5, () => { const a = this.fetch(); this.wr(a, this.rd(a) | bit); });
      def(0x0f + (b << 4), 5, () => { const a = this.fetch(); this.branch(!(this.rd(a) & bit)); });
      def(0x8f + (b << 4), 5, () => { const a = this.fetch(); this.branch((this.rd(a) & bit) !== 0); });
    }

    // Every remaining opcode is a NOP on the 65C02, of varying length.
    for (let op = 0; op < 256; op++) {
      if (ops[op]) continue;
      if ((op & 0x0f) === 0x02) def(op, 2, () => { this.fetch(); });
      else if (op === 0x44) def(op, 3, () => { this.fetch(); });
      else if (op === 0x54 || op === 0xd4 || op === 0xf4) def(op, 4, () => { this.fetch(); });
      else if (op === 0x5c) def(op, 8, () => { this.fetch16(); });
      else if (op === 0xdc || op === 0xfc) def(op, 4, () => { this.fetch16(); });
      else def(op, 1, () => {});
    }
    return [ops as Op[], cyc];
  }
}
