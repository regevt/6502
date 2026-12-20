import { hex2, hex4 } from './config';

// 65C02 opcode table: "MNEMONIC mode" per opcode. Modes:
// imp acc imm zp zpx zpy abs abx aby ind izx izy izp iax rel zpr (zp,relative for BBR/BBS)
const T = [
  'BRK imm', 'ORA izx', 'NOP imm', 'NOP imp', 'TSB zp', 'ORA zp', 'ASL zp', 'RMB0 zp', 'PHP imp', 'ORA imm', 'ASL acc', 'NOP imp', 'TSB abs', 'ORA abs', 'ASL abs', 'BBR0 zpr',
  'BPL rel', 'ORA izy', 'ORA izp', 'NOP imp', 'TRB zp', 'ORA zpx', 'ASL zpx', 'RMB1 zp', 'CLC imp', 'ORA aby', 'INC acc', 'NOP imp', 'TRB abs', 'ORA abx', 'ASL abx', 'BBR1 zpr',
  'JSR abs', 'AND izx', 'NOP imm', 'NOP imp', 'BIT zp', 'AND zp', 'ROL zp', 'RMB2 zp', 'PLP imp', 'AND imm', 'ROL acc', 'NOP imp', 'BIT abs', 'AND abs', 'ROL abs', 'BBR2 zpr',
  'BMI rel', 'AND izy', 'AND izp', 'NOP imp', 'BIT zpx', 'AND zpx', 'ROL zpx', 'RMB3 zp', 'SEC imp', 'AND aby', 'DEC acc', 'NOP imp', 'BIT abx', 'AND abx', 'ROL abx', 'BBR3 zpr',
  'RTI imp', 'EOR izx', 'NOP imm', 'NOP imp', 'NOP zp', 'EOR zp', 'LSR zp', 'RMB4 zp', 'PHA imp', 'EOR imm', 'LSR acc', 'NOP imp', 'JMP abs', 'EOR abs', 'LSR abs', 'BBR4 zpr',
  'BVC rel', 'EOR izy', 'EOR izp', 'NOP imp', 'NOP zpx', 'EOR zpx', 'LSR zpx', 'RMB5 zp', 'CLI imp', 'EOR aby', 'PHY imp', 'NOP imp', 'NOP abs', 'EOR abx', 'LSR abx', 'BBR5 zpr',
  'RTS imp', 'ADC izx', 'NOP imm', 'NOP imp', 'STZ zp', 'ADC zp', 'ROR zp', 'RMB6 zp', 'PLA imp', 'ADC imm', 'ROR acc', 'NOP imp', 'JMP ind', 'ADC abs', 'ROR abs', 'BBR6 zpr',
  'BVS rel', 'ADC izy', 'ADC izp', 'NOP imp', 'STZ zpx', 'ADC zpx', 'ROR zpx', 'RMB7 zp', 'SEI imp', 'ADC aby', 'PLY imp', 'NOP imp', 'JMP iax', 'ADC abx', 'ROR abx', 'BBR7 zpr',
  'BRA rel', 'STA izx', 'NOP imm', 'NOP imp', 'STY zp', 'STA zp', 'STX zp', 'SMB0 zp', 'DEY imp', 'BIT imm', 'TXA imp', 'NOP imp', 'STY abs', 'STA abs', 'STX abs', 'BBS0 zpr',
  'BCC rel', 'STA izy', 'STA izp', 'NOP imp', 'STY zpx', 'STA zpx', 'STX zpy', 'SMB1 zp', 'TYA imp', 'STA aby', 'TXS imp', 'NOP imp', 'STZ abs', 'STA abx', 'STZ abx', 'BBS1 zpr',
  'LDY imm', 'LDA izx', 'LDX imm', 'NOP imp', 'LDY zp', 'LDA zp', 'LDX zp', 'SMB2 zp', 'TAY imp', 'LDA imm', 'TAX imp', 'NOP imp', 'LDY abs', 'LDA abs', 'LDX abs', 'BBS2 zpr',
  'BCS rel', 'LDA izy', 'LDA izp', 'NOP imp', 'LDY zpx', 'LDA zpx', 'LDX zpy', 'SMB3 zp', 'CLV imp', 'LDA aby', 'TSX imp', 'NOP imp', 'LDY abx', 'LDA abx', 'LDX aby', 'BBS3 zpr',
  'CPY imm', 'CMP izx', 'NOP imm', 'NOP imp', 'CPY zp', 'CMP zp', 'DEC zp', 'SMB4 zp', 'INY imp', 'CMP imm', 'DEX imp', 'WAI imp', 'CPY abs', 'CMP abs', 'DEC abs', 'BBS4 zpr',
  'BNE rel', 'CMP izy', 'CMP izp', 'NOP imp', 'NOP zpx', 'CMP zpx', 'DEC zpx', 'SMB5 zp', 'CLD imp', 'CMP aby', 'PHX imp', 'STP imp', 'NOP abs', 'CMP abx', 'DEC abx', 'BBS5 zpr',
  'CPX imm', 'SBC izx', 'NOP imm', 'NOP imp', 'CPX zp', 'SBC zp', 'INC zp', 'SMB6 zp', 'INX imp', 'SBC imm', 'NOP imp', 'NOP imp', 'CPX abs', 'SBC abs', 'INC abs', 'BBS6 zpr',
  'BEQ rel', 'SBC izy', 'SBC izp', 'NOP imp', 'NOP zpx', 'SBC zpx', 'INC zpx', 'SMB7 zp', 'SED imp', 'SBC aby', 'PLX imp', 'NOP imp', 'NOP abs', 'SBC abx', 'INC abx', 'BBS7 zpr',
];

const LEN: Record<string, number> = {
  imp: 1, acc: 1, imm: 2, zp: 2, zpx: 2, zpy: 2, izx: 2, izy: 2, izp: 2, rel: 2,
  abs: 3, abx: 3, aby: 3, ind: 3, iax: 3, zpr: 3,
};

export interface DisasmLine { addr: number; bytes: number[]; text: string; length: number }

export function disassemble(peek: (a: number) => number, addr: number, labelFor?: (a: number) => string | undefined): DisasmLine {
  const op = peek(addr);
  const [mn, mode] = T[op].split(' ');
  const len = LEN[mode];
  const bytes = [op];
  for (let i = 1; i < len; i++) bytes.push(peek((addr + i) & 0xffff));
  const b1 = bytes[1] ?? 0, w = b1 | ((bytes[2] ?? 0) << 8);
  const L = (a: number, h: string) => labelFor?.(a) ?? h;
  const rel = (o: number, base: number) => (base + ((o << 24) >> 24)) & 0xffff;
  let operand = '';
  switch (mode) {
    case 'acc': operand = 'A'; break;
    case 'imm': operand = `#$${hex2(b1)}`; break;
    case 'zp': operand = L(b1, `$${hex2(b1)}`); break;
    case 'zpx': operand = `${L(b1, `$${hex2(b1)}`)},X`; break;
    case 'zpy': operand = `${L(b1, `$${hex2(b1)}`)},Y`; break;
    case 'izx': operand = `($${hex2(b1)},X)`; break;
    case 'izy': operand = `($${hex2(b1)}),Y`; break;
    case 'izp': operand = `($${hex2(b1)})`; break;
    case 'abs': operand = L(w, `$${hex4(w)}`); break;
    case 'abx': operand = `${L(w, `$${hex4(w)}`)},X`; break;
    case 'aby': operand = `${L(w, `$${hex4(w)}`)},Y`; break;
    case 'ind': operand = `(${L(w, `$${hex4(w)}`)})`; break;
    case 'iax': operand = `(${L(w, `$${hex4(w)}`)},X)`; break;
    case 'rel': { const t = rel(b1, addr + 2); operand = L(t, `$${hex4(t)}`); break; }
    case 'zpr': { const t = rel(bytes[2] ?? 0, addr + 3); operand = `$${hex2(b1)},${L(t, `$${hex4(t)}`)}`; break; }
  }
  return { addr, bytes, length: len, text: operand ? `${mn} ${operand}` : mn };
}
