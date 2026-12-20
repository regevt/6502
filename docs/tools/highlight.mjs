// Syntax colouring for the book's code blocks: 6502 assembly (ca65), C,
// shell, JSON. Output is escaped HTML with <span class="t-..."> tokens.

const esc = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const span = (cls, s) => `<span class="t-${cls}">${esc(s)}</span>`;

const MNEMONICS = new Set(('adc and asl bbr bbs bcc bcs beq bit bmi bne bpl bra brk bvc bvs clc cld cli clv cmp cpx cpy ' +
  'dec dex dey eor inc inx iny jmp jsr lda ldx ldy lsr nop ora pha php phx phy pla plp plx ply rmb rol ror rti rts sbc ' +
  'sec sed sei smb sta stp stx sty stz tax tay trb tsb tsx txa txs tya wai').split(' '));

function asmLine(line, macros) {
  let out = '';
  let rest = line;
  // comment
  let comment = '';
  let inStr = false;
  for (let k = 0; k < rest.length; k++) {
    const c = rest[k];
    if (c === '"') inStr = !inStr;
    if (c === "'" && !inStr && rest[k + 2] === "'") { k += 2; continue; }
    if (c === ';' && !inStr) { comment = rest.slice(k); rest = rest.slice(0, k); break; }
  }
  // label at the start
  const lm = rest.match(/^([@\w.]*:|:)(?=\s|$)/) || rest.match(/^([A-Za-z_@][\w.]*)(?=\s*=)/);
  if (lm) { out += span(/=/.test(rest.slice(lm[1].length, lm[1].length + 3)) ? 'const' : 'label', lm[1]); rest = rest.slice(lm[1].length); }
  let first = true;
  const re = /("[^"]*"|'.'|\s+|\.[A-Za-z]\w*|[#$%]?[\$%]?[0-9A-Fa-f]+\b|[A-Za-z_@][\w.]*|.)/g;
  let m;
  while ((m = re.exec(rest))) {
    const t = m[1];
    if (/^\s+$/.test(t)) { out += t; continue; }
    if (t[0] === '"' || /^'.'$/.test(t)) out += span('str', t);
    else if (/^\.[A-Za-z]/.test(t)) { out += span('dir', t); first = false; }
    else if (/^#?[$%][0-9A-Fa-f]+$|^#?\d[\w]*$/.test(t)) out += span('num', t);
    else if (first && MNEMONICS.has(t.toLowerCase())) { out += span('op', t); first = false; }
    else if (first && macros.test(t)) { out += span('macro', t); first = false; }
    else if (/^[A-Za-z_@]/.test(t)) { out += span(/^[A-Z][A-Z0-9_]+$/.test(t) ? 'const' : 'id', t); first = false; }
    else { out += esc(t); }
  }
  if (comment) out += span('com', comment);
  return out;
}

const C_KEYWORDS = new Set(('auto break case char const continue default do double else enum extern float for goto if inline int long ' +
  'register return short signed sizeof static struct switch typedef union unsigned void volatile while bool true false ' +
  'uint8_t uint16_t uint32_t int8_t int16_t int32_t uint size_t').split(' '));

function cCode(code) {
  let out = '';
  const re = /(\/\*[\s\S]*?\*\/|\/\/[^\n]*|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])'|^[ \t]*#\s*\w+|\b0x[0-9a-fA-F]+u?\b|\b\d+(?:\.\d+)?[uUlLf]*\b|[A-Za-z_]\w*|[\s\S])/gm;
  let m;
  while ((m = re.exec(code))) {
    const t = m[1];
    if (t.startsWith('/*') || t.startsWith('//')) out += span('com', t);
    else if (t[0] === '"' || t[0] === "'") out += span('str', t);
    else if (/^\s*#/.test(t)) out += span('dir', t);
    else if (/^(0x|\d)/.test(t)) out += span('num', t);
    else if (C_KEYWORDS.has(t)) out += span('op', t);
    else if (/^[A-Z][A-Z0-9_]+$/.test(t)) out += span('const', t);
    else out += esc(t);
  }
  return out;
}

function shell(code) {
  return code.split('\n').map((l) => {
    const m = l.match(/^(\s*)(#.*)$/);
    if (m) return m[1] + span('com', m[2]);
    const w = l.match(/^(\s*)(\S+)(.*)$/);
    if (!w) return esc(l);
    return w[1] + span('op', w[2]) + w[3].replace(/("[^"]*"|'[^']*'|\s#.*$|[^"'#]+)/g, (t) =>
      t[0] === '"' || t[0] === "'" ? span('str', t) : /^\s#/.test(t) ? span('com', t) : esc(t));
  }).join('\n');
}

function json(code) {
  return code.replace(/("(?:\\.|[^"\\])*")(\s*:)?|\b(-?\d+(?:\.\d+)?|true|false|null)\b|([^"\d]+|.)/g, (all, str, colon, lit, other) => {
    if (str) return span(colon ? 'label' : 'str', str) + (colon || '');
    if (lit) return span('num', lit);
    return esc(other ?? all);
  });
}

export function highlight(code, lang) {
  lang = (lang || '').toLowerCase();
  if (['asm', 's', 'inc', 'ca65', '6502'].includes(lang)) {
    const macros = /^(VADDR|VPUT|VPUT16|SETPAL|RGB|COPPER|ROW8|SRC)$/;
    return code.split('\n').map((l) => asmLine(l, macros)).join('\n');
  }
  if (['c', 'h', 'cpp'].includes(lang)) return cCode(code);
  if (['bash', 'sh', 'shell', 'console'].includes(lang)) return shell(code);
  if (lang === 'json') return json(code);
  if (['pio', 'cmake', 'cfg', 'makefile', 'make'].includes(lang)) {
    return code.split('\n').map((l) => {
      const m = l.match(/^(.*?)((?:;|#|\/\/).*)?$/);
      return esc(m[1]) + (m[2] ? span('com', m[2]) : '');
    }).join('\n');
  }
  return esc(code);
}

/** The language for a file, by its name. */
export function langOf(file) {
  const ext = file.split('.').pop().toLowerCase();
  if (['s', 'inc', 'asm'].includes(ext)) return 'asm';
  if (['c', 'h'].includes(ext)) return 'c';
  if (['sh'].includes(ext)) return 'bash';
  if (['json'].includes(ext)) return 'json';
  if (['pio', 'cfg', 'txt'].includes(ext) || /makefile|cmakelists/i.test(file)) return 'cfg';
  return 'text';
}
