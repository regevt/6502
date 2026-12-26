// Character-cell terminal with a small ANSI/VT100 subset. Used for the VGA
// screen and the serial console; rendering is left to the UI.

export interface TerminalOptions {
  cols: number;
  rows: number;
  backspace: 'erase' | 'move';
  lfImpliesCr: boolean;
  /** Lines kept after they scroll off the top (0 = none). */
  scrollback?: number;
}

// Standard 8-colour ANSI palette, plus bright variants.
export const ANSI_COLORS = [
  '#000000', '#aa0000', '#00aa00', '#aa5500', '#0000aa', '#aa00aa', '#00aaaa', '#aaaaaa',
  '#555555', '#ff5555', '#55ff55', '#ffff55', '#5555ff', '#ff55ff', '#55ffff', '#ffffff',
];

/** Cell attribute: low nibble fg, high nibble bg; 0xff = default colours. */
const DEFAULT_ATTR = 0xff;

export class Terminal {
  readonly cols: number;
  readonly rows: number;
  chars: Uint8Array;
  attrs: Uint8Array;
  cx = 0;
  cy = 0;
  dirty = true;
  private attr = DEFAULT_ATTR;
  private state: 'normal' | 'esc' | 'csi' = 'normal';
  private params = '';
  private savedX = 0;
  private savedY = 0;
  /** Lines that scrolled off the top, oldest first (see TerminalOptions.scrollback). */
  private history: string[] = [];

  constructor(private readonly opts: TerminalOptions) {
    this.cols = opts.cols;
    this.rows = opts.rows;
    this.chars = new Uint8Array(this.cols * this.rows).fill(0x20);
    this.attrs = new Uint8Array(this.cols * this.rows).fill(DEFAULT_ATTR);
  }

  clear(): void {
    this.chars.fill(0x20);
    this.attrs.fill(DEFAULT_ATTR);
    this.cx = this.cy = 0;
    this.state = 'normal';
    this.history = [];
    this.dirty = true;
  }

  /** Text of one row, trailing spaces trimmed. */
  line(y: number): string {
    let s = '';
    for (let x = 0; x < this.cols; x++) s += String.fromCharCode(this.chars[y * this.cols + x]);
    return s.replace(/\s+$/, '');
  }
  /** The screen, after the scrollback lines when there are any. */
  text(): string {
    const lines: string[] = [...this.history];
    for (let y = 0; y < this.rows; y++) lines.push(this.line(y));
    return lines.join('\n').replace(/\s+$/, '');
  }

  private scroll(): void {
    const keep = this.opts.scrollback ?? 0;
    if (keep > 0) {
      this.history.push(this.line(0));
      if (this.history.length > keep) this.history.splice(0, this.history.length - keep);
    }
    this.chars.copyWithin(0, this.cols);
    this.attrs.copyWithin(0, this.cols);
    this.chars.fill(0x20, (this.rows - 1) * this.cols);
    this.attrs.fill(DEFAULT_ATTR, (this.rows - 1) * this.cols);
  }
  private lineFeed(): void {
    if (++this.cy >= this.rows) { this.cy = this.rows - 1; this.scroll(); }
  }
  private eraseRange(from: number, to: number): void {
    this.chars.fill(0x20, from, to);
    this.attrs.fill(DEFAULT_ATTR, from, to);
  }

  write(byte: number): void {
    this.dirty = true;
    byte &= 0xff;
    if (this.state === 'esc') {
      if (byte === 0x5b) { this.state = 'csi'; this.params = ''; }
      else if (byte === 0x63) { this.clear(); } // ESC c: full reset
      else this.state = 'normal';
      if (byte !== 0x5b) this.state = 'normal';
      return;
    }
    if (this.state === 'csi') {
      if ((byte >= 0x30 && byte <= 0x3f)) { this.params += String.fromCharCode(byte); return; }
      this.state = 'normal';
      this.csi(String.fromCharCode(byte));
      return;
    }
    switch (byte) {
      case 0x1b: this.state = 'esc'; return;
      case 0x0d: this.cx = 0; return;
      case 0x0a: if (this.opts.lfImpliesCr) this.cx = 0; this.lineFeed(); return;
      case 0x08: case 0x7f:
        if (this.cx > 0) this.cx--;
        if (this.opts.backspace === 'erase') this.chars[this.cy * this.cols + this.cx] = 0x20;
        return;
      case 0x09: this.cx = Math.min(this.cols - 1, (this.cx + 8) & ~7); return;
      case 0x0c: this.clear(); return;
      case 0x07: case 0x00: return;
    }
    if (byte < 0x20) return;
    if (this.cx >= this.cols) { this.cx = 0; this.lineFeed(); }
    const i = this.cy * this.cols + this.cx;
    this.chars[i] = byte;
    this.attrs[i] = this.attr;
    this.cx++;
  }

  private csi(final: string): void {
    const p = this.params.split(';').map(s => (s === '' ? NaN : parseInt(s, 10)));
    const n = (i: number, d = 1) => (Number.isNaN(p[i]) || p[i] === undefined ? d : p[i]);
    const clampX = () => { this.cx = Math.max(0, Math.min(this.cols - 1, this.cx)); };
    const clampY = () => { this.cy = Math.max(0, Math.min(this.rows - 1, this.cy)); };
    switch (final) {
      case 'A': this.cy -= n(0); clampY(); break;
      case 'B': this.cy += n(0); clampY(); break;
      case 'C': this.cx += n(0); clampX(); break;
      case 'D': this.cx -= n(0); clampX(); break;
      case 'H': case 'f': this.cy = n(0) - 1; this.cx = n(1) - 1; clampX(); clampY(); break;
      case 'J': {
        const mode = n(0, 0); const here = this.cy * this.cols + this.cx;
        if (mode === 0) this.eraseRange(here, this.chars.length);
        else if (mode === 1) this.eraseRange(0, here + 1);
        else { this.eraseRange(0, this.chars.length); if (mode === 2) { this.cx = 0; this.cy = 0; } }
        break;
      }
      case 'K': {
        const mode = n(0, 0); const row = this.cy * this.cols;
        if (mode === 0) this.eraseRange(row + this.cx, row + this.cols);
        else if (mode === 1) this.eraseRange(row, row + this.cx + 1);
        else this.eraseRange(row, row + this.cols);
        break;
      }
      case 'm': this.sgr(p); break;
      case 's': this.savedX = this.cx; this.savedY = this.cy; break;
      case 'u': this.cx = this.savedX; this.cy = this.savedY; break;
    }
  }

  private sgr(p: number[]): void {
    for (const raw of p.length ? p : [0]) {
      const v = Number.isNaN(raw) ? 0 : raw;
      let fg = this.attr & 0x0f, bg = this.attr >> 4;
      if (v === 0) { this.attr = DEFAULT_ATTR; continue; }
      if (v === 1 && fg !== 0x0f) fg |= 8;
      else if (v >= 30 && v <= 37) fg = v - 30 + (fg !== 0x0f && fg & 8 ? 8 : 0);
      else if (v >= 90 && v <= 97) fg = v - 90 + 8;
      else if (v >= 40 && v <= 47) bg = v - 40;
      else if (v === 39) fg = 0x0f;
      else if (v === 49) bg = 0x0f;
      this.attr = ((bg & 0x0f) << 4) | (fg & 0x0f);
    }
  }
}

/** Resolve a cell attribute to colours. Nibble value 15 means "use the default". */
export function cellColors(attr: number, fgDefault: string, bgDefault: string): [string, string] {
  const fg = attr & 0x0f, bg = attr >> 4;
  return [fg === 0x0f ? fgDefault : ANSI_COLORS[fg], bg === 0x0f ? bgDefault : ANSI_COLORS[bg]];
}
