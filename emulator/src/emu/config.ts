// Machine description loaded from machine.json.
// Numbers may be written as JSON numbers, "0xC000", "$C000" or "%10000000".

export type Num = number | string;
export type PortName = 'A' | 'B';

export interface RegionConfig {
  /** ram, rom, via, acia, or null (reads `fill`, ignores writes). */
  type: 'ram' | 'rom' | 'via' | 'acia' | 'pico' | 'null';
  /** Name used to refer to a device from the vga/keyboard/serial sections. */
  name?: string;
  start: Num;
  end: Num;
  /** ROM image path, relative to the config file. */
  file?: string;
  /** Byte offset into the ROM image that appears at `start`. */
  offset?: Num;
  /**
   * Switchable ROM banks: bank name -> offset into the image, like the mike42
   * board's SW2 driving the EEPROM's A14 ({"low": "$0000", "high": "$4000"}).
   * When set, `offset` is ignored.
   */
  banks?: Record<string, Num>;
  /** Bank selected at power-on (default: the first one in `banks`). */
  bank?: string;
  /**
   * Bank name -> addresses that select it when the 6502 writes there, as [first,
   * last] ({"low": ["$9C00", "$9FFF"]}): the GAL of 6502/gal/romswitch.pld. They
   * must be outside the regions. A reset goes back to the switch's bank.
   */
  bankSelect?: Record<string, [Num, Num]>;
  /**
   * For rom: ld65 debug file(s) with the ROM's symbols, for the debugger. A path,
   * or bank name -> path ({"high": "../6502/boot/boot.dbg"}). Relative to the config.
   */
  symbols?: string | Record<string, string>;
  /** Value read from a null or pico region (default $FF). */
  fill?: Num;
  /** For ram: power-up contents, "random" (like real SRAM, the default) or a byte value. */
  init?: 'random' | Num;
  /** For via/acia: mask applied to the address to pick a register (default 15 / 3). */
  registerMask?: Num;
}

/** The JJ6502 Pico console (VGA board), fed one byte at a time from VIA pins. */
export interface VgaConfig {
  /**
   * Name of a "pico" region: the Pico sits on the data bus and takes every
   * byte written to that address range. Use this or `via`.
   */
  region?: string;
  /**
   * The graphics card's video chip (docs/graphics-card/): A0/A1 pick one of four
   * registers, with the console on the first. Needs `region`. Off: every
   * write in the region goes to the console, as on today's board.
   */
  videoChip?: boolean;
  /**
   * The video chip's output (pico6502 jumper): "vga" (640x480, 60 Hz,
   * default) or "tv50" (SCART RGB, 240 lines at 50 Hz). "tv60" is 60 Hz,
   * which the firmware only does when built with TV_60HZ.
   * Changes the frame timing the 6502 sees.
   */
  output?: 'vga' | 'tv50' | 'tv60';
  /** Show the video chip's colours as its 9 colour pins give them (3-3-3). Default true. */
  rgb333?: boolean;
  /** Name of the VIA whose pins feed the Pico (older wiring). Use this or `region`. */
  via?: string;
  /** Port whose output pins carry the character byte. */
  dataPort: PortName;
  /** Port and bit mask of the data-ready strobe. */
  strobePort: PortName;
  strobeMask: Num;
  /** The Pico's memin PIO waits for the strobe high, then latches on the falling edge. */
  edge: 'rising' | 'falling';
  /** Firmware font: 0 Sweet16 (firmware default), 1 ACM, 2 Toshiba, 3 Sperry, 4 Verite. */
  font: number;
  /** Show the firmware's power-on screen: blue background and "Pico Console" banner. */
  bootScreen: boolean;
  /** Firmware cr2crlf: LF also returns to column 0. Off in the shipped firmware. */
  cr2crlf: boolean;
  /** Firmware lf2crlf: CR also moves down a line. Off in the shipped firmware. */
  lf2crlf: boolean;
}

export interface KeyboardConfig {
  via: string;
  /**
   * What reaches the VIA: "scancode" = raw set-2 bytes (make, F0 break, E0),
   * "ascii" = the ATmega328P PS/2-to-ASCII adapter (7-bit ASCII, one strobe per
   * character, no handshake), "ps2" = the keyboard's own two wires: its clock on
   * `interrupt`, its data on the `dataPin` bit of `dataPort`.
   */
  mode: 'scancode' | 'ascii' | 'ps2';
  /** ps2 mode: the port bit the data wire is on, as a mask. */
  dataPin: Num;
  /**
   * ascii mode: the adapter sends capital letters only (Shift and Caps Lock don't matter).
   * A string: only while the ROM switch is on the bank of that name ("low": BASIC).
   */
  upperCase: boolean | string;
  /** Port the keyboard drives with the scancode. */
  dataPort: PortName;
  /** VIA control line pulsed for each scancode byte. */
  interrupt: 'CA1' | 'CB1';
  /** Optional output-enable pin: the keyboard only drives the port while it is asserted. */
  enablePort?: PortName;
  enableMask?: Num;
  enableActiveHigh?: boolean;
  /** Send the real E0 prefix for extended keys (arrows, Home, right Ctrl...). */
  extendedPrefix: boolean;
  /** Gap between scancode bytes once the CPU has acknowledged the last one. */
  byteGapMicros: number;
  /**
   * Pause between characters when text is typed or pasted (Type file…,
   * Ctrl+Shift+V). Keys you press yourself are not delayed.
   */
  typeGapMicros: number;
  /** Give up waiting for an acknowledgement after this long. */
  ackTimeoutMicros: number;
}

/** An SD card bit-banged in SPI mode through VIA port pins. */
export interface SdCardConfig {
  via: string;
  port: PortName;
  /** Pin masks on that port. CS, CLK and MOSI are 6502 outputs; MISO (card DO) is an input. */
  cs: Num;
  clk: Num;
  mosi: Num;
  miso: Num;
  /** Disk image, relative to the config. Missing file = no card inserted. Writes are saved to it. */
  image?: string;
  /** SDHC (block addresses, the default) or SDSC (byte addresses). */
  sdhc: boolean;
  /** ACMD41 calls that answer "busy" before the card is ready (default 1). */
  initPolls: number;
}

export interface SerialConfig {
  acia: string;
  /** Delay between received characters. */
  charGapMicros: number;
}

/** An AY-3-8910 sound chip on VIA pins. BC2 is at +5 V and its clock is the CPU's. */
export interface SoundConfig {
  via: string;
  /** Port wired to DA0-DA7. */
  dataPort: PortName;
  /** Port and pin masks of the two control lines (each with a pull-down resistor). */
  controlPort: PortName;
  bdir: Num;
  bc1: Num;
}

export interface MachineConfig {
  name: string;
  clockHz: number;
  /** Value returned when reading an address no region decodes. */
  unmappedValue?: Num;
  regions: RegionConfig[];
  vga?: VgaConfig;
  keyboard?: KeyboardConfig;
  serial?: SerialConfig;
  sdcard?: SdCardConfig;
  sound?: SoundConfig;
}

export function num(v: Num | undefined, fallback = 0): number {
  if (v === undefined || v === null || v === '') return fallback;
  if (typeof v === 'number') return v;
  const s = v.trim();
  let n: number;
  if (s.startsWith('$')) n = parseInt(s.slice(1), 16);
  else if (s.startsWith('%')) n = parseInt(s.slice(1), 2);
  else if (/^0x/i.test(s)) n = parseInt(s.slice(2), 16);
  else if (/^0b/i.test(s)) n = parseInt(s.slice(2), 2);
  else n = parseInt(s, 10);
  if (Number.isNaN(n)) throw new Error(`Not a number: "${v}"`);
  return n;
}

export const hex4 = (v: number) => v.toString(16).toUpperCase().padStart(4, '0');
export const hex2 = (v: number) => v.toString(16).toUpperCase().padStart(2, '0');

const CONTROL_NAMES: Record<number, string> = { 0x00: 'NUL', 0x08: 'BS', 0x09: 'TAB', 0x0a: 'LF', 0x0d: 'CR', 0x1b: 'ESC' };
/** A byte as ASCII: 'A' in quotes, the name of a common control code, or '' for anything else. */
export const asciiName = (v: number): string =>
  v >= 0x20 && v < 0x7f ? `'${String.fromCharCode(v)}'` : CONTROL_NAMES[v] ?? '';

const VGA_DEFAULTS: Omit<VgaConfig, 'via'> = {
  dataPort: 'A', strobePort: 'B', strobeMask: 1, edge: 'falling',
  font: 0, bootScreen: true, cr2crlf: false, lf2crlf: false,
};
const KEYBOARD_DEFAULTS: Omit<KeyboardConfig, 'via'> = {
  mode: 'scancode', dataPin: 0x01, upperCase: false, dataPort: 'A', interrupt: 'CA1', enableActiveHigh: true, extendedPrefix: true,
  byteGapMicros: 1000, typeGapMicros: 30000, ackTimeoutMicros: 50000,
};
const SERIAL_DEFAULTS: Omit<SerialConfig, 'acia'> = { charGapMicros: 600 };
const SDCARD_DEFAULTS: Omit<SdCardConfig, 'via'> = {
  port: 'A', cs: '%00001000', clk: '%00000100', mosi: '%00100000', miso: '%00010000', sdhc: true, initPolls: 1,
};

const SOUND_DEFAULTS: Omit<SoundConfig, 'via'> = {
  dataPort: 'B', controlPort: 'A', bdir: '%00000010', bc1: '%01000000',
};

export function parseConfig(text: string): MachineConfig {
  const cfg = JSON.parse(text) as MachineConfig;
  if (!Array.isArray(cfg.regions)) throw new Error('config: "regions" must be an array');
  cfg.clockHz = cfg.clockHz || 1_000_000;
  if (cfg.vga) {
    cfg.vga = { ...VGA_DEFAULTS, ...cfg.vga };
    if (!cfg.vga.region === !cfg.vga.via) throw new Error('config: vga needs either "region" (a pico region on the bus) or "via"');
    if (cfg.vga.videoChip && !cfg.vga.region) throw new Error('config: vga "videoChip" needs "region" (the chip sits on the data bus)');
    if (cfg.vga.output !== undefined && !['vga', 'tv50', 'tv60'].includes(cfg.vga.output)) {
      throw new Error(`config: vga "output" must be "vga", "tv50" or "tv60", not "${cfg.vga.output}"`);
    }
  }
  if (cfg.keyboard) {
    cfg.keyboard = { ...KEYBOARD_DEFAULTS, ...cfg.keyboard };
    if (!['scancode', 'ascii', 'ps2'].includes(cfg.keyboard.mode)) throw new Error('config: keyboard "mode" must be "ps2", "ascii" or "scancode"');
  }
  if (cfg.serial) cfg.serial = { ...SERIAL_DEFAULTS, ...cfg.serial };
  if (cfg.sdcard) cfg.sdcard = { ...SDCARD_DEFAULTS, ...cfg.sdcard };
  if (cfg.sound) {
    cfg.sound = { ...SOUND_DEFAULTS, ...cfg.sound };
    if (cfg.sound.dataPort === cfg.sound.controlPort) throw new Error('config: sound "dataPort" uses all 8 pins, so "controlPort" must be the other port');
  }
  for (const r of cfg.regions) {
    const s = num(r.start), e = num(r.end);
    if (s < 0 || e > 0xffff || e < s) throw new Error(`config: bad region ${r.name ?? r.type} ${r.start}-${r.end}`);
    if (r.banks !== undefined) {
      const names = typeof r.banks === 'object' && r.banks ? Object.keys(r.banks) : [];
      if (r.type !== 'rom' || names.length === 0) throw new Error(`config: "banks" on ${r.name ?? r.type} must be a non-empty object on a rom region`);
      if (r.bank !== undefined && !names.includes(r.bank)) throw new Error(`config: bank "${r.bank}" is not one of ${names.join(', ')}`);
    }
    if (r.bankSelect !== undefined) {
      const names = r.banks ? Object.keys(r.banks) : [];
      const all = typeof r.bankSelect === 'object' && r.bankSelect ? Object.entries(r.bankSelect) : [];
      if (all.length === 0) throw new Error(`config: "bankSelect" on ${r.name ?? r.type} must be an object of bank name -> [first, last address]`);
      for (const [bank, range] of all) {
        if (!names.includes(bank)) throw new Error(`config: bankSelect "${bank}" is not one of its banks`);
        if (!Array.isArray(range) || range.length !== 2 || num(range[0]) > num(range[1])) throw new Error(`config: bankSelect "${bank}" must be [first, last address]`);
        if (cfg.regions.some(o => num(o.start) <= num(range[1]) && num(o.end) >= num(range[0]))) throw new Error(`config: bankSelect "${bank}" overlaps a region`);
      }
    }
    if (r.symbols !== undefined && typeof r.symbols !== 'string' && (typeof r.symbols !== 'object' || !r.symbols))
      throw new Error(`config: "symbols" on ${r.name ?? r.type} must be a path or an object of bank name -> path`);
  }
  return cfg;
}
