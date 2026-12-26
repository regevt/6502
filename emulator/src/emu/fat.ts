// FAT16 and FAT32 on a disk image in memory: list, read, add and delete files
// and folders, as a PC would when the card is in its reader. Used by the
// emulator's SD card tab. Works on an image with no partition table (as
// mkfs.fat makes) or with an MBR whose first FAT16 or FAT32 partition is used.
//
// FAT16 and FAT32 differ in three places here: FAT entries are 2 or 4 bytes;
// the FAT16 root folder is a fixed area after the FATs (cluster number 0 here,
// as ".." entries call it) while the FAT32 one is a cluster chain; and the
// boot sector fields after offset 36 differ. FAT12 is not supported.
//
// New names are written as 8.3 names only (no long-file-name entries), which
// is what a simple 6502 directory reader expects. Long names already on the
// card are shown.

const SECTOR = 512;
const ATTR_DIR = 0x10;
const ATTR_VOLUME = 0x08;
const ATTR_LFN = 0x0f;

export interface FatEntry {
  /** Long name when the card has one, else the 8.3 name ("HELLO.TXT"). */
  name: string;
  /** The 8.3 name as stored, e.g. "HELLO.TXT". */
  shortName: string;
  isDir: boolean;
  size: number;
  firstCluster: number;
  modified: Date | null;
  /** Byte offsets in the image of this entry and of its long-name entries. */
  slots: number[];
}

export class Fat {
  /** 16 or 32. */
  readonly type: 16 | 32;
  /** Sectors (relative to the image start) changed since the last takeDirty(). */
  private dirty = new Set<number>();
  readonly partStart: number;      // first sector of the file system
  readonly sectorsPerCluster: number;
  readonly fatStart: number;       // absolute sector of FAT #1
  readonly fatSectors: number;
  readonly fatCount: number;
  readonly dataStart: number;      // absolute sector of cluster 2
  readonly clusterCount: number;
  /** The root folder: its first cluster (FAT32), or 0 for the fixed FAT16 root area. */
  readonly rootCluster: number;
  private readonly rootStart: number;   // FAT16: absolute sector of the root area
  private readonly rootSectors: number; // FAT16: its length
  private readonly eoc: number;         // FAT values from here up end a chain
  readonly fsInfoSector: number;   // absolute, 0 when none
  readonly label: string;

  constructor(private readonly img: Uint8Array) {
    if (img.length < SECTOR) throw new Error('The image is too small to hold a file system.');
    const u8 = (o: number) => img[o];
    const u16 = (o: number) => img[o] | (img[o + 1] << 8);
    const u32 = (o: number) => (img[o] | (img[o + 1] << 8) | (img[o + 2] << 16) | (img[o + 3] << 24)) >>> 0;

    // A boot sector starts with a jump (EB xx 90 or E9); otherwise read the MBR.
    let start = 0;
    if (!(u8(0) === 0xeb || u8(0) === 0xe9)) {
      if (u16(510) !== 0xaa55) throw new Error('No FAT file system and no partition table found (block 0 has no boot signature).');
      for (let i = 0; i < 4; i++) {
        const e = 0x1be + i * 16;
        // $04, $06, $0E: FAT16; $0B, $0C: FAT32
        if ([0x04, 0x06, 0x0e, 0x0b, 0x0c].includes(u8(e + 4))) { start = u32(e + 8); break; }
      }
      if (!start) throw new Error('The partition table has no FAT16 or FAT32 partition.');
    }
    const b = start * SECTOR;
    if (b + SECTOR > img.length) throw new Error('The partition starts past the end of the image.');
    if (u16(b + 11) !== SECTOR) throw new Error(`Only 512-byte sectors are supported (this one has ${u16(b + 11)}).`);
    this.partStart = start;
    this.sectorsPerCluster = u8(b + 13);
    const reserved = u16(b + 14);
    this.fatCount = u8(b + 16);
    const rootEntries = u16(b + 17);              // 0 on FAT32
    const total = u16(b + 19) || u32(b + 32);
    this.fatSectors = u16(b + 22) || u32(b + 36); // FAT16 field, else the FAT32 one
    this.fatStart = start + reserved;
    this.rootStart = this.fatStart + this.fatCount * this.fatSectors;
    this.rootSectors = Math.ceil(rootEntries * 32 / SECTOR);
    this.dataStart = this.rootStart + this.rootSectors;
    if (!this.sectorsPerCluster || !this.fatSectors || !this.fatCount)
      throw new Error('The boot sector does not make sense.');
    this.clusterCount = Math.floor((total - (this.dataStart - start)) / this.sectorsPerCluster);
    // FAT32 layout: no fixed root area and no 16-bit FAT size. (The spec decides by
    // cluster count, but mkfs.fat -F 32 on a small image makes a FAT32 with
    // fewer clusters than that, which Linux reads by its layout, as here.)
    const fat32Layout = rootEntries === 0 && u16(b + 22) === 0;
    if (!fat32Layout && this.clusterCount < 4085) throw new Error('This is FAT12, which is not supported (FAT16 and FAT32 are).');
    this.type = fat32Layout ? 32 : 16;
    if (this.type === 16) {
      if (!rootEntries) throw new Error('The FAT16 boot sector has no root folder.');
      this.rootCluster = 0;
      this.fsInfoSector = 0;
      this.eoc = 0xfff8;
      this.label = String.fromCharCode(...img.subarray(b + 43, b + 54)).trim();
    } else {
      this.rootCluster = u32(b + 44);
      const fsInfo = u16(b + 48);
      this.fsInfoSector = fsInfo && fsInfo !== 0xffff ? start + fsInfo : 0;
      this.eoc = 0x0ffffff8;
      this.label = String.fromCharCode(...img.subarray(b + 71, b + 82)).trim();
    }
    if ((this.dataStart + this.clusterCount * this.sectorsPerCluster) * SECTOR > img.length)
      throw new Error('The file system is bigger than the image.');
  }

  // ---------------------------------------------------------------- low level

  get clusterBytes(): number { return this.sectorsPerCluster * SECTOR; }
  private clusterOffset(c: number): number { return (this.dataStart + (c - 2) * this.sectorsPerCluster) * SECTOR; }
  private touch(offset: number, length: number): void {
    for (let s = Math.floor(offset / SECTOR); s <= Math.floor((offset + length - 1) / SECTOR); s++) this.dirty.add(s);
  }

  fat(c: number): number {
    const img = this.img;
    if (this.type === 16) { const o = this.fatStart * SECTOR + c * 2; return img[o] | (img[o + 1] << 8); }
    const o = this.fatStart * SECTOR + c * 4;
    return ((img[o] | (img[o + 1] << 8) | (img[o + 2] << 16) | (img[o + 3] << 24)) >>> 0) & 0x0fffffff;
  }
  private setFat(c: number, value: number): void {
    for (let f = 0; f < this.fatCount; f++) {
      if (this.type === 16) {
        const o = (this.fatStart + f * this.fatSectors) * SECTOR + c * 2;
        this.img[o] = value & 0xff;
        this.img[o + 1] = (value >>> 8) & 0xff;
        this.touch(o, 2);
        continue;
      }
      const o = (this.fatStart + f * this.fatSectors) * SECTOR + c * 4;
      const keep = this.img[o + 3] & 0xf0; // the top 4 bits are reserved
      this.img[o] = value & 0xff;
      this.img[o + 1] = (value >>> 8) & 0xff;
      this.img[o + 2] = (value >>> 16) & 0xff;
      this.img[o + 3] = keep | ((value >>> 24) & 0x0f);
      this.touch(o, 4);
    }
  }

  /** The clusters of a chain, in order. */
  chain(first: number): number[] {
    const out: number[] = [];
    let c = first;
    while (c >= 2 && c < this.eoc && c < this.clusterCount + 2) {
      if (out.length > this.clusterCount) throw new Error('A cluster chain loops.');
      out.push(c);
      c = this.fat(c);
    }
    return out;
  }

  private freeClusters = (): number => {
    let n = 0;
    for (let c = 2; c < this.clusterCount + 2; c++) if (this.fat(c) === 0) n++;
    return n;
  };

  /** Bytes free on the card. */
  freeBytes(): number { return this.freeClusters() * this.clusterBytes; }

  /** Take `count` free clusters, link them, zero them; returns them in order. */
  private allocate(count: number): number[] {
    const got: number[] = [];
    for (let c = 2; c < this.clusterCount + 2 && got.length < count; c++) if (this.fat(c) === 0) got.push(c);
    if (got.length < count) throw new Error('The card is full.');
    const end = this.type === 16 ? 0xffff : 0x0fffffff;
    got.forEach((c, i) => this.setFat(c, i + 1 < got.length ? got[i + 1] : end));
    for (const c of got) { this.img.fill(0, this.clusterOffset(c), this.clusterOffset(c) + this.clusterBytes); this.touch(this.clusterOffset(c), this.clusterBytes); }
    this.fsInfoUnknown();
    return got;
  }
  private freeChain(first: number): void {
    for (const c of this.chain(first)) this.setFat(c, 0);
    this.fsInfoUnknown();
  }
  /** FSInfo: the free cluster count, and the next-free hint set to "unknown". */
  private fsInfoUnknown(): void {
    if (!this.fsInfoSector) return;
    const o = this.fsInfoSector * SECTOR;
    if (this.img[o] !== 0x52 || this.img[o + 1] !== 0x52) return; // "RRaA"
    const free = this.freeClusters();
    for (let i = 0; i < 4; i++) this.img[o + 488 + i] = (free >>> (8 * i)) & 0xff;
    this.img.fill(0xff, o + 492, o + 496);
    this.touch(o + 488, 8);
  }

  // ---------------------------------------------------------------- directories

  /** Byte offsets of every 32-byte slot of a directory. */
  private dirSlots(dirCluster: number): number[] {
    const slots: number[] = [];
    if (dirCluster === 0) { // the fixed FAT16 root area
      for (let o = this.rootStart * SECTOR; o < (this.rootStart + this.rootSectors) * SECTOR; o += 32) slots.push(o);
      return slots;
    }
    for (const c of this.chain(dirCluster)) {
      const base = this.clusterOffset(c);
      for (let i = 0; i < this.clusterBytes; i += 32) slots.push(base + i);
    }
    return slots;
  }

  /** The entries of a directory ("." and ".." and the volume label left out). */
  list(dirCluster: number = this.rootCluster): FatEntry[] {
    const img = this.img;
    const out: FatEntry[] = [];
    let lfn: { parts: string[]; slots: number[] } = { parts: [], slots: [] };
    for (const o of this.dirSlots(dirCluster)) {
      const first = img[o];
      if (first === 0x00) break;
      if (first === 0xe5) { lfn = { parts: [], slots: [] }; continue; }
      const attr = img[o + 11];
      if (attr === ATTR_LFN) {
        const chars = [1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30].map(k => img[o + k] | (img[o + k + 1] << 8));
        let s = '';
        for (const ch of chars) { if (ch === 0 || ch === 0xffff) break; s += String.fromCharCode(ch); }
        lfn.parts.unshift(s); // stored last part first
        lfn.slots.push(o);
        continue;
      }
      if (attr & ATTR_VOLUME) { lfn = { parts: [], slots: [] }; continue; }
      const base = String.fromCharCode(...img.subarray(o, o + 8)).trimEnd();
      const ext = String.fromCharCode(...img.subarray(o + 8, o + 11)).trimEnd();
      const shortName = (base.replace(/^\x05/, '\xe5') + (ext ? '.' + ext : ''));
      if (shortName === '.' || shortName === '..') { lfn = { parts: [], slots: [] }; continue; }
      const date = img[o + 24] | (img[o + 25] << 8), time = img[o + 22] | (img[o + 23] << 8);
      // Byte 12 bits 3 and 4: show the 8.3 base / extension in lower case (Windows NT and Linux set these).
      const nt = img[o + 12];
      const shown = (nt & 0x08 ? base.toLowerCase() : base) + (ext ? '.' + (nt & 0x10 ? ext.toLowerCase() : ext) : '');
      out.push({
        name: lfn.parts.length ? lfn.parts.join('') : shown,
        shortName,
        isDir: (attr & ATTR_DIR) !== 0,
        size: (img[o + 28] | (img[o + 29] << 8) | (img[o + 30] << 16) | (img[o + 31] << 24)) >>> 0,
        firstCluster: ((img[o + 20] | (img[o + 21] << 8)) << 16 | (img[o + 26] | (img[o + 27] << 8))) >>> 0,
        modified: date ? new Date(1980 + (date >> 9), ((date >> 5) & 15) - 1, date & 31, time >> 11, (time >> 5) & 63, (time & 31) * 2) : null,
        slots: [...lfn.slots, o],
      });
      lfn = { parts: [], slots: [] };
    }
    return out.sort((a, b) => (a.isDir === b.isDir ? a.name.localeCompare(b.name) : a.isDir ? -1 : 1));
  }

  /** A free slot in a directory, growing it by a cluster when it is full. */
  private freeSlot(dirCluster: number): number {
    const slots = this.dirSlots(dirCluster);
    for (let i = 0; i < slots.length; i++) {
      const first = this.img[slots[i]];
      if (first === 0xe5) return slots[i];
      if (first === 0x00) return slots[i]; // end of the list: the slots after it are free too
    }
    if (dirCluster === 0) throw new Error(`The root folder is full (a FAT16 root holds ${this.rootSectors * 16} entries). Use a folder.`);
    const chain = this.chain(dirCluster);
    const [c] = this.allocate(1);
    this.setFat(chain[chain.length - 1], c);
    return this.clusterOffset(c);
  }

  private writeEntry(o: number, name83: Uint8Array, attr: number, cluster: number, size: number, when: Date): void {
    const img = this.img;
    img.fill(0, o, o + 32);
    img.set(name83, o);
    img[o + 11] = attr;
    const time = (when.getHours() << 11) | (when.getMinutes() << 5) | Math.floor(when.getSeconds() / 2);
    const date = (Math.max(0, when.getFullYear() - 1980) << 9) | ((when.getMonth() + 1) << 5) | when.getDate();
    for (const at of [14, 22]) { img[o + at] = time & 0xff; img[o + at + 1] = time >> 8; } // created, written
    for (const at of [16, 18, 24]) { img[o + at] = date & 0xff; img[o + at + 1] = date >> 8; } // created, accessed, written
    img[o + 20] = (cluster >>> 16) & 0xff; img[o + 21] = (cluster >>> 24) & 0xff;
    img[o + 26] = cluster & 0xff; img[o + 27] = (cluster >>> 8) & 0xff;
    img[o + 28] = size & 0xff; img[o + 29] = (size >>> 8) & 0xff; img[o + 30] = (size >>> 16) & 0xff; img[o + 31] = (size >>> 24) & 0xff;
    this.touch(o, 32);
  }

  /** An 8.3 name for `name` that is not used in the directory yet ("HELLO.TXT", "LONGFI~1.TXT"). */
  shortNameFor(dirCluster: number, name: string): string {
    const clean = (s: string) => s.toUpperCase().replace(/[^A-Z0-9!#$%&'()\-@^_`{}~]/g, '_');
    const dot = name.lastIndexOf('.');
    const rawBase = dot > 0 ? name.slice(0, dot) : name;
    const rawExt = dot > 0 ? name.slice(dot + 1) : '';
    const base = clean(rawBase.replace(/[ .]/g, '')) || '_';
    const ext = clean(rawExt.replace(/[ .]/g, '')).slice(0, 3);
    const used = new Set(this.list(dirCluster).map(e => e.shortName));
    // Fits as is (any case: "hello.txt" is stored as HELLO.TXT, as Windows does).
    const fits = base.length <= 8 && rawExt.length <= 3 &&
      clean(rawBase) === rawBase.toUpperCase() && clean(rawExt) === rawExt.toUpperCase();
    const join = (b: string) => b + (ext ? '.' + ext : '');
    if (fits && !used.has(join(base))) return join(base);
    for (let n = 1; n < 1000000; n++) {
      const tail = '~' + n;
      const candidate = join(base.slice(0, 8 - tail.length) + tail);
      if (!used.has(candidate)) return candidate;
    }
    throw new Error('No free short name.');
  }

  private static pack83(shortName: string): Uint8Array {
    const [b, e = ''] = shortName.split('.');
    const out = new Uint8Array(11).fill(0x20);
    for (let i = 0; i < b.length; i++) out[i] = b.charCodeAt(i);
    for (let i = 0; i < e.length; i++) out[8 + i] = e.charCodeAt(i);
    if (out[0] === 0xe5) out[0] = 0x05;
    return out;
  }

  // ---------------------------------------------------------------- files

  readFile(e: FatEntry): Uint8Array {
    const out = new Uint8Array(e.size);
    let pos = 0;
    for (const c of this.chain(e.firstCluster)) {
      if (pos >= e.size) break;
      const n = Math.min(this.clusterBytes, e.size - pos);
      out.set(this.img.subarray(this.clusterOffset(c), this.clusterOffset(c) + n), pos);
      pos += n;
    }
    if (pos < e.size) throw new Error(`${e.name}: the file is shorter on the card than its size says.`);
    return out;
  }

  /** Add a file, replacing one with the same 8.3 name. Returns the 8.3 name used. */
  writeFile(dirCluster: number, name: string, data: Uint8Array, when = new Date()): string {
    const existing = this.find(dirCluster, name);
    if (existing?.isDir) throw new Error(`${name} is a folder.`);
    const needed = Math.ceil(data.length / this.clusterBytes);
    const free = this.freeClusters() + (existing ? this.chain(existing.firstCluster).length : 0);
    if (needed > free) throw new Error(`Not enough room for ${name} (${data.length} bytes, ${free * this.clusterBytes} free).`);
    if (existing) this.remove(existing);
    const shortName = existing?.shortName ?? this.shortNameFor(dirCluster, name);
    const clusters = needed ? this.allocate(needed) : [];
    clusters.forEach((c, i) => {
      const part = data.subarray(i * this.clusterBytes, (i + 1) * this.clusterBytes);
      this.img.set(part, this.clusterOffset(c));
    });
    const slot = this.freeSlot(dirCluster);
    this.writeEntry(slot, Fat.pack83(shortName), 0x20, clusters[0] ?? 0, data.length, when);
    return shortName;
  }

  /** Make a folder. Returns its 8.3 name. */
  mkdir(dirCluster: number, name: string, when = new Date()): string {
    if (this.find(dirCluster, name)) throw new Error(`${name} already exists.`);
    const shortName = this.shortNameFor(dirCluster, name);
    const [c] = this.allocate(1);
    const o = this.clusterOffset(c);
    const dot = new Uint8Array(11).fill(0x20); dot[0] = 0x2e;
    const dotdot = new Uint8Array(11).fill(0x20); dotdot[0] = dotdot[1] = 0x2e;
    this.writeEntry(o, dot, ATTR_DIR, c, 0, when);
    this.writeEntry(o + 32, dotdot, ATTR_DIR, dirCluster === this.rootCluster ? 0 : dirCluster, 0, when); // root = 0 on both types
    const slot = this.freeSlot(dirCluster);
    this.writeEntry(slot, Fat.pack83(shortName), ATTR_DIR, c, 0, when);
    return shortName;
  }

  /** Delete a file, or a folder with everything in it. */
  remove(e: FatEntry): void {
    // (a folder entry with cluster 0 would be the root: never recurse into that)
    if (e.isDir && e.firstCluster >= 2) for (const child of this.list(e.firstCluster)) this.remove(child);
    if (e.firstCluster >= 2) this.freeChain(e.firstCluster);
    for (const o of e.slots) { this.img[o] = 0xe5; this.touch(o, 1); }
  }

  /** The entry called `name` (long or 8.3 name, any case), if there is one. */
  find(dirCluster: number, name: string): FatEntry | undefined {
    const n = name.toUpperCase();
    return this.list(dirCluster).find(e => e.name.toUpperCase() === n || e.shortName === n);
  }

  /** Changed sectors as runs of [byteOffset, bytes], and forget them. */
  takeDirty(): [number, Uint8Array][] {
    const sectors = [...this.dirty].sort((a, b) => a - b);
    this.dirty.clear();
    const runs: [number, Uint8Array][] = [];
    for (let i = 0; i < sectors.length;) {
      let j = i;
      while (j + 1 < sectors.length && sectors[j + 1] === sectors[j] + 1) j++;
      const off = sectors[i] * SECTOR;
      runs.push([off, this.img.slice(off, (sectors[j] + 1) * SECTOR)]);
      i = j + 1;
    }
    return runs;
  }
}
