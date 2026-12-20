# Pico video chip (JJ6502 console + new graphics)

Design for extending the JJ6502 Pico 2 VGA console with tile layers, sprites,
a 4096-colour palette and a copper list. The emulator implements this
(`emulator/src/emu/videochip.ts`), and so does the Pico firmware
(`graphics-card/`), which runs on the real card.

## Hardware (planned)

See [graphics-card/01-hardware.md](graphics-card/01-hardware.md) for the full
wiring (firmware: `graphics-card/`).

| Pico 2 GPIO | Signal | Level shifted |
| --- | --- | --- |
| 0–7 | D0–D7 | yes |
| 8 | Write strobe, data ready (/IO2 low · R/W low) | yes |
| 9, 10 | A0, A1 | yes |
| 11–19 | Colour 3-3-3 (B0–2, G0–2, R0–2) → Waveshare VGA PS2 Board's resistors → VGA or SCART RGB | no |
| 20, 21 | HSYNC (composite sync on a TV), VSYNC | no |
| 22 | Jumper: open = VGA, ground = 50 Hz TV | no |
| 26 | IRQ, low = interrupt → 6502 /IRQ (open drain) | yes (BSS138 channel) |

The 6502 only ever writes. Reads of $8800–$8BFF return $FF.

## 6502 registers ($8800–$8803, mirrored through $8BFF)

| Address | Name | Write |
| --- | --- | --- |
| $8800 | `CONSOLE` | A byte for the text console (ASCII + escape codes), exactly as before |
| $8801 | `ADDR` | Shifts into the 17-bit video address: `addr = (addr << 8 \| value) & $1FFFF`. Write three bytes: bank (0/1), high, low |
| $8802 | `DATA` | Stores at `addr`, then `addr += 1` |
| $8803 | `IRQ_ACK` | Clears the pending interrupt bits that are set in the value |

## Video address space (128 KB)

| Range | Contents |
| --- | --- |
| $00000–$1EFFF | Video RAM: tiles, maps, bitmaps, sprite patterns, copper list (120 KB) |
| $1F000–$1F1FF | Palette: 256 entries × 2 bytes, little-endian `$0RGB` (first byte `G<<4 \| B`, second byte `R`) |
| $1F200–$1F3FF | Sprite table: 64 sprites × 8 bytes |
| $1F400–$1F43F | Control registers |

Everything is plain memory: the chip reads it while drawing each line, so a
write takes effect on the next line drawn.

### Control registers ($1F400 + offset)

| Offset | Name | Meaning |
| --- | --- | --- |
| $00 | `MODE` | 0 = console (640×480, palette entries 0–15). 1 = 320×240 layers + sprites (each pixel shown 2×2) |
| $01 | `BACKDROP` | Palette index shown where every layer and sprite is transparent |
| $02 | `IRQ_ENABLE` | bit 0 = vertical blank, bit 1 = raster line |
| $03 | `RASTER_LINE` | Line (0–239) whose start raises the raster interrupt |
| $04 | `COPPER_CTRL` | bit 0 = run the copper list every frame |
| $05–$07 | `COPPER_ADDR` | Address of the copper list (low, middle, high) |
| $08 | `SPRITE_CTRL` | bit 0 = sprites on |
| $10–$1B | Layer 0 | See below |
| $20–$2B | Layer 1 | Drawn over layer 0 |

Each layer (offsets from $10 or $20):

| Offset | Name | Meaning |
| --- | --- | --- |
| +0 | `CONFIG` | bit 0 enable; bits 1–2 type: 0 tiles 4bpp, 1 tiles 8bpp, 2 bitmap 8bpp, 3 bitmap 4bpp; bits 4–5 map width (32 / 64 / 128 / 256 tiles); bits 6–7 map height (same) |
| +1..+3 | `MAP_ADDR` | Tile map address (low, middle, high) |
| +4..+6 | `TILE_ADDR` | Tile graphics address, or bitmap address |
| +7..+8 | `HSCROLL` | Horizontal scroll in pixels (16-bit) |
| +9..+10 | `VSCROLL` | Vertical scroll in pixels (16-bit) |
| +11 | `BITMAP_BANK` | 4bpp bitmaps: palette bank (0–15) |

**Tiles** are 8×8. A 4bpp tile is 32 bytes (two pixels per byte, low nibble =
left pixel); an 8bpp tile is 64 bytes. Pixel value 0 is transparent.

**Map entries** are 2 bytes, little-endian, GBA style: bits 0–9 tile number,
bit 10 horizontal flip, bit 11 vertical flip, bits 12–15 palette bank (4bpp
tiles use colour `bank × 16 + pixel`). Maps wrap at their width and height.

**Bitmaps** are 320×240: 320 bytes per line at 8bpp, 160 at 4bpp (low nibble =
left pixel). They wrap when scrolled. Value 0 is transparent.

### Sprites ($1F200 + 8 × n)

| Offset | Meaning |
| --- | --- |
| +0..+1 | X, signed 16-bit (may be negative) |
| +2..+3 | Y, signed 16-bit |
| +4..+5 | Pattern address ÷ 32 |
| +6 | bits 0–1 width (8 / 16 / 32 / 64), bits 2–3 height (same), bit 4 horizontal flip, bit 5 vertical flip, bits 6–7 depth: 0 off, 1 behind layer 0, 2 between the layers, 3 in front |
| +7 | bit 0: 8bpp pattern; bits 4–7: palette bank for 4bpp |

Patterns are stored row by row in the same format as tiles (4bpp rows are
`width ÷ 2` bytes). Pixel 0 is transparent. A lower sprite number is drawn on
top of a higher one. At most 32 sprites are shown on one line; the lowest
numbers win.

### Copper list

A list of 4-byte entries: `line, offset low, offset high, value`. At the start
of each line (0–239) the chip carries out, in order, every entry whose line has
been reached: it writes `value` to `$1F000 + offset` (offset $000–$FFF:
palette, sprites, control registers). Line 255 ends the list. Keep it sorted by
line. With it, the palette, scroll registers or sprites can change part-way
down the screen with no CPU work: sky gradients, split screens, wavy text.

## Timing and interrupts

A frame is 525 lines of 31.78 µs (VGA 640×480 at 59.94 Hz), so about 30,750
6502 cycles at 1.8432 MHz. Line *n* of the 240 visible lines starts at VGA line
2*n*. The vertical-blank interrupt is raised when VGA line 480 starts, after
the last visible line.

On a TV (jumper on GPIO 22) a frame is 312 lines of 64 µs at 50 Hz: about
36,800 cycles. Line *n* is TV line *n*, and
vertical blank starts at TV line 240.

`/IRQ` is held low while `pending & IRQ_ENABLE` is non-zero. Clear it by
writing the bit to `IRQ_ACK`. As the 6502 can't read which source fired,
enable one source at a time, or keep track yourself.

The boot ROM's IRQ handler only knows the keyboard. A program that uses these
interrupts can either take over the vector, or (as `6502/programs/video_test.s`
does) run with interrupts disabled (`SEI`) and wait with `WAI`, which the
65C02 ends on any /IRQ without jumping to the handler.
