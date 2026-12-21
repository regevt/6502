# B. Graphics card reference

Multi-byte values in video memory are little-endian. `ADDR` takes bank,
high, low.

## Ports

| Address | Name | Write |
| --- | --- | --- |
| `$8800` | CONSOLE | Console byte |
| `$8801` | ADDR | `addr = ((addr << 8) OR v) AND $1FFFF` |
| `$8802` | DATA | `vram[addr] = v`, `addr = addr + 1` |
| `$8803` | IRQ_ACK | `pending = pending AND NOT v` |

Write-only. Repeated through `$8BFF`.

## Video memory

| Address | Size | Contents |
| --- | --- | --- |
| `$00000` | 124 KB | Video RAM |
| `$1F000` | 512 | Palette: entry *n* at `+2n`: `G<<4 \| B`, `R` |
| `$1F200` | 512 | Sprites: sprite *n* at `+8n` |
| `$1F400` | 64 | Control registers |

## Control registers (`$1F400` +)

| Offset | Name | Bits |
| --- | --- | --- |
| `$00` | MODE | 0 console 640×480 · 1 layers 320×240 |
| `$01` | BACKDROP | Palette entry |
| `$02` | IRQ_ENABLE | b0 vblank · b1 raster |
| `$03` | RASTER_LINE | 0–239 |
| `$04` | COPPER_CTRL | b0 on |
| `$05` | COPPER_ADDR | 3 bytes, low first |
| `$08` | SPRITE_CTRL | b0 on |
| `$10` | LAYER0 | 12 bytes |
| `$20` | LAYER1 | 12 bytes |

## Layer registers (`$1F410`, `$1F420` +)

| Offset | Name | Bits |
| --- | --- | --- |
| +0 | CONFIG | b0 on · b1–2 type (0 tile4, 1 tile8, 2 bitmap8, 3 bitmap4) · b4–5 map width · b6–7 map height (0 = 32, 1 = 64, 2 = 128, 3 = 256) |
| +1 | MAP_ADDR | 3 bytes |
| +4 | TILE_ADDR | 3 bytes: tiles or bitmap |
| +7 | HSCROLL | 2 bytes |
| +9 | VSCROLL | 2 bytes |
| +11 | BITMAP_BANK | 0–15 |

## Map entry (2 bytes)

| Bits | |
| --- | --- |
| 0–9 | Tile number |
| 10 | Horizontal flip |
| 11 | Vertical flip |
| 12–15 | Palette bank (4bpp) |

Address: `MAP_ADDR + (row × width + column) × 2`.

## Pixel formats

| Format | Layout |
| --- | --- |
| 4bpp tile | 32 bytes: 8 rows of 4 bytes; low nibble = left pixel |
| 8bpp tile | 64 bytes: 8 rows of 8 bytes |
| 4bpp sprite pattern | Rows of width ÷ 2 bytes |
| 8bpp sprite pattern | Rows of width bytes |
| 8bpp bitmap | 240 rows of 320 bytes |
| 4bpp bitmap | 240 rows of 160 bytes; low nibble = left pixel |

Pixel 0 is transparent. 4bpp colour = bank × 16 + pixel.

## Sprite (8 bytes at `$1F200 + 8n`)

| Offset | Name | Bits |
| --- | --- | --- |
| +0 | X | Signed 16-bit |
| +2 | Y | Signed 16-bit |
| +4 | PATTERN | Address ÷ 32, 16-bit |
| +6 | ATTR | b0–1 width · b2–3 height (8, 16, 32, 64) · b4 h-flip · b5 v-flip · b6–7 depth (0 off, 1 behind layer 0, 2 between, 3 front) |
| +7 | OPTS | b0 8bpp · b4–7 bank |

Lower number in front. 32 per line.

## Copper entry (4 bytes)

`line, offset low, offset high, value`: writes `value` to `$1F000 + offset`.
Line 255 ends the list. Sorted by line.

## Drawing order (mode 1)

Backdrop → depth 1 sprites → layer 0 → depth 2 sprites → layer 1 → depth 3
sprites.

## Timing (1.8432 MHz)

| Cycles | VGA | TV |
| --- | --- | --- |
| Logical line | 117 | 118 |
| Frame | 30,750 | 36,800 |
| Vertical blank | 2,640 | 8,490 |

Vblank interrupt after logical line 239. Raster interrupt at the start of
line `RASTER_LINE`. /IRQ is low while `pending AND IRQ_ENABLE` ≠ 0.

## Power-on palette

0–15 console colours · 16–231 cube `16 + 36r + 6g + b`, levels
`0, 6, 8, A, D, F` · 232–255 greys.

## Macros and names

The macros (`VADDR`, `VPUT`, `VPUT16`, `SETPAL`, `RGB`, `COPPER`, `ROW8`) and
names used in the examples are listed in
[Appendix L](l-macros.md).
