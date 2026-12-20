# 13. Reference card

[← Emulator and tools](12-emulator-and-tools.md) · [Contents](README.md) · [Next: Limits and troubleshooting →](14-limits-and-troubleshooting.md)

Everything on one page. All multi-byte values in video memory are
little-endian (low byte first). The `ADDR` register takes bank, high, low.

## 6502 registers

| Address | Name | Write |
| --- | --- | --- |
| `$8800` | CONSOLE | console byte |
| `$8801` | ADDR | `addr = (addr << 8 \| v) & $1FFFF`: write bank, high, low |
| `$8802` | DATA | `vram[addr] = v; addr += 1` |
| `$8803` | IRQ_ACK | `pending &= ~v` |

Reads: nothing (write-only). Mirrored through `$8BFF`.

## Video memory map

| Address | Size | Contents |
| --- | --- | --- |
| `$00000` | 120 KB | free: tiles, maps, bitmaps, patterns, copper lists |
| `$1F000` | 512 | palette: entry *n* at `+2n`: `G<<4 \| B`, `R` |
| `$1F200` | 512 | sprites: sprite *n* at `+8n` |
| `$1F400` | 64 | control registers |

## Control registers (`$1F400` +)

| Off | Name | Bits |
| --- | --- | --- |
| `$00` | MODE | 0 console 640×480 · 1 layers 320×240 |
| `$01` | BACKDROP | palette index |
| `$02` | IRQ_ENABLE | b0 vblank · b1 raster |
| `$03` | RASTER_LINE | 0–239 |
| `$04` | COPPER_CTRL | b0 on |
| `$05` | COPPER_ADDR | 3 bytes, low first |
| `$08` | SPRITE_CTRL | b0 on |
| `$10` | LAYER0 | 12 bytes, below |
| `$20` | LAYER1 | 12 bytes, below |

## Layer registers (`$1F410` / `$1F420` +)

| Off | Name | Bits |
| --- | --- | --- |
| +0 | CONFIG | b0 on · b1–2 type (0 tile4, 1 tile8, 2 bitmap8, 3 bitmap4) · b4–5 map W · b6–7 map H (0=32, 1=64, 2=128, 3=256) |
| +1 | MAP_ADDR | 3 bytes |
| +4 | TILE_ADDR | 3 bytes (tiles or bitmap) |
| +7 | HSCROLL | 2 bytes |
| +9 | VSCROLL | 2 bytes |
| +11 | BITMAP_BANK | 0–15 (4bpp bitmap) |

## Map entry (2 bytes)

| Bits | |
| --- | --- |
| 0–9 | tile number |
| 10 | h-flip |
| 11 | v-flip |
| 12–15 | palette bank (4bpp) |

Address: `MAP_ADDR + (row × width + column) × 2`.

## Tile / pattern / bitmap pixels

| Format | Layout |
| --- | --- |
| 4bpp tile | 32 bytes: 8 rows × 4 bytes; low nibble = left pixel |
| 8bpp tile | 64 bytes: 8 rows × 8 bytes |
| 4bpp sprite pattern | rows of width/2 bytes |
| 8bpp sprite pattern | rows of width bytes |
| 8bpp bitmap | 320 × 240 bytes |
| 4bpp bitmap | 160 × 240 bytes; low nibble = left pixel |

Pixel 0 = transparent. 4bpp colour = bank × 16 + pixel.

## Sprite (8 bytes at `$1F200 + 8n`)

| Off | | |
| --- | --- | --- |
| +0 | X | signed 16 |
| +2 | Y | signed 16 |
| +4 | PATTERN | address ÷ 32, 16-bit |
| +6 | ATTR | b0–1 W · b2–3 H (8/16/32/64) · b4 h-flip · b5 v-flip · b6–7 depth (0 off, 1 behind L0, 2 between, 3 front) |
| +7 | OPTS | b0 8bpp · b4–7 bank |

Lower number on top. Max 32 per line.

## Copper entry (4 bytes)

`line, offset low, offset high, value` → `$1F000 + offset = value`.
Line 255 = end. Sorted by line.

## Drawing order (mode 1)

backdrop → sprites depth 1 → layer 0 → sprites depth 2 → layer 1 → sprites depth 3

## Timing (1.8432 MHz 6502)

| Cycles | VGA | TV (50 Hz) |
| --- | --- | --- |
| Logical line | 117 | 118 |
| Frame | 30,750 | 36,800 |
| Vertical blank | ~2,640 | ~8,490 |

Vblank interrupt: after logical line 239 (VGA line 480, TV line 240). Raster: when logical line `RASTER_LINE`
starts. /IRQ low while `pending & IRQ_ENABLE`.

## Default palette

0–15 console colours · 16–231 cube `16 + 36r + 6g + b` (levels 0,6,8,A,D,F) ·
232–255 greys.

## Power-on state

Console mode, all registers 0, sprites off, copper off, no interrupts,
video memory 0 except the palette.

## `video.inc`

The include file [`examples/video.inc`](examples/video.inc) has names for
all of the above, plus these macros:

| Macro | Does |
| --- | --- |
| `VADDR addr` | set the video address to a constant |
| `VPUT v` | write a constant byte |
| `VPUT16 v` | write a constant 16-bit value, low byte first |
| `SETPAL n, $0RGB` | set palette entry *n* |
| `RGB $0RGB` | 2 bytes of palette data |
| `COPPER line, offset, value` | 4 bytes of copper list |
| `ROW8 p0, ..., p7` | 4 bytes: 8 pixels of a 4bpp tile or pattern row |

The names:

| Group | Names |
| --- | --- |
| 6502 registers | `VID_CONSOLE`, `VID_ADDR`, `VID_DATA`, `VID_ACK` |
| Areas | `VRAM`, `PAL`, `SPR`, `CTRL` |
| Control registers | `REG_MODE`, `REG_BACKDROP`, `REG_IRQ_ENABLE`, `REG_RASTER_LINE`, `REG_COPPER_CTRL`, `REG_COPPER_ADDR`, `REG_SPRITE_CTRL`, `LAYER0`, `LAYER1` |
| Layer offsets | `L_CONFIG`, `L_MAP_ADDR`, `L_TILE_ADDR`, `L_HSCROLL`, `L_VSCROLL`, `L_BITMAP_BANK` |
| CONFIG values | `LAYER_ON`, `LAYER_TILE4`, `LAYER_TILE8`, `LAYER_BITMAP8`, `LAYER_BITMAP4`, `MAP_W32`…`MAP_W256`, `MAP_H32`…`MAP_H256` |
| Sprite offsets | `S_X`, `S_Y`, `S_PATTERN`, `S_ATTR`, `S_OPTS` |
| ATTR values | `SPR_W8`…`SPR_W64`, `SPR_H8`…`SPR_H64`, `SPR_HFLIP`, `SPR_VFLIP`, `SPR_OFF`, `SPR_BEHIND`, `SPR_MIDDLE`, `SPR_FRONT` |
| Interrupts | `IRQ_VBLANK`, `IRQ_RASTER` |
| Copper offsets | `COP_PAL`, `COP_SPR`, `COP_CTRL`, `COP_END` |
