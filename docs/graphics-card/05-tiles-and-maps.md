# 5. Tiles and tile maps

A tile layer is a grid of **8×8-pixel tiles**, placed by a **tile map**. A
screen of 40×30 tiles takes 1,200 map entries (2,400 bytes), and the whole
layer scrolls with one register write.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`VPUT16`](../appendix/l-macros.md#vput16), [`SETPAL`](../appendix/l-macros.md#setpal), [`ROW8`](../appendix/l-macros.md#row8) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Tile graphics

Tiles are stored consecutively from the layer's `TILE_ADDR`:

| Format | Bytes a tile | Tile *n* at |
| --- | --- | --- |
| 4bpp | 32 | `TILE_ADDR + 32n` |
| 8bpp | 64 | `TILE_ADDR + 64n` |

A map can use tiles 0–1023.

To make tiles and a map from an image, use `6502/tools/img2tiles.py`
([Converting images to tiles](../appendix/f-building.md#converting-images-to-tiles)).

### 4bpp tiles

Two pixels a byte: the **low nibble is the left pixel**. Four bytes a row,
top row first.

```
pixel:   0  1  2  3  4  5  6  7
value:   1  2  0  0  3  3  0  F
bytes:   $21   $00   $33   $F0
```

The `ROW8` macro takes 8 values in screen order and packs them:

```asm
; hollow square in colour 1 with a centre of colour 2
square:
        ROW8 1,1,1,1,1,1,1,1
        ROW8 1,0,0,0,0,0,0,1
        ROW8 1,0,0,0,0,0,0,1
        ROW8 1,0,0,2,2,0,0,1
        ROW8 1,0,0,2,2,0,0,1
        ROW8 1,0,0,0,0,0,0,1
        ROW8 1,0,0,0,0,0,0,1
        ROW8 1,1,1,1,1,1,1,1
```

Values 1–15 select entry bank × 16 + value, with the bank from the map
entry. 0 is transparent.

### 8bpp tiles

One byte a pixel, 8 bytes a row, top row first. The byte is the palette
entry, 1–255; 0 is transparent. The map entry's bank is ignored.

## The tile map

The map is a grid of 2-byte entries, row by row, from the layer's
`MAP_ADDR`. `CONFIG` bits 4–7 set its width and height: 32, 64, 128 or 256
tiles each.

```
entry address = MAP_ADDR + (row × map width + column) × 2
```

| Map | Bytes |
| --- | --- |
| 32×32 | 2,048 |
| 64×32, 32×64 | 4,096 |
| 64×64 | 8,192 |
| 128×64 | 16,384 |
| 256×256 | 131,072 (too large for video RAM) |

### Map entries

16 bits, low byte first:

```
 15  14  13  12   11     10     9   8   7   6   5   4   3   2   1   0
┌───────────────┬──────┬──────┬───────────────────────────────────────┐
│ palette bank  │ vflip│ hflip│            tile number (0-1023)       │
└───────────────┴──────┴──────┴───────────────────────────────────────┘
```

| Bits | Function |
| --- | --- |
| 0–9 | Tile number |
| 10 | Mirror left to right |
| 11 | Mirror top to bottom |
| 12–15 | Palette bank (4bpp tiles only) |

```asm
        .word 5 | $0400 | (2 << 12)        ; tile 5, mirrored, bank 2

        VADDR $04000 + (3 * 64 + 10) * 2    ; column 10, row 3 of a 64-wide map
        VPUT16 5 | $0400 | (2 << 12)
```

The flip bits let one tile serve as its own mirror image: the corners of a
box need one tile, flipped four ways.

## Scrolling

`HSCROLL` and `VSCROLL` (16-bit) give the map pixel shown at the top left
of the screen. Increasing `HSCROLL` moves the picture left.

The map **wraps** at its edges. Only the bits that fit the map's size in
pixels are used: on a 64-tile (512-pixel) wide map, `HSCROLL` 0 and 512 are
the same.

> **Note:** the screen is 40 tiles wide. A 32-tile wide map shows some
> columns twice; use a 64-wide map for horizontal scrolling.

### Long levels

A level wider than the map is drawn into a 64-wide map used as a ring.
Each time `HSCROLL` crosses a multiple of 8, write the next level column
into the map column just past the right edge:

```
           visible: 40 columns          off screen
     ┌──────────────────────────────┬──────────────┐
map: │                              │ next column  │  64 columns, wrapping
     └──────────────────────────────┴──────────────┘
     ▲ (HSCROLL / 8) mod 64          ▲ (HSCROLL / 8 + 41) mod 64
```

One 30-entry column takes about 2,000 cycles
([Write one map column](11-recipes.md#write-one-map-column)).

### Parallax and status lines

| Effect | Method |
| --- | --- |
| Two-speed parallax | Scroll layer 0 at half the speed of layer 1 |
| More speeds | Change `HSCROLL` on chosen lines with the [copper](08-copper.md#parallax-bands) |
| Fixed status line | Put it on the other layer with scroll 0, or reset the scroll on its first line with the [copper](08-copper.md#split-screen) |

## Text on a tile layer

A font is a set of tiles: put character *c* at tile *c* (or `base + c`);
printing is writing map entries. With 4bpp tiles the bank sets the colour.
`video_test.s` expands the 1-bit font in `6502/boot/hardware/font.s` (8
bytes a character, bit 7 = left pixel) into 4bpp tiles at `$02000` with
`expand_font`, and prints with `put_text`. Each pair of font bits becomes
one byte from the table `$00, $F0, $0F, $FF`.

## Example: a checkerboard

```asm
        ; tile 0 transparent, tile 1 solid colour 1, at $00000
        VADDR $00000
        ldx #32
@t0:    VPUT $00
        dex
        bne @t0
        ldx #32
@t1:    VPUT $11
        dex
        bne @t1

        ; 32x32 map at $04000, tiles 1 and 0 alternating, bank 3
        VADDR $04000
        ldy #32                 ; rows
@row:   tya
        and #1
        tax                     ; each row starts on the other tile
        lda #32
        sta cnt                 ; columns (cnt: a free zero-page byte)
@col:   txa
        sta VID_DATA            ; tile number, low byte
        VPUT $30                ; bank 3, no flips
        txa
        eor #1
        tax
        dec cnt
        bne @col
        dey
        bne @row

        SETPAL 49, $0F80        ; bank 3, colour 1: orange

        VADDR LAYER0
        VPUT LAYER_ON | LAYER_TILE4 | MAP_W32 | MAP_H32
        VPUT $00                ; MAP_ADDR = $04000
        VPUT $40
        VPUT $00
        VPUT $00                ; TILE_ADDR = $00000
        VPUT $00
        VPUT $00
```
