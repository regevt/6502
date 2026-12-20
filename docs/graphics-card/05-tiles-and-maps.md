# 5. Tiles and tile maps

[← The palette](04-palette.md) · [Contents](README.md) · [Next: Bitmaps →](06-bitmaps.md)

A tile layer builds its picture from **8×8-pixel tiles**, placed on a grid
by a **tile map**. The SNES, GBA, NES and most 2D consoles work this way.
It saves a lot of memory and 6502 time: a screen of 40×30 tiles is 1,200
map entries (2.4 KB) instead of 76,800 pixels, and scrolling the whole
layer is one 2-byte register write.

## Tile graphics

Tiles are stored one after another starting at the layer's `TILE_ADDR`.
Tile number *n* is at `TILE_ADDR + n × 32` (4bpp) or `TILE_ADDR + n × 64`
(8bpp). A map can use tile numbers 0–1023.

### 4bpp tiles (32 bytes)

Each pixel is 4 bits, so each byte holds two pixels: the **low nibble is the
left pixel**, the high nibble the right one. A row of 8 pixels is 4 bytes; 8
rows make 32 bytes, top row first.

```
pixel:   0  1  2  3  4  5  6  7
value:   1  2  0  0  3  3  0  F
bytes:   $21   $00   $33   $F0
```

This order is easy to get backwards. The `ROW8` macro in
[`video.inc`](examples/video.inc) takes the 8 pixel values in screen order
and packs them for you:

```asm
; A 4bpp tile: a hollow square in colour 1 with a dot of colour 2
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

The pixel values 1–15 become palette entries through the **palette bank**
in each map entry: colour = bank × 16 + value. Value 0 is transparent.

### 8bpp tiles (64 bytes)

One byte a pixel, 8 bytes a row, top row first. The byte is the palette
entry (1–255); 0 is transparent. The map entry's palette bank is ignored.

## The tile map

The map is a grid of 2-byte entries, row by row, starting at the layer's
`MAP_ADDR`. Its size is set in `CONFIG`: 32, 64, 128 or 256 tiles in each
direction, independently. The entry for tile column *x*, row *y* is at:

```
MAP_ADDR + (y × map width + x) × 2
```

### Map entries

Each entry is 16 bits, low byte first (the GBA's format):

```
 15  14  13  12   11     10     9   8   7   6   5   4   3   2   1   0
┌───────────────┬──────┬──────┬───────────────────────────────────────┐
│ palette bank  │ vflip│ hflip│            tile number (0-1023)       │
└───────────────┴──────┴──────┴───────────────────────────────────────┘
```

| Bits | Meaning |
| --- | --- |
| 0–9 | Tile number |
| 10 | Mirror the tile left-to-right |
| 11 | Mirror the tile top-to-bottom |
| 12–15 | Palette bank (4bpp tiles only) |

In ca65, an entry is easiest to write as an expression:

```asm
tile    = 5
bank    = 2
HFLIP   = $0400
VFLIP   = $0800
        .word tile | HFLIP | (bank << 12)     ; tile 5, mirrored, bank 2
```

and to write it to the card, low byte first:

```asm
        VADDR $04000 + (3 * 64 + 10) * 2     ; column 10, row 3 of a 64-wide map
        VPUT16 5 | $0400 | (2 << 12)
```

### Flips save tiles

A symmetrical object only needs half (or a quarter) of its tiles: the left
half of a tree, mirrored, is its right half. Corners of boxes and windows
need only one tile, flipped four ways.

## Scrolling

`HSCROLL` and `VSCROLL` (16-bit each) say which map pixel appears at the
top-left of the screen. Increase `HSCROLL` to move the view right (so the
picture moves left).

The map **wraps** at its edges: scrolling past the right edge shows the left
edge again. A 64-tile map is 512 pixels wide, so `HSCROLL` values 0 and 512
show the same thing. Only the bits that fit the map's pixel size count, so
you can let a scroll counter run up forever.

### Scrolling further than the map

The screen is 40×30 tiles, and the smallest map is 32×32, so a 32-wide map
shows some columns twice when the screen is 40 tiles wide. Use 64-wide maps
for horizontal scrolling.

For a level longer than 256 tiles (or one that would not fit in video RAM),
use a 64-wide map as a **ring**: as the view moves right, write each new
column of the level into the map column just off the right edge of the
screen:

```
           visible: 40 columns          off screen
     ┌──────────────────────────────┬──────────────┐
map: │ ..... what you see ......... │ next column  │  64 columns, wrapping
     └──────────────────────────────┴──────────────┘
     ▲ HSCROLL / 8 mod 64            ▲ (HSCROLL / 8 + 41) mod 64: write here
```

Each time `HSCROLL` crosses a multiple of 8, write one 30-entry column (60
bytes; with the address set again for every row it is about 2,000 cycles).
That fits easily in one frame. See [Recipes](11-recipes.md#write-one-map-column) for the code.

### Parallax

Two tile layers scrolled at different speeds look like depth: layer 0 (far
hills) moves 1 pixel for every 2 that layer 1 (near ground) moves. For more
than two speeds, the copper can change `HSCROLL` part-way down the screen:
each band of the screen gets its own speed. See [The copper](08-copper.md).

### A fixed status bar

To keep a score line still while the level scrolls, either:

- put it on the other layer, with a scroll of 0, and leave that layer's
  other tiles transparent; or
- use the copper to set `HSCROLL` and `VSCROLL` back to fixed values on the
  line where the status bar starts.

## Text on a tile layer

A font is just a set of tiles: put character code *c* at tile *c* (or
`base + c`), and printing a string is writing map entries. With 4bpp tiles,
the palette bank chooses the text colour. [`video_test.s`](../../6502/programs/video_test.s)
does this: `expand_font` turns the 1-bit TMS9918 font (8 bytes a character)
into 4bpp tiles at `$02000`, and `put_text` writes a string into layer 1's
map with a chosen bank.

Expanding a 1-bit font row (one byte, bit 7 = left pixel) into 4 bytes of
4bpp means taking two bits at a time, the left one into the low nibble.
`video_test.s` uses a 4-entry table for that (`pair_bytes`: `$00, $F0, $0F, $FF`)
and draws in colour 15 of whichever bank the map entry picks.

## Worked example: a checkerboard layer

(`cnt` is a free zero-page byte.)

```asm
        ; Two tiles at $00000: tile 0 empty (transparent), tile 1 solid colour 1
        VADDR $00000
        ldx #32
@t0:    VPUT $00
        dex
        bne @t0
        ldx #32
@t1:    VPUT $11
        dex
        bne @t1

        ; A 32x32 map at $04000: alternate tiles 1 and 0, bank 3 (entries 48-63)
        VADDR $04000
        ldy #32                 ; rows
@row:   tya
        and #1
        tax                     ; start each row on a different tile
        lda #32
        sta cnt                 ; columns
@col:   txa
        sta VID_DATA            ; tile number low byte
        VPUT $30                ; bank 3, no flips, tile high bits 0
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
        VPUT $00                ; MAP_ADDR $04000
        VPUT $40
        VPUT $00
        VPUT $00                ; TILE_ADDR $00000
        VPUT $00
        VPUT $00
```

Add `inc` of a scroll counter in the frame loop, written to `HSCROLL`, and
the board slides sideways.
