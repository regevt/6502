# 6. Bitmaps

[← Tiles and tile maps](05-tiles-and-maps.md) · [Contents](README.md) · [Next: Sprites →](07-sprites.md)

A bitmap layer has one value for every pixel of the 320×240 screen, so you
can draw anything anywhere: lines, plots, photos, a paint program. The cost
is memory and 6502 time.

## The two formats

| | 8bpp bitmap (type 2) | 4bpp bitmap (type 3) |
| --- | --- | --- |
| `CONFIG` | `LAYER_ON \| LAYER_BITMAP8` = `$05` | `LAYER_ON \| LAYER_BITMAP4` = `$07` |
| Bytes per line | 320 | 160 |
| Size | 76,800 bytes (75 KB) | 38,400 bytes (37.5 KB) |
| Pixel | one byte = palette entry 1–255 | half a byte (low nibble = left pixel), colour = `BITMAP_BANK` × 16 + value |
| Colours on screen | 255 + transparent | 15 + transparent |

The bitmap starts at the layer's `TILE_ADDR`. `MAP_ADDR` and the map size bits
are not used. Pixel (*x*, *y*) is at:

```
8bpp:  TILE_ADDR + y × 320 + x
4bpp:  TILE_ADDR + y × 160 + x / 2      (low nibble if x is even, high if odd)
```

Value 0 is transparent, as everywhere, so a bitmap on layer 1 can be drawn
over a tile layer, and a bitmap on layer 0 shows the backdrop where it is 0.

## Setting up

```asm
        ; layer 0: 8bpp bitmap at $08000
        VADDR LAYER0
        VPUT LAYER_ON | LAYER_BITMAP8 ; CONFIG
        VPUT 0                  ; MAP_ADDR (unused)
        VPUT 0
        VPUT 0
        VPUT $00                ; TILE_ADDR = $08000
        VPUT $80
        VPUT $00
        VPUT16 0                ; HSCROLL
        VPUT16 0                ; VSCROLL
```

An 8bpp bitmap at `$08000` ends at `$1AC00`, so it leaves `$00000–$07FFF` and
`$1AC00–$1EFFF` (49 KB in all) for other things.

## Drawing

### Clearing

Clearing writes every byte, so it is slow on a 1.8432 MHz 6502: about
76,800 × 9 cycles ≈ 0.37 seconds for an 8bpp bitmap with a tight loop, or
half that for 4bpp. Ways around it:

- clear only the part you drew on;
- turn the layer off (`CONFIG` bit 0) while clearing, then on;
- draw on a 4bpp bitmap, which is half the size.

A fast clear loop (`X` counts 256-byte pages):

```asm
; Fill `pages` × 256 bytes from the current video address with A.
fill_pages:
        ldy #0
@inner: sta VID_DATA            ; 4 cycles
        dey                     ; 2
        bne @inner              ; 3  -> 9 cycles a byte
        dex
        bne @inner
        rts
```

Unroll the inner loop 4 or 8 times to get close to 5 cycles a byte.

### Plotting a pixel

Each pixel needs its own address: 3 writes to `ADDR`, 1 to `DATA`. With the
address computation, that's about 60–80 cycles for 8bpp, or around
26,000 single pixels a second. See
[Recipes](11-recipes.md#plot-a-pixel-on-an-8bpp-bitmap) for a routine that
computes `y × 320 + x` with a table.

4bpp is harder: there is no way to read the byte back, so to change one
pixel you must also write its neighbour. Keep a copy in 6502 RAM, or draw
whole pairs of pixels (a horizontal resolution of 160 for single-pixel
work).

### Horizontal runs are cheap

Once the address is set, every write fills the next pixel to the right. A
horizontal line, a filled rectangle (one run per row) or a row of a picture
from 6502 RAM costs ~8 cycles a pixel. **Arrange drawing in horizontal runs
whenever you can.** A vertical line costs a full address change per pixel.

### Drawing pictures

A full 8bpp picture doesn't fit in the 6502's memory (75 KB), but it can be
streamed in from the SD card a block at a time, or decompressed. A run-length
format suits the write-only interface: "n pixels of colour c" becomes a
tight loop of `sta VID_DATA`.

## Scrolling a bitmap

`HSCROLL` and `VSCROLL` work on bitmaps too. The bitmap **wraps** at 320×240:
`HSCROLL` = 10 shows columns 10–319, then columns 0–9 at the right edge. That
makes endless scrollers possible: scroll one pixel, then redraw the column
that just came in on the other side.

Scroll values larger than 320 or 240 wrap as well (they are taken modulo the
bitmap size).

## Double buffering

When the 6502 draws while the screen shows the bitmap, you see the drawing
happen (which can be a nice effect: scene 2 of `video_test.s` draws its
rainbow line by line on purpose). For animation, draw into one buffer while
showing the other, then swap by changing `TILE_ADDR`:

| Format | Buffers | Fits? |
| --- | --- | --- |
| 8bpp | 2 × 75 KB = 150 KB | no |
| 4bpp | 2 × 37.5 KB = 75 KB | yes, with 45 KB to spare |

```asm
; show buffer A ($00000), draw into B ($09600)
        VADDR LAYER0 + L_TILE_ADDR
        VPUT $00
        VPUT $00
        VPUT $00
; ... draw into $09600 ...
; at the next vertical blank, swap:
        VADDR LAYER0 + L_TILE_ADDR
        VPUT $00
        VPUT $96
        VPUT $00
```

Since drawing a whole 4bpp screen takes about 0.2 s, double buffering suits
things like a rotating wireframe that redraws a small part of the screen.

## Mixing bitmaps and tiles

A common setup is a bitmap on one layer and a 4bpp tile layer on the other for
text and menus, as scene 2 of `video_test.s` does (bitmap on layer 0, the
font on layer 1). Text drawn as tiles costs 2 bytes a character instead of 64
bitmap pixels, and doesn't damage the picture underneath.

## Using the default palette

The power-on palette (entries 16–231 a colour cube, 232–255 greys) is handy
for 8bpp bitmaps: you can plot `16 + 36r + 6g + b` (r, g, b = 0–5) without
loading any colours. See [The palette](04-palette.md#the-power-on-palette).
