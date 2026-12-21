# 6. Bitmaps

A bitmap layer has one value for every pixel of the 320×240 screen.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`VPUT16`](../appendix/l-macros.md#vput16) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Formats

| | 8bpp bitmap (type 2) | 4bpp bitmap (type 3) |
| --- | --- | --- |
| `CONFIG` | `LAYER_ON \| LAYER_BITMAP8` = `$05` | `LAYER_ON \| LAYER_BITMAP4` = `$07` |
| Bytes a line | 320 | 160 |
| Size | 76,800 bytes | 38,400 bytes |
| Pixel | 1 byte: palette entry | 4 bits, low nibble = left pixel: entry `BITMAP_BANK` × 16 + value |
| Colours | 255 + transparent | 15 + transparent |

The bitmap starts at `TILE_ADDR`. `MAP_ADDR` and the map size bits are
ignored. Value 0 is transparent.

```
8bpp:  pixel (x, y) at TILE_ADDR + 320y + x
4bpp:  pixel (x, y) at TILE_ADDR + 160y + x/2    low nibble if x is even
```

## Setting up

```asm
        ; layer 0: 8bpp bitmap at $08000
        VADDR LAYER0
        VPUT LAYER_ON | LAYER_BITMAP8 ; CONFIG
        VPUT 0                  ; MAP_ADDR (ignored)
        VPUT 0
        VPUT 0
        VPUT $00                ; TILE_ADDR = $08000
        VPUT $80
        VPUT $00
        VPUT16 0                ; HSCROLL
        VPUT16 0                ; VSCROLL
```

An 8bpp bitmap at `$08000` ends at `$1ABFF`, leaving `$00000–$07FFF` and
`$1AC00–$1EFFF` (about 49 KB) free.

## Drawing costs

| Operation | Cost |
| --- | --- |
| Next pixel to the right (address already set) | About 8 cycles |
| One pixel anywhere (3 address writes + 1 data) | 60–80 cycles |
| Clear an 8bpp bitmap, simple loop | About 690,000 cycles (0.37 s) |
| Clear a 4bpp bitmap | Half of that |

> **Note:** draw in horizontal runs wherever possible. A vertical line
> costs a full address per pixel.

### Fill loop

```asm
; Fill X × 256 bytes from the current video address with A
fill_pages:
        ldy #0
@inner: sta VID_DATA            ; 4 cycles
        dey                     ; 2
        bne @inner              ; 3: 9 cycles a byte
        dex
        bne @inner
        rts
```

Unrolling the inner loop brings it close to 5 cycles a byte. To hide a
slow clear, switch the layer off while clearing.

### Plotting

A pixel plot routine computes `TILE_ADDR + 320y + x` with a table of row
addresses ([Plot a pixel](11-recipes.md#plot-a-pixel-on-an-8bpp-bitmap)).

> **Note:** a 4bpp pixel shares its byte with its neighbour, and the byte
> cannot be read back. Keep a copy of the bitmap in CPU RAM, or draw pixel
> pairs.

### Pictures

A full 8bpp picture (75 KB) is larger than CPU RAM. Stream it from storage
in blocks, or decompress it: a run-length format ("*n* pixels of colour
*c*") becomes a tight loop of `sta VID_DATA`.

## Scrolling

`HSCROLL` and `VSCROLL` work on bitmaps. The bitmap wraps at 320×240:
with `HSCROLL` = 10 the screen shows columns 10–319, then 0–9. Larger
values are taken modulo 320 and 240.

## Double buffering

Draw into one buffer while the other is shown, then change `TILE_ADDR`
during vertical blank:

| Format | Two buffers | Fits in video RAM |
| --- | --- | --- |
| 8bpp | 153,600 bytes | No |
| 4bpp | 76,800 bytes | Yes |

```asm
; show buffer A ($00000), draw into B ($09600)
        VADDR LAYER0 + L_TILE_ADDR
        VPUT $00
        VPUT $00
        VPUT $00
        ; ... draw into $09600 ...
; at the next vertical blank:
        VADDR LAYER0 + L_TILE_ADDR
        VPUT $00
        VPUT $96
        VPUT $00
```

## Bitmap and tiles together

A bitmap on one layer and a 4bpp tile layer of text on the other: text
costs 2 bytes a character and leaves the picture intact. Scene 2 of
`video_test.s` uses this setup.

The power-on palette suits 8bpp bitmaps: plot `16 + 36r + 6g + b` (r, g,
b = 0–5) without loading colours ([The power-on palette](04-palette.md#the-power-on-palette)).
