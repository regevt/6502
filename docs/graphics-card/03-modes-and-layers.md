# 3. Display modes and layers

## Modes

`MODE` (`$1F400`) selects the picture.

| `MODE` | Picture | Driven by |
| --- | --- | --- |
| 0 | Text console: 640×480, 16 colours, 80×30 characters | Bytes written to `$8800` ([The text console](10-console.md)) |
| 1 | 320×240: backdrop, layer 0, layer 1, 64 sprites | Video memory |

In mode 0 the 16 console colours are palette entries 0–15.

In mode 1 each pixel is shown as a 2×2 block on VGA, or one pixel on one
line on a TV.

### Switching

A write to `MODE` takes effect on the next line drawn. The console keeps
running in mode 1: text written to `$8800` in mode 1 is on screen when the
program returns to mode 0. Switching does not change video memory, and the
console does not use video memory.

> **Note:** switch modes during vertical blank. Otherwise the frame shows
> one mode at the top and the other at the bottom.

## Drawing order

For each of the 240 lines, the card starts from the backdrop and draws,
back to front:

```
  front ▲   6. sprites, depth 3
        │   5. layer 1
        │   4. sprites, depth 2
        │   3. layer 0
        │   2. sprites, depth 1
  back  │   1. BACKDROP colour
```

Each pixel's value, 0–255, is then looked up in the palette.

- **Pixel value 0 is transparent** in tiles, bitmaps and sprite patterns:
  what is below shows through.
- Transparency depends on the pixel value, not the colour. Palette entry
  0 shows only as the backdrop (when `BACKDROP` = 0) and in the console.
- Among sprites at the same depth, the **lower-numbered sprite is in
  front**.

## Layer types

Bits 1–2 of a layer's `CONFIG` select its type:

| Type | Value | Pixels | Colours | Memory for one screen |
| --- | --- | --- | --- | --- |
| 4bpp tiles | 0 | Tile map + 8×8 tiles | 15 + transparent per tile, from one of 16 banks | 2 KB map + 32 bytes a tile |
| 8bpp tiles | 1 | Tile map + 8×8 tiles | 255 + transparent | 2 KB map + 64 bytes a tile |
| 8bpp bitmap | 2 | 1 byte a pixel | 255 + transparent | 76,800 bytes |
| 4bpp bitmap | 3 | 4 bits a pixel | 15 + transparent, one bank | 38,400 bytes |

Each layer has its own type. Details: [Tiles and tile maps](05-tiles-and-maps.md),
[Bitmaps](06-bitmaps.md).

> **Note:** two 8bpp bitmaps (153,600 bytes) do not fit in the 124 KB of
> video RAM.

## Typical configurations

| Use | Layer 0 | Layer 1 | Sprites |
| --- | --- | --- | --- |
| Platform game | 4bpp tiles, scrolling: the level | 4bpp tiles: status line or foreground | Player, enemies at depth 2 or 3 |
| Shooter | 4bpp tiles: distant background, slow | 4bpp tiles: near ground, fast | Ships, bullets at depth 3 |
| Paint program | 8bpp bitmap | 4bpp tiles: menus, text | Pointer at depth 3 |
| Graph plotting | 4bpp bitmap | 4bpp tiles: labels | Off |
| Picture and text | 8bpp tiles: picture | 4bpp tiles: text | Off |

The two scenes of [`video_test.s`](../../6502/programs/video_test.s): two tile layers with
sprites, and an 8bpp bitmap with a text layer.

![Tile scene](images/video_test-tiles.png)
![Bitmap scene](images/video_test-bitmap.png)

## Switching things off

| To switch off | Write |
| --- | --- |
| A layer | 0 to bit 0 of its `CONFIG` |
| All sprites | 0 to `SPRITE_CTRL` |
| One sprite | 0 to the depth bits of its `ATTR` |
| The copper | 0 to `COPPER_CTRL` |

With both layers and the sprites off, mode 1 shows only the backdrop.
