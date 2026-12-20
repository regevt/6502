# 3. Display modes and layers

[← Registers and video memory](02-registers-and-memory.md) · [Contents](README.md) · [Next: The palette →](04-palette.md)

## Two modes

The `MODE` register (`$1F400`) picks what the screen shows.

### Mode 0: console

The JJ6502 console: 640×480 pixels, 16 colours, an 80×30 text screen (with
the default font) plus its own drawing commands, all driven by bytes written
to `$8800`. This is the power-on mode, so the boot ROM, the monitor and BASIC
work as before. See [The text console](10-console.md).

The only new thing in mode 0: the 16 console colours come from **palette
entries 0–15**, so you can change them (an amber or green-screen look, or a
fade to black) with the same palette writes as in mode 1.

### Mode 1: layers and sprites

A 320×240 picture made of:

- a **backdrop** colour,
- **layer 0** and **layer 1**, each either a scrolling tile map or a bitmap,
- up to **64 sprites**, at one of three depths,

drawn through the 256-entry palette. Every pixel is shown as a 2×2 block on
the 640×480 VGA screen.

### Switching

Switching is instant: write `MODE` and the next line drawn uses the new mode.
The console keeps running in mode 1, with its 640×480 picture kept in the
background, so text written to `$8800` while in mode 1 appears when you
switch back to mode 0. Video memory is untouched by switching, and the
console never uses it. A program can, for example, show a title screen in
mode 1, switch to mode 0 to show a high score table with `printf`-style
text, and switch back.

Because it switches on the next line, switch in vertical blank, or the
frame you switch in will show the top of one mode and the bottom of the
other.

## How a mode 1 line is drawn

For each of the 240 lines, the chip starts with every pixel set to the
backdrop and then draws on top, back to front:

```
  front ▲   6. sprites at depth 3 ("front")
        │   5. layer 1
        │   4. sprites at depth 2 ("middle")
        │   3. layer 0
        │   2. sprites at depth 1 ("behind")
  back  │   1. BACKDROP colour
```

Pixel value **0 is transparent** everywhere: in tiles, bitmaps and sprite
patterns. Wherever a layer or sprite has pixel value 0, whatever was below
shows through. If every layer and sprite is transparent at a point, you see
the backdrop.

Then each pixel's value (0–255) is looked up in the palette to get its
colour.

Things to note:

- "Transparent" is about the **pixel value**, not the colour. A 4bpp pixel of
  value 0 is transparent whatever palette bank it uses, and palette entry 0
  is only ever seen as the backdrop (if `BACKDROP` is 0) or as a console
  colour.
- Sprites "behind" layer 0 are only visible where layer 0 is transparent.
  This is how a character walks behind a tree in the foreground layer.
- Among sprites at the same depth, a **lower sprite number is on top**.
- The backdrop counts as the bottom layer. Using a backdrop and one layer
  with lots of transparent tiles is cheaper than filling a whole layer.

## Choosing layer types

Each layer has a type, set by bits 1–2 of its `CONFIG` register:

| Type | Value | Pixels from | Colours | Memory for a screenful | Good for |
| --- | --- | --- | --- | --- | --- |
| 4bpp tiles | 0 | tile map + 8×8 tiles | 16 per tile, from one of 16 banks | 2 KB map + tiles | most game backgrounds, text |
| 8bpp tiles | 1 | tile map + 8×8 tiles | 256 per tile | 2 KB map + tiles (twice as big) | detailed artwork |
| 8bpp bitmap | 2 | one byte a pixel | 256 | 75 KB | drawing, plotting, pictures |
| 4bpp bitmap | 3 | half a byte a pixel | 16, from one bank | 37.5 KB | drawing with less memory |

Each layer has its own type: layer 0 can be a bitmap with a tile layer of
text on top, for example. The two layers can't both be 8bpp bitmaps of
different pictures and leave room for much else: 2 × 75 KB is more than the
120 KB of video RAM.

## Common setups

| What you want | Layer 0 | Layer 1 | Sprites |
| --- | --- | --- | --- |
| Platform game | scrolling 4bpp tiles: the level | 4bpp tiles: the score line (not scrolled), or a parallax front layer | player, enemies at depth 2 or 3 |
| Shoot-'em-up | 4bpp tiles: far stars, scrolled slowly | 4bpp tiles: near ground, scrolled fast | ships and bullets at depth 3 |
| Paint program | 8bpp bitmap | 4bpp tiles: menus and text | mouse pointer at depth 3 |
| Graphing | 4bpp bitmap | 4bpp tiles: axes labels | off |
| Text adventure with pictures | 8bpp tiles: the picture at the top | 4bpp tiles: the text at the bottom | off |

The demo in [`6502/programs/video_test.s`](../../6502/programs/video_test.s) shows two
of these: scene 1 (tile layers + sprites) and scene 2 (an 8bpp bitmap):

![Tile scene](images/video_test-tiles.png)
![Bitmap scene](images/video_test-bitmap.png)

## Turning things off

- A layer is off when bit 0 of its `CONFIG` is 0. An off layer costs nothing.
- All sprites are off when `SPRITE_CTRL` is 0; one sprite is off when its
  depth bits are 0.
- With both layers and sprites off, mode 1 shows only the backdrop. That,
  plus the copper changing palette entry `BACKDROP` on each line, is enough
  for a full-screen colour gradient with no graphics data at all.
