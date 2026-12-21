# II. The graphics card

A Raspberry Pi Pico 2 on the computer's bus at `$8800–$8803`. It provides:

- a **text console**: ASCII and escape codes written to `$8800` appear on
  an 80×30 screen at 640×480;
- a **video chip**: a 320×240 picture of two scrolling tile or bitmap
  layers, 64 sprites, a 256-entry palette of 4096 colours, and a
  **copper**: a list of register writes that the card carries out at chosen
  screen lines, for effects such as colour gradients and split screens
  (named after the Amiga's copper, short for co-processor). The video chip
  is programmed through `$8801–$8803`.

The CPU only writes to the card.

| # | Chapter | Contents |
| --- | --- | --- |
| 1 | [Overview](01-overview.md) | Specifications, a first program, power-on state, limits |
| 2 | [Registers and video memory](02-registers-and-memory.md) | The four ports, the video address space, control and layer registers |
| 3 | [Display modes and layers](03-modes-and-layers.md) | Console and layer modes, drawing order, transparency |
| 4 | [The palette](04-palette.md) | Colour format, banks, power-on palette, effects |
| 5 | [Tiles and tile maps](05-tiles-and-maps.md) | Tile formats, map entries, scrolling |
| 6 | [Bitmaps](06-bitmaps.md) | 8bpp and 4bpp bitmap layers |
| 7 | [Sprites](07-sprites.md) | Sprite table, patterns, depth, per-line limit |
| 8 | [The copper](08-copper.md) | Register changes on any line |
| 9 | [Interrupts and timing](09-interrupts-and-timing.md) | Frame timing, vertical blank and raster interrupts |
| 10 | [The text console](10-console.md) | Control characters and escape codes |
| 11 | [Recipes](11-recipes.md) | Routines for common jobs |

Wiring and electrical details are in
[Graphics card hardware](../appendix/e-graphics-card-hardware.md); a
one-page summary is in [Graphics card reference](../appendix/b-graphics-reference.md).

The example program [`6502/programs/video_test.s`](../../6502/programs/video_test.s)
uses most features: console colours, tile layers, scrolling, sprites, the
copper, an 8bpp bitmap and palette cycling.
