# The graphics card: user manual

The graphics card is a Raspberry Pi Pico 2 on the 6502's data bus at
**$8800–$8803**. It does two jobs:

- **The text console** you already know (JJ6502's): write ASCII and escape
  codes to $8800 and they appear on a 640×480 screen.
- **A video chip** in the style of the SNES, GBA, Amiga and C64: a 320×240
  picture built from two scrolling tile or bitmap layers, 64 sprites, a
  4096-colour palette and a "copper" that changes registers part-way down the
  screen. It is driven through $8801–$8803.

The 6502 only ever **writes** to the card. It never reads anything back.

> **Status (December 2026).** The card runs on real hardware over VGA, in
> 3-3-3 colour (512 colours); its firmware for the Pico 2 is in
> `graphics-card/`. The SCART (TV) output and the raster interrupt haven't
> been tried on the real card yet. In the emulator it works with
> `"videoChip": true` in `emulator/machine.json`.

## Chapters

| # | Chapter | What's in it |
| --- | --- | --- |
| 0 | [Quick start](00-quick-start.md) | A first program: a coloured screen and a sprite, in 40 lines |
| 1 | [Hardware](01-hardware.md) | Pins, wiring, level shifting, the colour DAC, VGA and SCART, the IRQ line |
| 2 | [Registers and video memory](02-registers-and-memory.md) | The four 6502 registers, the 128 KB address space, the control registers |
| 3 | [Display modes and layers](03-modes-and-layers.md) | Console mode, layer mode, drawing order, transparency |
| 4 | [The palette](04-palette.md) | 256 entries out of 4096 colours, the default palette, fades and cycling |
| 5 | [Tiles and tile maps](05-tiles-and-maps.md) | Tile formats, map entries, flips, palette banks, scrolling |
| 6 | [Bitmaps](06-bitmaps.md) | 8bpp and 4bpp bitmap layers, plotting, double buffering |
| 7 | [Sprites](07-sprites.md) | The sprite table, sizes, depth, flips, the per-line limit |
| 8 | [The copper](08-copper.md) | Changing registers on any line: gradients, split screens, waves |
| 9 | [Interrupts and timing](09-interrupts-and-timing.md) | Vertical blank and raster interrupts, the frame budget, `WAI` |
| 10 | [The text console](10-console.md) | Register 0, escape codes, mixing the console with the video chip |
| 11 | [Recipes](11-recipes.md) | Ready-to-paste ca65 routines for common jobs |
| 12 | [Emulator and tools](12-emulator-and-tools.md) | Running programs, screenshots, the firmware check, building and flashing |
| 13 | [Reference card](13-reference.md) | Every address and bit on one page, plus an include file to paste |
| 14 | [Limits and troubleshooting](14-limits-and-troubleshooting.md) | What the card can't do, common mistakes and what they look like |

## The example program

[`6502/programs/video_test.s`](../../6502/programs/video_test.s) uses almost every
feature: console colours, tile layers, scrolling, sprites, the copper, a
256-colour bitmap and palette cycling. The chapters point to the parts of it
that show each feature.

## Other documents

- [`docs/video-chip.md`](../video-chip.md): the design specification the
  manual is based on (shorter, for implementers).
- [`pico-video-chip/FIRMWARE_PLAN.md`](../../../pico-video-chip/FIRMWARE_PLAN.md):
  how the firmware is built inside.
- The JJ6502 console's full escape-code list:
  [`JJ6502/Software/pico-code/README.md`](../../../JJ6502/Software/pico-code/README.md).
