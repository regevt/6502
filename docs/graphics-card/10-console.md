# 10. The text console

[← Interrupts and timing](09-interrupts-and-timing.md) · [Contents](README.md) · [Next: Recipes →](11-recipes.md)

Register 0 (`$8800`) is the JJ6502 console, unchanged: every byte written
there is a character or part of an escape code. This chapter is a summary
for using it alongside the video chip. The full list of escape codes is in
the JJ6502 firmware's README
([`JJ6502/Software/pico-code/README.md`](../../../JJ6502/Software/pico-code/README.md)).

## Basics

- 640×480 pixels, 16 colours, 2 pixels a byte.
- An 80×30 text screen (1-based positions, (1,1) to (80,30)), with a
  blinking cursor and smooth or jump scrolling.
- Shown in mode 0 (`MODE` = 0, the power-on mode).
- Its 16 colours are palette entries 0–15 ([The palette](04-palette.md#sharing-between-modes)).

Printing a character:

```asm
        lda #'A'
        sta $8800
```

The ROM's `CHROUT`-style output routines already do this, so BASIC's `PRINT`
and the monitor work as before.

### Speed

The console draws each character as it arrives, which takes the Pico some
time, especially for scrolling. The card keeps up to 8,192 writes in a
buffer, so the 6502 never has to wait, and video chip register writes that
come after console bytes are still carried out in order. But a program that
prints a whole screen and then expects it to be visible right away may see it
appear a little later.

## Escape codes, in groups

All start with `ESC` (`$1B`) and `[`.

### Cursor and screen (ANSI)

| Code | Does |
| --- | --- |
| `ESC[H`, `ESC[row;colH` | cursor home, or to a position |
| `ESC[nA` / `B` / `C` / `D` | cursor up / down / right / left by *n* |
| `ESC[s`, `ESC[u` | save / restore the cursor position |
| `ESC[2J` | clear the screen |
| `ESC[nS` | scroll up *n* lines |
| `ESC[?25h`, `ESC[?25l` | show / hide the cursor |
| `ESC[?4h`, `ESC[?4l` | smooth / jump scrolling |

### Colours (ANSI)

| Code | Does |
| --- | --- |
| `ESC[30m`–`ESC[37m` | foreground colour 0–7 |
| `ESC[40m`–`ESC[47m` | background colour 0–7 |
| `ESC[38;5;nm`, `ESC[48;5;nm` | foreground / background to colour *n* (0–15) |
| `ESC[7m` | swap foreground and background |
| `ESC[0m` | default colours |

### Extensions: `ESC[Z<cmd>;<args>Z`

Numbers are decimal; `ESC[z...Z` (small z) takes hexadecimal arguments.
Colours are 0–15.

| Group | Commands |
| --- | --- |
| Text | 0 write a character at the cursor; 2 / 3 set foreground / background |
| Screen memory | 4 copy pixels, 5 fill pixels, 6 scroll up, 7 scroll left |
| Double buffering | 8 copy show → draw, 9 swap at the next frame, 10 on (copy or swap mode), 11 off |
| Console sprites and tiles | 12–17 load, draw, erase, move, hide, refresh sprites; 18–19 load and draw tiles |
| Drawing | 20 pixel, 21 character at a pixel position, 22 line, 23 / 24 rectangle / filled, 25 / 26 circle / filled, 27 / 28 rounded rectangle / filled |
| Sound | 1: **does nothing** on this card (no sound pin) |

For example, a filled red circle at (320, 240), radius 50:

```
ESC[Z26;320;240;50;1Z
```

## Console sprites vs. video chip sprites

The console has its own "sprites" (commands 12–17). They are a different
thing from the video chip's sprites:

| | Console sprites (mode 0) | Video chip sprites (mode 1) |
| --- | --- | --- |
| How many | 32 | 64 |
| Sizes | 16 or 32 wide, 1–255 high | 8–64 × 8–64 |
| Colours | 16 console colours + transparent | 15 or 255 from the palette + transparent |
| Drawn by | painting into the framebuffer, saving what was under it | the chip, every frame; nothing is painted |
| Moving | a slow escape code, background restored by the Pico | 4 register writes |
| Data | RGB332 bytes sent through `$8800` | patterns in video memory |

For games, use the video chip. The console's sprites are useful for adding
a pointer or icon to a text screen in mode 0.

## Mixing the console with the video chip

The two run side by side:

- **The console keeps working in mode 1**, drawing into its own 640×480
  picture in the background. Anything printed while in mode 1 is there when
  you switch back to mode 0.
- **Text on top of mode 1 graphics** is done with a tile layer and a font
  ([Tiles and tile maps](05-tiles-and-maps.md#text-on-a-tile-layer)), not
  with the console.
- **Switching modes** is a single write to `MODE`; do it in vertical blank
  for a clean change ([Display modes and layers](03-modes-and-layers.md#switching)).
- **Palette entries 0–15** are shared. Changing them changes the console's
  colours, which is handy (themes, fades) but means mode 1 graphics that use
  bank 0 also change the console.
- The vertical blank interrupt works in mode 0 too, so `SEI` + `WAI` timing
  works for console programs (for smooth text animation, say).

### Example: a title screen, then text

```asm
        ; ... set up and show a mode 1 title screen ...
        jsr wait_key

        jsr wait_frame
        VADDR REG_MODE
        VPUT 0                  ; back to the console
        ; put the console colours back if the title changed entries 0-15
        ; ... then print as usual
```

## Console double buffering

The console has its own double buffering (escape codes 8–11): drawing
commands go to a hidden copy of the screen, which is shown at the next frame
when you ask for it. It only affects mode 0, and it uses the card's memory
(the two console screens take 300 KB of the Pico's 520 KB; video memory is
separate).
