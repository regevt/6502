# 4. The palette

[← Display modes and layers](03-modes-and-layers.md) · [Contents](README.md) · [Next: Tiles and tile maps →](05-tiles-and-maps.md)

Every pixel on the screen is a number from 0 to 255 that picks one of 256
**palette entries**. Each entry holds one of **4096 colours**: 4 bits of red,
4 of green, 4 of blue.

The card's output has fewer levels than that: 3 bits each of red, green and
blue (see [What the screen shows](#what-the-screen-shows)).

## The format

The palette is at `$1F000–$1F1FF`, 2 bytes an entry. Entry *n* is at
`$1F000 + 2n`. The colour is written as the 16-bit value `$0RGB`, low byte
first:

```
              first byte (even address)    second byte (odd address)
              ┌────────┬────────┐          ┌────────┬────────┐
              │ G3..G0 │ B3..B0 │          │ 0000   │ R3..R0 │
              └────────┴────────┘          └────────┴────────┘
```

| Colour | `$0RGB` | Bytes |
| --- | --- | --- |
| Black | `$0000` | `$00, $00` |
| White | `$0FFF` | `$FF, $0F` |
| Red | `$0F00` | `$00, $0F` |
| Green | `$00F0` | `$F0, $00` |
| Blue | `$000F` | `$0F, $00` |
| Orange | `$0F80` | `$80, $0F` |
| Sky blue | `$06AF` | `$AF, $06` |
| Dark grey | `$0444` | `$44, $04` |

The top 4 bits of the second byte are ignored.

To set one entry, use the `SETPAL` macro, or by hand:

```asm
        VADDR $1F000 + 5 * 2    ; entry 5
        lda #$80                ; G=8, B=0
        sta VID_DATA
        lda #$0F                ; R=F
        sta VID_DATA            ; entry 5 is now orange
```

To load many entries, write them in a row: the address moves on by itself.

```asm
        VADDR PAL + 16 * 2      ; entries 16 onwards
        ldx #0
@load:  lda colours,x
        sta VID_DATA
        inx
        cpx #colours_end - colours
        bne @load
        ...
colours:
        RGB $0000               ; 16: black
        RGB $0FFF               ; 17: white
        RGB $0F00               ; 18: red
colours_end:
```

## What the screen shows

The card drives the screen with 9 colour pins, "3-3-3": 8 levels each of
red, green and blue, 512 colours in all
([Hardware](01-hardware.md#colour-the-vga-breakout)). Each channel of a
palette entry is rounded to the nearest of those levels as it's drawn, so
`$0123` and `$0133` look the same, and a 16-step ramp of one channel shows 8
steps.

| Channel value (red, green or blue) | 0–1 | 2–3 | 4–5 | 6–7 | 8–9 | 10–11 | 12–13 | 14–15 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Level shown (0–7) | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 |

(With *v* the 4-bit value: ⌊(7*v* + 7) / 15⌋.) Full brightness and black
are exact: `$0FFF` is still white.

Programs don't need to care: write 4096-colour values as before. Where a
smooth gradient matters (a copper sky, a fade), steps of 2 in each channel
are the ones the screen shows. The emulator shows the same rounding
(`"rgb333": true`, the default), so what you see there is what the monitor
shows.

## Where colours come from

| What | Pixel value | Palette entry |
| --- | --- | --- |
| Console (mode 0) | 0–15 | 0–15 |
| `BACKDROP` | the register's value | that entry |
| 4bpp tile | 1–15 | `bank × 16 + pixel`, bank from the map entry |
| 8bpp tile, 8bpp bitmap, 8bpp sprite | 1–255 | the pixel value |
| 4bpp bitmap | 1–15 | `BITMAP_BANK × 16 + pixel` |
| 4bpp sprite | 1–15 | `bank × 16 + pixel`, bank from the sprite |

### Palette banks

4bpp graphics only store 16 values a pixel, so the 256 entries are split into
**16 banks of 16**: bank 0 is entries 0–15, bank 1 is 16–31, ... bank 15 is
240–255. Each tile on the map, each sprite and each 4bpp bitmap picks a
bank. The same tile drawn with two banks shows in two colour schemes: that's
how one set of tree tiles becomes summer trees and autumn trees, or one enemy
sprite comes in red and blue.

Entry 0 of every bank (entries 0, 16, 32, ...) is never shown by 4bpp
graphics, because pixel 0 is transparent. Those entries are still used by
8bpp graphics and the backdrop.

### Sharing between modes

Entries 0–15 are both the console's colours and bank 0. If you use bank 0 in
mode 1 and then switch to mode 0, the console uses your colours. Either avoid
bank 0 for game graphics, or put the console colours back before switching.
The console colours are, in order:

| Entry | Console colour | `$0RGB` |
| --- | --- | --- |
| 0 | black | `$0000` |
| 1 | red | `$0C00` |
| 2 | green | `$00C0` |
| 3 | yellow | `$0CC0` |
| 4 | blue | `$000C` |
| 5 | magenta | `$0C0C` |
| 6 | cyan | `$00CC` |
| 7 | white (light grey) | `$0CCC` |
| 8 | grey | `$0888` |
| 9 | bright red | `$0F00` |
| 10 | bright green | `$00F0` |
| 11 | bright yellow | `$0FF0` |
| 12 | light blue | `$008F` |
| 13 | bright magenta | `$0F0F` |
| 14 | bright cyan | `$00FF` |
| 15 | bright white | `$0FFF` |

## The power-on palette

At power-on (and reset) the palette is set up like a 256-colour terminal:

| Entries | Contents |
| --- | --- |
| 0–15 | The 16 console colours above |
| 16–231 | A 6×6×6 colour cube: entry `16 + 36r + 6g + b`, with r, g, b from 0 to 5 |
| 232–255 | 24 greys, from black to white |

The 6 levels of the cube are `0, 6, 8, A, D, F` (out of `F`). So "pure orange"
(r=5, g=3, b=0) is entry 16 + 180 + 18 + 0 = **214**, colour `$0FA0`.

You can use the default palette as is for quick experiments: an 8bpp bitmap
can draw with any of its entries straight away. Most programs load their own
colours.

The palette is not reset when you switch modes. Switching the Pico off and
on restores all of it. Pressing the 6502's reset button doesn't reset the
card, but both ROMs put **entries 0–15** (the console's colours) back, and
the card back in console mode; entries 16–255 keep whatever a program set.
A program that changes entries 0–15 and then returns to the console itself
should put them back, as `6502/programs/video_steps.s` does (`console_palette`).

## Effects

Because the palette is read while drawing, changing it is the cheapest
effect there is: one 2-byte write changes every pixel that uses that entry.

### Fading

To fade to black, scale each entry's R, G and B towards 0 over a few frames,
writing the new values in vertical blank. Keep the original colours in 6502
RAM, since you can't read the palette back. A routine is in
[Recipes](11-recipes.md#fade-the-palette-to-black). The intro of
`video_test.s` (`console_demo`) uses the same idea on one entry: it turns the
console's blue (entry 4) purple by raising its red one step every 4 frames,
while the text stays on screen.

### Colour cycling

Rotating a range of entries each frame (17 → 16, 18 → 17, ..., 16 → 31)
makes still pictures move: waterfalls, flowing lava, conveyor belts,
rainbows. Draw the picture once, with a range of entries in order, then just
rotate the range's colours. Scene 2 of `video_test.s` draws a diagonal
rainbow in an 8bpp bitmap using entries 144–255 and cycles them
(`cycle_palette`).

### Flashing

Changing a single entry for a frame or two (to white, say) flashes
everything drawn with it: an enemy hit, a bomb.

### Per-line changes

The copper can change palette entries part-way down the screen, so the
same entry can be a different colour on every line: sky gradients, water
tints, more than 256 colours on screen at once. See [The copper](08-copper.md).
