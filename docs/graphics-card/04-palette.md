# 4. The palette

Every pixel value, 0–255, selects one of 256 **palette entries**. Each
entry holds one of **4,096 colours**: 4 bits each of red, green and blue.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`SETPAL`](../appendix/l-macros.md#setpal), [`RGB`](../appendix/l-macros.md#rgb) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Format

The palette is at `$1F000–$1F1FF`. Entry *n* is 2 bytes at `$1F000 + 2n`,
holding the 16-bit value `$0RGB`, low byte first:

```
              first byte (even address)    second byte (odd address)
              ┌────────┬────────┐          ┌────────┬────────┐
              │ G3..G0 │ B3..B0 │          │ unused │ R3..R0 │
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

One entry, with or without the `SETPAL` macro:

```asm
        SETPAL 5, $0F80         ; entry 5 = orange

        VADDR $1F000 + 5 * 2    ; the same, by hand
        lda #$80                ; G = 8, B = 0
        sta VID_DATA
        lda #$0F                ; R = F
        sta VID_DATA
```

Consecutive entries are consecutive addresses:

```asm
        VADDR PAL + 16 * 2      ; from entry 16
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

## Output levels

The card outputs 3 bits per channel: 8 levels each of red, green and blue,
512 colours. Each 4-bit channel is rounded to the nearest level:

| Channel value | 0–1 | 2–3 | 4–5 | 6–7 | 8–9 | 10–11 | 12–13 | 14–15 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Output level | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 |

Level = ⌊(7*v* + 7) / 15⌋. Black and full brightness are exact. For
smooth gradients, step each channel by 2. The emulator shows the same
rounding.

## Colour sources

| Source | Pixel value | Palette entry |
| --- | --- | --- |
| Console (mode 0) | 0–15 | 0–15 |
| `BACKDROP` | Register value | That entry |
| 4bpp tile | 1–15 | bank × 16 + value; bank from the map entry |
| 4bpp sprite | 1–15 | bank × 16 + value; bank from the sprite's `OPTS` |
| 4bpp bitmap | 1–15 | `BITMAP_BANK` × 16 + value |
| 8bpp tile, sprite or bitmap | 1–255 | The value |

### Banks

4bpp graphics select one of **16 banks** of 16 entries: bank *b* is entries
16*b* to 16*b* + 15. The same graphics drawn with two banks appear in two
colour schemes.

> **Note:** entry 0 of each bank (0, 16, 32, …) never appears in 4bpp
> graphics, because pixel value 0 is transparent. Use entries 1–15 of a
> bank.

### Console colours

Entries 0–15 are both bank 0 and the console colours. Mode 1 graphics that
use bank 0 change the console's colours too.

| Entry | Console colour | `$0RGB` |
| --- | --- | --- |
| 0 | Black | `$0000` |
| 1 | Red | `$0C00` |
| 2 | Green | `$00C0` |
| 3 | Yellow | `$0CC0` |
| 4 | Blue | `$000C` |
| 5 | Magenta | `$0C0C` |
| 6 | Cyan | `$00CC` |
| 7 | Light grey | `$0CCC` |
| 8 | Grey | `$0888` |
| 9 | Bright red | `$0F00` |
| 10 | Bright green | `$00F0` |
| 11 | Bright yellow | `$0FF0` |
| 12 | Light blue | `$008F` |
| 13 | Bright magenta | `$0F0F` |
| 14 | Bright cyan | `$00FF` |
| 15 | White | `$0FFF` |

## The power-on palette

| Entries | Contents |
| --- | --- |
| 0–15 | Console colours |
| 16–231 | 6×6×6 colour cube: entry `16 + 36r + 6g + b`, r, g, b = 0–5 |
| 232–255 | 24 greys, black to white |

Cube levels: `0, 6, 8, A, D, F`. Example: r = 5, g = 3, b = 0 is entry
16 + 180 + 18 = **214**, `$0FA0`.

The palette is kept when the mode changes. A computer reset restores
entries 0–15 only; switching the card off and on restores all 256.

> **Note:** a program that changes entries 0–15 and returns to the console
> should restore them (as `video_steps.s` does with `console_palette`), or
> the console keeps its colours until the next reset.

## Effects

A palette write changes every pixel that uses the entry, on the next line
drawn.

| Effect | Method |
| --- | --- |
| Fade | Scale each entry's R, G and B towards 0 (or a target) over several frames, writing during vertical blank. Keep the original colours in CPU RAM ([Recipe](11-recipes.md#fade-the-palette-to-black)) |
| Colour cycling | Draw with a range of entries in order, then rotate the range's colours each frame: water, lava, rainbows ([Recipe](11-recipes.md#cycle-palette-entries)) |
| Flash | Set one entry to white for a frame or two |
| Per-line colours | Change entries part-way down the screen with the [copper](08-copper.md) |
