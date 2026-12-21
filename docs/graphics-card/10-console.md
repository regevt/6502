# 10. The text console

Every byte written to `$8800` is a character, a control character or part
of an escape sequence. The console is shown in mode 0; it keeps running in
mode 1.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

| | |
| --- | --- |
| Picture | 640×480, 16 colours (palette entries 0–15) |
| Text | 80×30 characters of 8×16 pixels; rows and columns numbered from 1 in escape codes |
| At power-on | White on blue, cursor on, auto-wrap on, jump scrolling |
| Input buffer | 8,192 writes |

```asm
        lda #'A'
        sta $8800
```

The ROM output routines (`ECHO`, BASIC's `PRINT`) write here.

> **Note:** the card draws each character as it arrives; scrolling takes
> longest. Bytes wait in the input buffer, so the CPU never waits, and
> later writes to the other ports are carried out in order after them.
> Text can appear on screen shortly after the CPU has written it.

## Control characters

| Code | Name | Action |
| --- | --- | --- |
| `$07` | BEL | Nothing (the card has no sound) |
| `$08` | BS | Cursor left and erase the character; at column 1, to the end of the row above |
| `$09` | TAB | Cursor right 4 columns, stopping at the last column |
| `$0A` | LF | Cursor down; at the bottom row, scroll up. The column is unchanged |
| `$0D` | CR | Cursor to column 1 |
| `$11` | | Cursor up |
| `$12` | | Cursor down |
| `$13` | | Cursor right |
| `$14` | | Cursor left |
| `$1B` | ESC | Start an escape sequence |

All other codes are drawn as characters from the font.

## Escape sequences

A sequence is `ESC [`, up to six decimal parameters separated by `;`, and
a final character. A missing parameter is 0. A sequence that does not
start with `ESC [` is ignored.

### Cursor

| Sequence | Action |
| --- | --- |
| `ESC[nA` | Cursor up *n* rows (default 1) |
| `ESC[nB` | Cursor down *n* rows |
| `ESC[nC` | Cursor right *n* columns |
| `ESC[nD` | Cursor left *n* columns |
| `ESC[nE` | Cursor down *n* rows, to column 1 |
| `ESC[nF` | Cursor up *n* rows, to column 1 |
| `ESC[r;cH` | Cursor to row *r*, column *c* (default 1, 1) |
| `ESC[s` | Save the cursor position |
| `ESC[u` | Restore the saved position |
| `ESC[?25h`, `ESC[?25l` | Show, hide the cursor |

### Erasing and scrolling

| Sequence | Action |
| --- | --- |
| `ESC[0K` | Erase from the cursor to the end of the row |
| `ESC[1K` | Erase from the start of the row to the cursor |
| `ESC[2K` | Erase the row |
| `ESC[0J` | Erase from the cursor to the end of the screen |
| `ESC[1J` | Erase from the start of the screen to the cursor |
| `ESC[2J` | Clear the screen and home the cursor |
| `ESC[nS` | Scroll up *n* rows (default 1) |
| `ESC[?4h`, `ESC[?4l` | Smooth, jump scrolling |

Erasing fills with the background colour.

### Colours

`ESC[n;n;…m` applies each parameter in turn:

| Parameter | Action |
| --- | --- |
| 0 | White on black, bold off |
| 1 | Bold: codes 30–36 select the bright colours |
| 7 | Swap foreground and background |
| 22 | Bold off |
| 30–36 | Foreground colour 0–6 |
| 37 | Foreground white (15) |
| 38;5;*n* | Foreground colour *n* (0–15) |
| 39 | Foreground white |
| 40–46 | Background colour 0–6 |
| 47 | Background white (15) |
| 48;5;*n* | Background colour *n* (0–15) |
| 49 | Background black |
| 90–96 | Foreground colour 8–14 |
| 100–106 | Background colour 8–14 |

Colour numbers are palette entries ([Console colours](04-palette.md#console-colours)).

## Extended commands

```
ESC [ Z cmd ; arg ; … Z        decimal arguments
ESC [ z cmd ; arg ; … Z        hexadecimal arguments
```

Coordinates are pixels, (0, 0) top left, up to (639, 479). Colours are
0–15; where a colour argument is optional, the foreground colour is used.

### Text and screen

| Command | Arguments | Action |
| --- | --- | --- |
| 0 | *char* | Write character code *char* at the cursor, even a control code |
| 1 | *value* | Sound: does nothing |
| 2 | *colour* | Set the foreground colour |
| 3 | *colour* | Set the background colour |
| 4 | *x1*; *y1*; *x2*; *y2*; *len* | Copy *len* pixels from (*x1*, *y1*) to (*x2*, *y2*), in reading order |
| 5 | *x*; *y*; *byte*; *len* | Fill *len* pixels from (*x*, *y*) with *byte* (2 pixels: high and low nibble) |
| 6 | *lines* | Scroll the picture up *lines* pixels |
| 7 | *pixels* | Scroll the picture left *pixels* pixels |

### Double buffering

| Command | Arguments | Action |
| --- | --- | --- |
| 8 | | Copy the shown picture to the drawing buffer |
| 9 | | Show the drawing buffer at the next frame |
| 10 | *mode* | Enable double buffering. *mode* 1: command 9 swaps the buffers; 0 or absent: command 9 copies |
| 11 | | Disable double buffering |

With double buffering on, drawing goes to a hidden picture, shown with
command 9. It affects mode 0 only.

### Drawing

| Command | Arguments | Action |
| --- | --- | --- |
| 20 | *x*; *y* | Pixel in the foreground colour |
| 21 | *x*; *y*; *char* | Character at a pixel position |
| 22 | *x1*; *y1*; *x2*; *y2* [; *colour*] | Line |
| 23 | *x*; *y*; *w*; *h* [; *colour*] | Rectangle |
| 24 | *x*; *y*; *w*; *h* [; *colour*] | Filled rectangle |
| 25 | *x*; *y*; *r* [; *colour*] | Circle |
| 26 | *x*; *y*; *r* [; *colour*] | Filled circle |
| 27 | *x*; *y*; *w*; *h*; *r* | Rounded rectangle, foreground colour |
| 28 | *x*; *y*; *w*; *h*; *r* | Filled rounded rectangle, foreground colour |

Example: a filled red circle of radius 50 at the centre:

```
ESC[Z26;320;240;50;1Z
```

### Console sprites and tiles

Positions are sent with 1000 added (`x + 1000`, `y + 1000`), so they can
be negative.

| Command | Arguments | Action |
| --- | --- | --- |
| 12 | *n*; *w*; *h* | Load sprite *n* (0–31), *w* = 16 or 32 pixels, *h* = 1–255 rows. Followed by *w* × *h* data bytes |
| 13 | *n*; *x*; *y*; *erase* | Draw sprite *n*; *erase* ≠ 0 removes it from its old position first |
| 14 | *n* | Erase sprite *n*, restoring the picture under it |
| 15 | *n*; *x*; *y* | Move sprite *n* |
| 16 | *n* | Hide sprite *n* |
| 17 | | Redraw all sprites |
| 18 | *n*; *w*; *h* | Load tile *n* (0–31); data bytes follow as for sprites |
| 19 | *n*; *x*; *y* | Draw tile *n* |

Data bytes are one pixel each, in RGB332; `$FB` is transparent.

Console sprites are painted into the console picture. They are unrelated
to the video chip's [sprites](07-sprites.md):

| | Console sprites | Video chip sprites |
| --- | --- | --- |
| Mode | 0 | 1 |
| Number | 32 | 64 |
| Size | 16 or 32 × 1–255 | 8–64 × 8–64 |
| Colours | 16 + transparent | 15 or 255 + transparent |
| Moving | One escape sequence; the card restores the picture under it | 4 register writes |

## Console and video chip together

| | |
| --- | --- |
| Text in mode 1 | The console draws into its own picture, shown when `MODE` returns to 0 |
| Text over mode 1 graphics | Use a tile layer and a font ([Text on a tile layer](05-tiles-and-maps.md#text-on-a-tile-layer)) |
| Colours | Entries 0–15 are shared with bank 0 |
| Vertical blank interrupt | Raised in mode 0 too |

```asm
        ; mode 1 title screen shown; wait for a key, then return to text
        jsr wait_key
        jsr wait_frame
        VADDR REG_MODE
        VPUT 0                  ; console
        ; restore entries 0-15 if the title changed them, then print
```
