# 8. The copper

[← Sprites](07-sprites.md) · [Contents](README.md) · [Next: Interrupts and timing →](09-interrupts-and-timing.md)

The copper (named after the Amiga's co-processor) is a list of register
writes, each tied to a screen line. As the chip draws the picture it carries
them out, so palette entries, scroll registers, sprites and layer settings
can **change part-way down the screen, every frame, with no 6502 work at
all**.

It's the trick behind:

- sky gradients with more colours than the palette has,
- parallax: different scroll speeds for different bands of the screen,
- split screens: a scrolling game area with a fixed status bar,
- wavy, rippling pictures and text,
- reusing sprites lower down the screen (more than 64 objects).

## The list

A copper list is a series of **4-byte entries** anywhere in video RAM:

| Byte | Meaning |
| --- | --- |
| 0 | Line, 0–239. **255 ends the list.** |
| 1 | Offset, low byte |
| 2 | Offset, high byte (bits 0–3 only) |
| 3 | Value |

Each entry writes *value* to `$1F000 + offset`. The offset ranges over
`$000–$FFF`, which covers:

| Offset | Target |
| --- | --- |
| `$000–$1FF` | Palette (entry *n* at `2n` and `2n + 1`) |
| `$200–$3FF` | Sprite table (sprite *n* at `$200 + 8n`) |
| `$400–$43F` | Control registers (`$400` MODE, `$410` layer 0, `$420` layer 1, ...) |

The `COPPER` macro in [`video.inc`](examples/video.inc) writes an entry:

```asm
copper_list:
        COPPER  0, COP_PAL + 0 * 2,     $00     ; line 0:  entry 0 = $0000 (black)
        COPPER  0, COP_PAL + 0 * 2 + 1, $00
        COPPER 120, COP_PAL + 0 * 2,    $0F     ; line 120: entry 0 = $000F (blue)
        COPPER 120, COP_PAL + 0 * 2 + 1, $00
        .byte 255                                ; end
```

With `BACKDROP` = 0, this paints the top half black and the bottom half blue.

### Turning it on

1. Copy the list into video RAM.
2. Set `COPPER_ADDR` (`$1F405–$1F407`, low, middle, high) to its address.
3. Set `COPPER_CTRL` (`$1F404`) to 1.

`COPPER_CTRL` (`$1F404`) comes just before `COPPER_ADDR`, so all four bytes
can be written in one run:

```asm
        VADDR REG_COPPER_CTRL
        VPUT 1                  ; $1F404 COPPER_CTRL = on
        VPUT <$07000            ; $1F405 COPPER_ADDR
        VPUT >$07000
        VPUT ^$07000
```

## How it runs

At the start of each frame the copper goes back to the first entry at
`COPPER_ADDR`. Then, before drawing each line *l* (0–239), it carries out every
entry whose line number is ≤ *l*, in order, stopping at the first entry with a
greater line number (or at 255). So:

- **The list must be sorted by line number.** An entry for line 50 after one
  for line 100 runs at line 100.
- Several entries can share a line; they run in order before that line is
  drawn.
- Entries for line 0 run before the first line: use them to set the top of
  the screen up.
- The copper's changes **stay**: an entry that sets `HSCROLL` on line 200
  leaves it at that value, including for the top of the next frame until a
  line 0 entry sets it again. A list that changes something part-way down
  usually also sets it back at line 0.
- The copper writes to the same memory as the 6502 does. If both change the
  same register, whichever wrote last wins.

The emulator stops a list after 4,096 entries in one frame, so a list
without its 255 can't hang it.

## Patterns

### Gradient sky

One palette entry, a new colour every few lines. Sixteen shades over 240
lines is a band every 15 lines, and each band needs two entries (the two
bytes of the colour): 32 entries, 128 bytes.

```asm
; palette entry 1: blue rises 0 -> F, green 0 -> 7, red stays 0
sky:
        .repeat 16, i
        COPPER i * 15, COP_PAL + 1 * 2,     ((i / 2) << 4) | i
        COPPER i * 15, COP_PAL + 1 * 2 + 1, 0
        .endrepeat
        .byte COP_END
```

Use that entry as the backdrop, or as the colour of the sky tiles. The tile
scene of [`video_test.s`](../../6502/programs/video_test.s) goes further: its
`build_copper` computes a list at run time that gives the backdrop a new
colour on **every** one of the top 152 lines (304 entries, about 1.2 KB).

Because each line can get any of 4,096 colours, the screen can show far more
colours than 256 entries, as long as each line uses at most 256.

### Parallax bands

Change `HSCROLL` of layer 0 at the start of each band, using values the
6502 updates once a frame in the list itself:

```
line   0: layer 0 HSCROLL = far      (mountains, slow)
line  80: layer 0 HSCROLL = middle   (hills)
line 160: layer 0 HSCROLL = near     (ground, fast)
```

Each frame the 6502 rewrites the three value bytes (the 4th byte of each
entry) with new scroll positions: one `VADDR` and one `VPUT` per byte. The
copper list is data in video RAM, so changing a value is just another write.

### Split screen / status bar

Say layer 0 is a 64×32 map that scrolls, and the status bar is drawn in map
row 28 (pixel lines 224–231). From screen line 216 we want the layer
unscrolled sideways and showing map line 224, so `VSCROLL` = 224 − 216 = 8:

```asm
L0 = COP_CTRL + $10                         ; layer 0's registers
status_split:
        COPPER   0, L0 + L_HSCROLL,     0   ; the game rewrites these four
        COPPER   0, L0 + L_HSCROLL + 1, 0   ; value bytes each frame with
        COPPER   0, L0 + L_VSCROLL,     0   ; its scroll position
        COPPER   0, L0 + L_VSCROLL + 1, 0
        COPPER 216, L0 + L_HSCROLL,     0   ; status bar: no sideways scroll
        COPPER 216, L0 + L_HSCROLL + 1, 0
        COPPER 216, L0 + L_VSCROLL,     8   ; show map line 224 on screen line 216
        COPPER 216, L0 + L_VSCROLL + 1, 0
        .byte COP_END
```

The layer shows map pixel line `screen line + VSCROLL`, so any map row can
be put under any screen line this way. The game area's map rows must leave
row 28 alone, or wrap around it.

### Wavy text

Change `HSCROLL` on every line (or every few lines) by a sine table, and
move the table's starting point each frame: the layer ripples like a flag.
The title in the tile scene of `video_test.s` does this: copper entries on
lines 16–23 set layer 1's `HSCROLL`, `update_wave` rewrites their 8 value
bytes from a sine table each frame, and an entry on line 24 sets it back to 0.

### Reusing sprites

A sprite whose Y is changed by the copper below its first position is drawn
again lower down. With 64 sprites and the copper, a shooter can have more
than 64 bullets on screen as long as no more than 32 share a line.

Change Y (and X) on a line **after** the sprite's first copy has finished
drawing, or the first copy is cut short.

### Mid-screen mode changes

The copper can write `MODE` and `CONFIG` too: a layer can be a bitmap at the
top of the screen and a tile map at the bottom (by changing `CONFIG` and
`TILE_ADDR` on a line). Changing `MODE` itself part-way down is allowed but
not useful: the console picture is 640×480 and would only show in the lower
part.

## Limits

- Changes happen **between lines**, never part-way along one.
- A logical line (two VGA lines) is the smallest step.
- Each entry changes one byte; a 16-bit value (palette entry, scroll) needs
  two entries, and between them the line is never drawn, so both take effect
  together if they share a line.
- On the real chip, each copper entry costs a little of the time the chip has
  to draw that line. A few dozen entries on one line is fine; hundreds on one
  line may not be (not measured yet).

## Emulator and real chip differences

In the emulator, the copper entries for line *l* run just as line *l* starts.
On the Pico, the chip draws line *l* a little before it is shown, and runs
its copper entries just before drawing it. For the copper on its own this
makes no difference. It only matters when **the 6502** also writes the same
registers mid-frame: on the real chip, a 6502 write may land up to one line
later than it would in the emulator. Keep mid-frame 6502 writes away from
the lines where they matter, or let the copper do them.
