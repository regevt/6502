# 8. The copper

The copper (after the Amiga's co-processor of that name) is a list of
one-byte writes into video memory, each tied to a screen line. The card carries them out as it draws the frame, so palette
entries, scroll registers, sprites and layer settings change part-way down
the screen without CPU time.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`COPPER`](../appendix/l-macros.md#copper) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## List format

A list is a sequence of 4-byte entries anywhere in video RAM:

| Byte | Function |
| --- | --- |
| 0 | Line, 0–239. **255 ends the list** |
| 1 | Offset, low byte |
| 2 | Offset, high byte (bits 0–3) |
| 3 | Value |

Each entry writes *value* to `$1F000 + offset`:

| Offset | Target |
| --- | --- |
| `$000–$1FF` | Palette: entry *n* at `2n`, `2n + 1` |
| `$200–$3FF` | Sprite table: sprite *n* at `$200 + 8n` |
| `$400–$43F` | Control registers: `$400` MODE, `$410` layer 0, `$420` layer 1 |

The `COPPER` macro writes an entry:

```asm
copper_list:
        COPPER   0, COP_PAL + 0 * 2,     $00     ; line 0: entry 0 = $0000
        COPPER   0, COP_PAL + 0 * 2 + 1, $00
        COPPER 120, COP_PAL + 0 * 2,     $0F     ; line 120: entry 0 = $000F
        COPPER 120, COP_PAL + 0 * 2 + 1, $00
        .byte COP_END                             ; 255
```

With `BACKDROP` = 0 this shows black above line 120 and blue below.

## Enabling the copper

1. Copy the list into video RAM.
2. Write its address to `COPPER_ADDR` (`$1F405–$1F407`, low first).
3. Write 1 to `COPPER_CTRL` (`$1F404`).

```asm
        VADDR REG_COPPER_CTRL
        VPUT 1                  ; $1F404 COPPER_CTRL
        VPUT <$07000            ; $1F405 COPPER_ADDR
        VPUT >$07000
        VPUT ^$07000
```

## Operation

At the start of each frame the copper returns to the first entry. Before
drawing line *l*, it carries out, in order, every entry with a line number
≤ *l*, and stops at the first entry with a greater line number or at 255.

- **Entries must be sorted by line.** An entry for line 50 placed after
  one for line 100 runs at line 100.
- Several entries can share a line. All run before the line is drawn, so
  both bytes of a 16-bit value change together.
- Line 0 entries run before the first line.
- **Changes persist** until something writes the location again, into the
  next frame. A list that changes a register part-way down normally resets
  it at line 0.
- The CPU writes the same memory. The last write wins.

> **Note:** a list without the 255 continues into whatever follows it.

## Uses

### Gradient

```asm
; entry 1: blue 0 -> F, green 0 -> 7, red 0; a new shade every 15 lines
sky:
        .repeat 16, i
        COPPER i * 15, COP_PAL + 1 * 2,     ((i / 2) << 4) | i
        COPPER i * 15, COP_PAL + 1 * 2 + 1, 0
        .endrepeat
        .byte COP_END
```

Use entry 1 as the backdrop or in the sky tiles. Each line can show up to
256 colours, and every line can use different ones. The tile scene of
`video_test.s` (`build_copper`) gives the backdrop a new colour on each of
its top 152 lines: 304 entries.

### Parallax bands

```
line   0: layer 0 HSCROLL = far      (slow)
line  80: layer 0 HSCROLL = middle
line 160: layer 0 HSCROLL = near     (fast)
```

Each frame the CPU rewrites the value bytes (byte 3 of each entry) with
the new scroll positions.

### Split screen

Layer 0 is a scrolling 64×32 map with a status line in map row 28 (map
lines 224–231). From screen line 216, the layer is unscrolled sideways and
shows map line 224: `VSCROLL` = 224 − 216 = 8.

```asm
L0 = COP_CTRL + $10                         ; layer 0's registers
status_split:
        COPPER   0, L0 + L_HSCROLL,     0   ; rewritten each frame
        COPPER   0, L0 + L_HSCROLL + 1, 0   ; with the game's scroll
        COPPER   0, L0 + L_VSCROLL,     0
        COPPER   0, L0 + L_VSCROLL + 1, 0
        COPPER 216, L0 + L_HSCROLL,     0   ; status line: no sideways scroll
        COPPER 216, L0 + L_HSCROLL + 1, 0
        COPPER 216, L0 + L_VSCROLL,     8   ; map line 224 on screen line 216
        COPPER 216, L0 + L_VSCROLL + 1, 0
        .byte COP_END
```

A layer shows map line `screen line + VSCROLL`.

### Wave

Set `HSCROLL` on each line from a sine table and move the table's start
each frame. The title of `video_test.s` does this on lines 16–23
(`update_wave`) and resets the scroll on line 24.

### Reusing sprites

Changing a sprite's `Y` on a line below its first appearance draws it
again further down. With the copper, more than 64 objects can be on screen,
32 per line.

> **Note:** change `Y` only after the sprite's first copy has finished
> drawing, or that copy is cut short.

### Layer changes

The copper can write `CONFIG` and `TILE_ADDR`: a layer can be a bitmap at
the top and a tile map below.

## Limits

| | |
| --- | --- |
| Granularity | Between logical lines only |
| Entry | One byte |
| Entries per line | A few dozen; each one costs drawing time on that line |
| Emulator | Stops a list after 4,096 entries in one frame |

The card draws each line shortly before it is shown and runs its copper
entries just before drawing it, so copper changes land on their line
exactly. A CPU write made at the same moment can land up to two lines
later on VGA ([Raster interrupts](09-interrupts-and-timing.md#raster-interrupts)).
