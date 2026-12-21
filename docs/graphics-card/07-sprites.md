# 7. Sprites

The card has **64 sprites**, each 8 to 64 pixels wide and high, drawn over
or under the layers. Sprites are shown in mode 1 while `SPRITE_CTRL`
(`$1F408`) bit 0 is 1.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`ROW8`](../appendix/l-macros.md#row8) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## The sprite table

Sprite *n* is 8 bytes at `$1F200 + 8n`:

| Offset | Name | Function |
| --- | --- | --- |
| +0, +1 | `X` | Left edge, signed 16-bit, low byte first |
| +2, +3 | `Y` | Top edge, signed 16-bit, low byte first |
| +4, +5 | `PATTERN` | Pattern address ÷ 32, low byte first |
| +6 | `ATTR` | Size, flips, depth |
| +7 | `OPTS` | Format and palette bank |

### +6 ATTR

| Bits | Function |
| --- | --- |
| 0–1 | Width: 0 = 8, 1 = 16, 2 = 32, 3 = 64 pixels |
| 2–3 | Height: 0 = 8, 1 = 16, 2 = 32, 3 = 64 pixels |
| 4 | Mirror left to right |
| 5 | Mirror top to bottom |
| 6–7 | Depth: 0 = off, 1 = behind layer 0, 2 = between the layers, 3 = in front |

With [`video.inc`](examples/video.inc): `SPR_W16 | SPR_H32 | SPR_HFLIP | SPR_FRONT`.

### +7 OPTS

| Bits | Function |
| --- | --- |
| 0 | 1 = 8bpp pattern, 0 = 4bpp |
| 1–3 | Unused, write 0 |
| 4–7 | Palette bank for a 4bpp pattern |

At power-on every sprite's table entry is 0: depth 0, off.

## Positions

`X` (0–319) and `Y` (0–239) are the sprite's top-left corner on the
screen. Values off the screen are allowed: `X` = −4 shows the right half of
an 8-wide sprite. Sprites do not wrap.

```asm
        VADDR SPR + 3 * 8 + S_X     ; sprite 3
        lda px
        sta VID_DATA
        lda px+1
        sta VID_DATA                ; X
        lda py
        sta VID_DATA
        lda py+1
        sta VID_DATA                ; Y
```

Moving one sprite takes about 50 cycles; all 64, about 3,200.

> **Note:** the screen is 320 pixels wide: write the high byte of `X` for
> any sprite that crosses `X` = 255.

To hide a sprite, set its depth to 0. A sprite with depth 0 does not count
towards the per-line limit.

## Patterns

Patterns are stored row by row, top row first:

| Format | Bytes a row | 16×16 pattern |
| --- | --- | --- |
| 4bpp | width ÷ 2; low nibble = left pixel | 128 bytes |
| 8bpp | width | 256 bytes |

> **Note:** a 16×16 pattern is 16 rows of 16 pixels, not four 8×8 tiles.

```asm
; 16-pixel rows: two ROW8s each
ship:   ROW8 0,0,0,0,0,0,0,1
        ROW8 1,0,0,0,0,0,0,0
        ROW8 0,0,0,0,0,0,1,2
        ROW8 2,1,0,0,0,0,0,0
        ; ... 14 more rows
```

A pattern starts on a 32-byte boundary. `PATTERN` holds its address ÷ 32:
`$0000` is `$00000`, `$0300` is `$06000`, `$0FFF` is `$1FFE0`.

Pixel value 0 is transparent. A 4bpp value selects entry bank × 16 +
value; an 8bpp value is the entry.

To make patterns from an image, use `6502/tools/img2sprite.py`
([Converting images to sprites](../appendix/f-building.md#converting-images-to-sprites)).

## Animation

Store the frames as patterns and change `PATTERN`. 16×16 4bpp frames are
128 bytes, 4 units of 32 apart:

```asm
        ; frame 0-7 in A; frames start at $06000 (PATTERN $0300)
        asl a
        asl a                   ; × 4
        clc
        adc #<($06000 / 32)
        tax
        VADDR SPR + 0 * 8 + S_PATTERN
        stx VID_DATA
        VPUT >($06000 / 32)     ; adds at most 28: no carry
```

## Depth

```
backdrop → depth 1 sprites → layer 0 → depth 2 sprites → layer 1 → depth 3 sprites
```

| Depth | In front of | Behind |
| --- | --- | --- |
| 1 | Backdrop | Layer 0, layer 1, depth 2 and 3 sprites |
| 2 | Layer 0, depth 1 sprites | Layer 1, depth 3 sprites |
| 3 | Everything | — |

Within one depth, the lower sprite number is in front. Between depths,
depth decides: a depth 3 sprite 40 is in front of a depth 2 sprite 1.

## Flipping

`ATTR` bit 4 mirrors left to right, bit 5 top to bottom.

```asm
        VADDR SPR + 0 * 8 + S_ATTR
        VPUT SPR_W16 | SPR_H16 | SPR_FRONT | SPR_HFLIP   ; face left
```

> **Note:** `ATTR` cannot be read back. Keep each sprite's `ATTR` in CPU
> RAM and write the whole byte.

## Per-line limit

At most **32 sprites** are drawn on one line: the 32 lowest-numbered that
touch it. Others are skipped on that line only. Sprites with depth 0 and
sprites that do not touch the line do not count.

Give important sprites low numbers. Put objects that share a line into
one wider pattern.

> **Note:** many large sprites on one line also use up the card's drawing
> time for that line ([Known issues](../appendix/i-known-issues.md#graphics-card)).

## Collisions

The card does not report collisions. Test the positions kept in CPU RAM:
two boxes overlap when each one's left edge is left of the other's right
edge, and each one's top is above the other's bottom
([Box collision test](11-recipes.md#box-collision-test)).

## Example

`init_balls` and `update_balls` in
[`6502/programs/video_test.s`](../../6502/programs/video_test.s) bounce 16
balls in palette banks 5–8, keeping positions and speeds in CPU RAM and
writing them during vertical blank.

![The balls in the tile scene](images/video_test-tiles.png)
