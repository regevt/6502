# 7. Sprites

[← Bitmaps](06-bitmaps.md) · [Contents](README.md) · [Next: The copper →](08-copper.md)

Sprites are pictures the chip draws at any position, over or under the
layers, without changing the layers: moving one costs a few register writes,
and the background behind it never needs redrawing. The card has **64
sprites**, each from 8×8 up to 64×64 pixels.

Sprites only show in mode 1, and only while `SPRITE_CTRL` (`$1F408`) bit 0
is 1.

## The sprite table

Sprite *n* has 8 bytes at `$1F200 + 8n`:

| Offset | Name | Meaning |
| --- | --- | --- |
| +0, +1 | X | Left edge, signed 16-bit (−32768 to 32767), low byte first |
| +2, +3 | Y | Top edge, signed 16-bit |
| +4, +5 | PATTERN | Pattern address ÷ 32, low byte first |
| +6 | ATTR | Size, flips and depth (below) |
| +7 | OPTS | bit 0: 8bpp pattern. bits 4–7: palette bank for 4bpp |

`ATTR`:

| Bits | Meaning | Values |
| --- | --- | --- |
| 0–1 | Width | 0 = 8, 1 = 16, 2 = 32, 3 = 64 pixels |
| 2–3 | Height | 0 = 8, 1 = 16, 2 = 32, 3 = 64 pixels |
| 4 | Horizontal flip | mirror left-to-right |
| 5 | Vertical flip | mirror top-to-bottom |
| 6–7 | Depth | 0 = **off**, 1 = behind layer 0, 2 = between the layers, 3 = in front |

With [`video.inc`](examples/video.inc): `SPR_W16 | SPR_H32 | SPR_HFLIP | SPR_FRONT`.

Width and height are separate, so a sprite can be 8×32 (a laser), 64×16 (a
platform) and so on.

At power-on every byte is 0, so every sprite is off (depth 0).

## Positions

X and Y are in screen pixels (0–319, 0–239) for the sprite's top-left
corner. They are signed and can be off the screen: X = −8 puts an 8-wide
sprite just off the left edge, X = −4 shows its right half. A sprite moves
smoothly on and off any edge. Sprites **don't wrap** around the screen.

To hide a sprite, either set its depth to 0 or move it off screen. Setting
the depth is one write and doesn't count against the per-line limit.

Writing a position from a 16-bit variable:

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

That's 4 data writes plus the address, about 50 cycles. Moving all 64
sprites every frame costs about 3,200 cycles, a tenth of a frame.

If a sprite never needs X above 255 or below 0 you can write just the low
byte, but the screen is 320 wide: use the high byte for anything that
travels the full width.

## Patterns

A pattern is stored row by row, top row first, in the same format as tiles:

- **4bpp**: `width ÷ 2` bytes a row, the low nibble is the left pixel. A
  16×16 pattern is 128 bytes.
- **8bpp**: `width` bytes a row. A 16×16 pattern is 256 bytes.

Note this is **not** the GBA's layout of 8×8 blocks: a 16×16 pattern is 16
rows of 8 bytes, not four tiles. The `ROW8` macro writes 8 pixels (4 bytes),
so a 16-pixel row is two `ROW8`s on a line:

```asm
ship:   ROW8 0,0,0,0,0,0,0,1   ; then the right half of row 0:
        ROW8 1,0,0,0,0,0,0,0
        ROW8 0,0,0,0,0,0,1,2
        ROW8 2,1,0,0,0,0,0,0
        ; ...14 more rows
```

The pattern's address must be a multiple of 32, and PATTERN holds the
address ÷ 32. So 0 means `$00000`, 1 means `$00020`, `$0300` means `$06000`,
and the whole 128 KB can be reached (`$0FFF` = `$1FFE0`).

Pixel value 0 is transparent. In 4bpp, colours come from palette entries
`bank × 16 + value`, with the bank from `OPTS` bits 4–7. In 8bpp, the value is
the palette entry and the bank is ignored.

## Animation

To animate a sprite, store all the frames as patterns and change PATTERN:
one or two writes per frame instead of copying pixels. A 16×16 4bpp frame is
128 bytes = 4 units of 32, so frames stored one after another are 4 apart:

```asm
        ; frame number 0-7 in A; the walk cycle starts at $06000 (PATTERN $0300)
        asl a
        asl a                   ; × 4 (128 bytes per frame)
        clc
        adc #<($06000 / 32)
        tax
        VADDR SPR + 0 * 8 + S_PATTERN
        stx VID_DATA
        VPUT >($06000 / 32)     ; frames 0-7 add at most 28: the low byte can't carry
```

## Depth

Each sprite has one of three depths. On every line the chip draws, back to
front:

```
backdrop → depth 1 sprites → layer 0 → depth 2 sprites → layer 1 → depth 3 sprites
```

- **Depth 3 (front)**: over everything. Players, bullets, mouse pointers.
- **Depth 2 (middle)**: over the back layer, under the front layer. A
  character that walks behind foreground pillars or through tall grass on
  layer 1.
- **Depth 1 (behind)**: only visible where layer 0 is transparent. Stars
  that show through holes in a background, or a sun behind hills.

Between sprites of the same depth, the **lower number is on top**. Give the
player sprite 0 so it is never covered by an enemy, or the mouse pointer
sprite 0 so it is above everything.

Sprites at different depths don't cover each other in number order: a depth 3
sprite 40 is above a depth 2 sprite 1.

## Flipping

`ATTR` bit 4 mirrors the sprite left-to-right; bit 5 top-to-bottom. A
character facing left and right needs only one set of patterns:

```asm
        ; face left: set the flip bit, keep the rest
        VADDR SPR + 0 * 8 + S_ATTR
        VPUT SPR_W16 | SPR_H16 | SPR_FRONT | SPR_HFLIP
```

Since you can't read `ATTR` back, keep each sprite's `ATTR` in 6502 RAM and
write the whole byte.

## Palette banks for sprites

With 4bpp patterns, the 16 banks let one pattern appear in different colours
(the balls in `video_test.s` use banks 5–8, `ball_bank`). A common plan:

| Banks | For |
| --- | --- |
| 0 | console colours (leave alone if you switch modes) |
| 1–7 | background tiles |
| 8–15 | sprites |

There's no rule; the chip doesn't care which banks layers or sprites use.

## The per-line limit

The chip shows at most **32 sprites on one line**. If more than 32 sprites
touch a line, the 32 with the lowest numbers are drawn on that line and the
rest are not (only on that line: they reappear where fewer overlap). So:

- give important sprites low numbers;
- if many sprites line up horizontally (a row of invaders), make some of
  them wider sprites with several objects in one pattern.

Sprites with depth 0 and sprites that don't touch the line don't count.

> On the real chip, the time to draw a line is also limited. Many large
> sprites on one line (32 sprites of 64 pixels = 2,048 pixels, plus both
> layers) may take longer than the chip has. This hasn't been measured yet;
> see [Limits and troubleshooting](14-limits-and-troubleshooting.md).

## Collisions

The card can't tell you when sprites touch: it is write-only. Check
collisions on the 6502 with the positions you keep in RAM: two boxes overlap
when each one's left edge is left of the other's right edge, and the same
for top and bottom. See [Recipes](11-recipes.md#box-collision-test).

## A complete example

Sixteen bouncing balls with different colours: see `init_balls` and
`update_balls` in [`6502/programs/video_test.s`](../../6502/programs/video_test.s). It
keeps X, Y and the speeds in 6502 RAM, updates them each frame, and writes
the 16 sprite positions in vertical blank.

![The balls in the tile scene](images/video_test-tiles.png)
