# 11. Recipes

[← The text console](10-console.md) · [Contents](README.md) · [Next: Emulator and tools →](12-emulator-and-tools.md)

Ready-made routines for common jobs. They are all in
[`examples/recipes.s`](examples/recipes.s), which assembles and runs as a
demo (lines and pixels on a bitmap, tile text, a moving sprite, then a
palette fade), so the code here has been run in the emulator.

![The recipes demo](images/recipes-demo.png)

All routines use [`video.inc`](examples/video.inc) and these zero-page
variables (move them to suit your program):

```asm
ptr     = $80           ; 2 bytes: source pointer
cnt     = $82           ; 2 bytes: byte count
vlo     = $84           ; 3 bytes: a video address (low, middle, high)
vmid    = $85
vhi     = $86
px      = $87           ; 2 bytes: X
py      = $89           ; 1 byte: Y
col     = $8A           ; colour / value
tmp     = $8B
tmp2    = $8C
step    = $8D
```

## Contents

- [Wait for a frame](#wait-for-a-frame)
- [Set the video address from variables](#set-the-video-address-from-variables)
- [Copy a block from 6502 RAM](#copy-a-block-from-6502-ram)
- [Fill video memory](#fill-video-memory)
- [Set one palette entry from registers](#set-one-palette-entry-from-registers)
- [Fade the palette to black](#fade-the-palette-to-black)
- [Cycle palette entries](#cycle-palette-entries)
- [Move a sprite](#move-a-sprite)
- [Box collision test](#box-collision-test)
- [Write one map column](#write-one-map-column)
- [Print text on a tile layer](#print-text-on-a-tile-layer)
- [Plot a pixel on an 8bpp bitmap](#plot-a-pixel-on-an-8bpp-bitmap)
- [Draw a horizontal line](#draw-a-horizontal-line)
- [Program skeleton](#program-skeleton)

## Wait for a frame

```asm
wait_frame:
        wai
        lda #IRQ_VBLANK
        sta VID_ACK
        rts
```

Needs `SEI`, the vblank interrupt enabled, and the VIA's interrupts off. See
[Interrupts and timing](09-interrupts-and-timing.md#waiting-for-a-frame-sei--wai).

## Set the video address from variables

`VADDR` only takes constants. For a computed address, keep it in three
zero-page bytes:

```asm
vaddr_var:
        lda vhi
        sta VID_ADDR
        lda vmid
        sta VID_ADDR
        lda vlo
        sta VID_ADDR
        rts
```

## Copy a block from 6502 RAM

Copies `cnt` bytes from `(ptr)` to the current video address. About 20
cycles a byte. `ptr` is changed.

```asm
vcopy:
        ldy #0
        ldx cnt+1               ; whole pages first
        beq @tail
@page:  lda (ptr),y
        sta VID_DATA
        iny
        bne @page
        inc ptr+1
        dex
        bne @page
@tail:  ldx cnt                 ; then the rest
        beq @done
@rest:  lda (ptr),y
        sta VID_DATA
        iny
        dex
        bne @rest
@done:  rts
```

Use:

```asm
        VADDR $00000
        lda #<tiles
        sta ptr
        lda #>tiles
        sta ptr+1
        lda #<(tiles_end - tiles)
        sta cnt
        lda #>(tiles_end - tiles)
        sta cnt+1
        jsr vcopy
```

## Fill video memory

Writes A to `cnt` bytes from the current video address: clearing maps,
bitmaps, the sprite table. About 9 cycles a byte.

```asm
vfill:
        ldx cnt+1
        beq @tail
        ldy #0
@page:  sta VID_DATA
        dey
        bne @page
        dex
        bne @page
@tail:  ldy cnt
        beq @done
@rest:  sta VID_DATA
        dey
        bne @rest
@done:  rts
```

Turning all 64 sprites off is `VADDR SPR`, `cnt` = 512, `lda #0`, `jsr vfill`.

## Set one palette entry from registers

For colours computed at run time (`SETPAL` only takes constants). Entry in
A, colour in X (`G<<4 | B`) and Y (`R`):

```asm
pal_set:
        stz tmp
        asl a
        rol tmp                 ; tmp:A = entry * 2
        pha
        lda #^PAL
        sta VID_ADDR
        lda tmp
        clc
        adc #>PAL
        sta VID_ADDR
        pla
        sta VID_ADDR            ; (<PAL is 0)
        stx VID_DATA
        sty VID_DATA
        rts
```

## Fade the palette to black

Keep the real colours in RAM (`pal_copy`, 2 bytes an entry, same format as
video memory). Call `fade_to` once a frame (or every few frames) with `step`
going from 15 (full colour) down to 0 (black); it writes every entry scaled
by `step / 15`. Going up from 0 to 15 fades in.

```asm
FADE_COUNT = 32                 ; entries 0-31

fade_to:
        VADDR PAL
        ldx #0
@e:     lda pal_copy,x          ; G<<4 | B
        pha
        and #$0f
        jsr scale               ; B
        sta tmp2
        pla
        lsr a
        lsr a
        lsr a
        lsr a
        jsr scale               ; G
        asl a
        asl a
        asl a
        asl a
        ora tmp2
        sta VID_DATA
        lda pal_copy+1,x        ; R
        and #$0f
        jsr scale
        sta VID_DATA
        inx
        inx
        cpx #FADE_COUNT * 2
        bne @e
        rts

; A (0-15) * step / 15, from a 256-byte table
scale:  sta tmp
        lda step
        asl a
        asl a
        asl a
        asl a
        ora tmp
        tay
        lda fade_table,y
        rts

fade_table:
        .repeat 16, s
        .repeat 16, v
        .byte (v * s + 7) / 15
        .endrepeat
        .endrepeat
```

32 entries take about 4,000 cycles, so fading all 256 in one frame doesn't
fit; fade the entries you use, or spread the work over two frames.

```asm
        lda #15
        sta step
@fade:  jsr wait_frame
        jsr wait_frame          ; 2 frames a step: about half a second
        jsr fade_to
        dec step
        bpl @fade
```

## Cycle palette entries

Writes `CYCLE_COUNT` colours from `cycle_src` into entries `CYCLE_FIRST`
onwards, starting at colour number `phase`. Add 1 to `phase` (wrapping at
`CYCLE_COUNT`) each frame and the colours flow along.

```asm
CYCLE_FIRST = 64
CYCLE_COUNT = 16
phase   = tmp2

cycle:
        VADDR PAL + CYCLE_FIRST * 2
        lda phase
        asl a
        tay
        ldx #CYCLE_COUNT
@e:     lda cycle_src,y
        sta VID_DATA
        lda cycle_src+1,y
        sta VID_DATA
        iny
        iny
        cpy #CYCLE_COUNT * 2
        bne :+
        ldy #0
:       dex
        bne @e
        rts
```

`CYCLE_COUNT` can be up to 127 (Y counts bytes).

## Move a sprite

Sprite number in A (0–63), X in `px` (16-bit), Y in `py` (0–255):

```asm
sprite_xy:
        asl a
        asl a
        asl a                   ; sprite * 8: carry set for sprites 32-63
        ldx #^SPR
        stx VID_ADDR
        ldx #>SPR
        bcc :+
        inx                     ; sprites 32-63 are in the next page
:       stx VID_ADDR
        sta VID_ADDR            ; <SPR is 0
        lda px
        sta VID_DATA
        lda px+1
        sta VID_DATA
        lda py
        sta VID_DATA
        stz VID_DATA            ; Y high byte
        rts
```

For sprites that go above the top of the screen, make `py` 16-bit too and
write its high byte instead of 0.

## Box collision test

Do two boxes overlap? Carry set if they do. 8-bit coordinates, so use
screen X ÷ 2 for objects that cross the whole 320-pixel width, and keep
`x + width` below 256.

```asm
ax = $90        ; box A: x, y, width, height
ay = $91
aw = $92
ah = $93
bx = $94        ; box B
by = $95
bw = $96
bh = $97

collide:
        lda bx                  ; bx + bw > ax ?
        clc
        adc bw
        cmp ax
        bcc @no
        beq @no
        lda ax                  ; ax + aw > bx ?
        clc
        adc aw
        cmp bx
        bcc @no
        beq @no
        lda by                  ; by + bh > ay ?
        clc
        adc bh
        cmp ay
        bcc @no
        beq @no
        lda ay                  ; ay + ah > by ?
        clc
        adc ah
        cmp by
        bcc @no
        beq @no
        sec
        rts
@no:    clc
        rts
```

Make the boxes a little smaller than the sprites so near misses don't count.

## Write one map column

For scrolling through a level wider than the map
([Tiles and tile maps](05-tiles-and-maps.md#scrolling-further-than-the-map)).
Writes 30 map entries from `(ptr)` (2 bytes each, top to bottom) into
column A of a 64-wide map at `MAP`:

```asm
MAP     = $04000

map_column:
        and #63
        asl a                   ; column * 2
        sta vlo
        lda #>MAP
        sta vmid
        lda #^MAP
        sta vhi
        ldy #0
@row:   jsr vaddr_var
        lda (ptr),y
        sta VID_DATA
        iny
        lda (ptr),y
        sta VID_DATA
        iny
        lda vlo                 ; next row: + 64 * 2 = 128 bytes
        clc
        adc #128
        sta vlo
        bcc :+
        inc vmid
:       cpy #30 * 2
        bne @row
        rts
```

`MAP` must start on a 256-byte boundary (its low byte is assumed 0). About
2,000 cycles.

## Print text on a tile layer

Prints the zero-terminated string at `(ptr)` on a 64-wide map at `MAP`, at
column X, row Y, in palette bank A. Assumes the font's tile number is the
character code (tile 65 is "A").

```asm
print_tiles:
        asl a
        asl a
        asl a
        asl a
        sta col                 ; bank << 4 = the entry's high byte
        stz vmid                ; address = MAP + row * 128 + column * 2
        tya
        lsr a
        ror vmid                ; row * 128: high = row / 2, low = (row & 1) << 7
        sta tmp
        txa
        asl a                   ; column * 2
        ora vmid
        sta vlo
        lda tmp
        clc
        adc #>MAP
        sta vmid
        lda #^MAP
        sta vhi
        jsr vaddr_var
        ldy #0
@c:     lda (ptr),y
        beq @done
        sta VID_DATA            ; tile number low byte = character
        lda col
        sta VID_DATA            ; bank; tile number bits 8-9 = 0
        iny
        bne @c
@done:  rts
```

For a 32-wide map, the row step is 64 bytes instead of 128. To turn the 1-bit
TMS9918 font into tiles, see `expand_font` in
[`6502/programs/video_test.s`](../../6502/programs/video_test.s).

## Plot a pixel on an 8bpp bitmap

Colour `col` at (`px`, `py`) on an 8bpp bitmap at `BITMAP`. The start of each
row (`BITMAP + y × 320`) comes from three 240-byte tables, so there's no
multiplication. About 60 cycles.

```asm
BITMAP  = $08000

plot8:
        ldx py
        lda px
        clc
        adc row_lo,x
        sta tmp
        lda px+1
        adc row_mid,x
        tay
        lda row_hi,x
        adc #0
        sta VID_ADDR            ; bank
        sty VID_ADDR
        lda tmp
        sta VID_ADDR
        lda col
        sta VID_DATA
        rts

row_lo:  .repeat 240, r
         .byte <(BITMAP + r * 320)
         .endrepeat
row_mid: .repeat 240, r
         .byte >(BITMAP + r * 320)
         .endrepeat
row_hi:  .repeat 240, r
         .byte ^(BITMAP + r * 320)
         .endrepeat
```

## Draw a horizontal line

`cnt` pixels of colour `col` from (`px`, `py`), using the auto-increment
after the first pixel. About 9 cycles a pixel after the first.

```asm
hline8:
        jsr plot8               ; sets the address and the first pixel
        lda cnt
        bne :+
        dec cnt+1
:       dec cnt                 ; one pixel done
        lda col
        jmp vfill
```

A filled rectangle is one `hline8` per row.

## Program skeleton

A starting point for a mode 1 program:

```asm
.setcpu "65C02"
.include "video.inc"

.segment "CODE"
start:
        sei
        ldx #$ff
        txs
        lda #$7f
        sta $800E               ; VIA interrupts off (see chapter 9)

        VADDR REG_MODE          ; screen off while loading: console mode,
        VPUT 0                  ; no interrupts yet
        VPUT 0
        VPUT 0

        ; load palette, tiles, maps, sprite patterns, copper list ...
        ; set up layers and sprites ...

        VADDR REG_MODE
        VPUT 1                  ; MODE
        VPUT 0                  ; BACKDROP
        VPUT IRQ_VBLANK         ; IRQ_ENABLE
        lda #$ff
        sta VID_ACK

main:   jsr wait_frame
        ; 1. write what's visible: scroll, sprite positions, palette
        ; 2. then game logic, preparing the next frame's values in RAM
        bra main
```
