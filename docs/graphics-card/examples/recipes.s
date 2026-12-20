; recipes.s - the routines from docs/graphics-card/11-recipes.md.
;
; Copy the ones you need into your program. Zero page $80-$8F is used for
; their variables (change the addresses to suit). The `demo` at the end runs
; several of them, so this file also assembles and runs as a test.
.setcpu "65C02"
.include "video.inc"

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

.segment "CODE"
        jmp start               ; the demo at the end; the routines come first

; ================================================================ basics

; Wait for the next vertical blank (SEI + WAI; see chapter 9).
wait_frame:
        wai
        lda #IRQ_VBLANK
        sta VID_ACK
        rts

; Set the video address from vlo/vmid/vhi.
vaddr_var:
        lda vhi
        sta VID_ADDR
        lda vmid
        sta VID_ADDR
        lda vlo
        sta VID_ADDR
        rts

; Copy cnt bytes from (ptr) to the current video address.
; About 20 cycles a byte.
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

; Write A to cnt bytes from the current video address.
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

; ================================================================ palette

; Set palette entry A to the colour X = G<<4 | B, Y = R.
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

; Fade the palette to black.
; pal_copy holds the original colours (2 bytes each, as in video memory) for
; entries 0 to FADE_COUNT-1. Call fade_to with step = 15 (full colour) down
; to 0 (black), once a frame; it writes entry * step / 15 for each channel.
FADE_COUNT = 32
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

; A (0-15) * step / 15, by table lookup: fade_table[step * 16 + A].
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

; Rotate palette entries FIRST..FIRST+COUNT-1 by one place (colour cycling).
; cycle_src holds the colours (2 bytes each); phase (0..COUNT-1) is the start.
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

; ================================================================ sprites

; Move sprite A to (px, py): px is 16-bit, py is 8-bit (0-255).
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

; Box collision: do boxes A and B overlap? Carry set if they do.
; Boxes are 8-bit: ax, ay, aw, ah and bx, by, bw, bh (screen X / 2 if you
; need the full 320 width).
ax = $90
ay = $91
aw = $92
ah = $93
bx = $94
by = $95
bw = $96
bh = $97
collide:
        ; overlap in X: ax < bx + bw  and  bx < ax + aw
        lda bx
        clc
        adc bw
        cmp ax                  ; bx + bw > ax ?
        bcc @no
        beq @no
        lda ax
        clc
        adc aw
        cmp bx                  ; ax + aw > bx ?
        bcc @no
        beq @no
        ; same in Y
        lda by
        clc
        adc bh
        cmp ay
        bcc @no
        beq @no
        lda ay
        clc
        adc ah
        cmp by
        bcc @no
        beq @no
        sec
        rts
@no:    clc
        rts

; ================================================================ tiles

; Write one column of a 64-wide map: entries from (ptr), 30 rows, into map
; column A of the map at MAP (a constant here).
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

; Print the zero-terminated string at (ptr) on a 64-wide map at MAP, at
; column X, row Y, with palette bank A (0-15). Tile number = character code.
print_tiles:
        asl a
        asl a
        asl a
        asl a
        sta col                 ; bank << 4 = the entry's high byte
        ; address = MAP + (row * 64 + column) * 2 = MAP + row * 128 + column * 2
        stz vmid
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
        sta VID_DATA            ; bank, tile number bits 8-9 = 0
        iny
        bne @c
@done:  rts

; ================================================================ bitmaps

; Plot one pixel of colour `col` at (px, py) on an 8bpp bitmap at BITMAP.
; address = BITMAP + py * 320 + px; row starts come from three tables.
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

; Draw a horizontal line of colour `col` from (px, py), cnt pixels long.
hline8:
        jsr plot8               ; sets the address and the first pixel
        lda cnt
        bne :+
        dec cnt+1
:       dec cnt                 ; one pixel done
        lda col
        jmp vfill

; ================================================================ demo

; A short run of the recipes: an 8bpp bitmap with lines and pixels, text on
; layer 1, a sprite, then a fade of palette entries 0-31.
start:
        sei
        ldx #$ff
        txs
        lda #$7f
        sta $800E

        ; bitmap: clear 76,800 bytes at BITMAP
        VADDR BITMAP
        lda #<76800             ; 76,800 = 65,536 + $2C00
        sta cnt
        lda #>76800
        sta cnt+1
        lda #0
        jsr vfill               ; $2C00 bytes...
        lda #0
        jsr vfill_64k           ; ...and 65,536 more

        ; layer 0 = 8bpp bitmap at BITMAP
        VADDR LAYER0
        VPUT LAYER_ON | LAYER_BITMAP8
        VPUT 0
        VPUT 0
        VPUT 0
        VPUT <BITMAP
        VPUT >BITMAP
        VPUT ^BITMAP

        ; 30 horizontal lines in colours from the colour cube
        lda #20
        sta py
@lines: stz px+1
        lda #40
        sta px
        lda #240
        sta cnt
        stz cnt+1
        lda py
        sta col                 ; colour = the row number: cube colours
        jsr hline8
        lda py
        clc
        adc #6
        sta py
        cmp #200
        bcc @lines

        ; a diagonal of single pixels in white (entry 15)
        lda #15
        sta col
        stz py
@diag:  lda py
        sta px
        stz px+1
        jsr plot8
        inc py
        lda py
        cmp #240
        bne @diag

        ; text on layer 1: font tiles = solid blocks for the demo
        ; (tiles 1-127 = 32 bytes of $FF: a block in colour 15; tile 0 stays
        ; empty so the rest of the map, all 0, is transparent)
        VADDR $00020
        lda #<(127 * 32)
        sta cnt
        lda #>(127 * 32)
        sta cnt+1
        lda #$FF
        jsr vfill
        VADDR LAYER1
        VPUT LAYER_ON | LAYER_TILE4 | MAP_W64 | MAP_H32
        VPUT <MAP
        VPUT >MAP
        VPUT ^MAP
        VPUT 0
        VPUT 0
        VPUT 0
        lda #<message
        sta ptr
        lda #>message
        sta ptr+1
        ldx #2                  ; column
        ldy #27                 ; row
        lda #1                  ; bank 1: colour 15 = entry 31
        jsr print_tiles
        lda #31
        ldx #$F0                ; G=F B=0
        ldy #$0F                ; R=F -> yellow
        jsr pal_set

        ; sprite 0: an 8x8 block (tile 1's data) in front
        VADDR SPR
        VPUT16 0
        VPUT16 0
        VPUT16 1                ; pattern at $00020
        VPUT SPR_W8 | SPR_H8 | SPR_FRONT
        VPUT $20                ; bank 2: colour 15 = entry 47
        SETPAL 47, $0F0F
        VADDR REG_MODE
        VPUT 1
        VPUT 0
        VPUT IRQ_VBLANK
        VADDR REG_SPRITE_CTRL
        VPUT 1
        lda #$ff
        sta VID_ACK

        ; move the sprite along the diagonal for 120 frames
        stz tmp2
@move:  jsr wait_frame
        lda tmp2
        sta px
        stz px+1
        sta py
        lda #0
        jsr sprite_xy
        inc tmp2
        lda tmp2
        cmp #120
        bne @move

        ; save entries 0-31 and fade them out over 16 frames
        ldx #0
@save:  lda def_pal,x
        sta pal_copy,x
        inx
        cpx #FADE_COUNT * 2
        bne @save
        lda #15
        sta step
@fade:  jsr wait_frame
        jsr wait_frame
        jsr fade_to
        dec step
        bpl @fade
@end:   jsr wait_frame
        bra @end

; Fill 65,536 bytes from the current video address with A.
vfill_64k:
        ldx #0
        ldy #0
:       sta VID_DATA
        dey
        bne :-
        dex
        bne :-
        rts

message: .byte "RECIPES", 0

; The power-on colours of entries 0-31, for the fade demo.
def_pal:
        RGB $0000
        RGB $0C00
        RGB $00C0
        RGB $0CC0
        RGB $000C
        RGB $0C0C
        RGB $00CC
        RGB $0CCC
        RGB $0888
        RGB $0F00
        RGB $00F0
        RGB $0FF0
        RGB $008F
        RGB $0F0F
        RGB $00FF
        RGB $0FFF
        .repeat 15
        RGB $0000
        .endrepeat
        RGB $0FF0               ; 31: the yellow text

.segment "BSS"
pal_copy:  .res FADE_COUNT * 2
cycle_src: .res CYCLE_COUNT * 2
