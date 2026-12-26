.setcpu "65C02"

.include "../boot/hardware/video.inc"

; globals
PX = $90

.segment "CODE"
start:
        sei
        cld
        ldx #$ff
        txs
        lda #$7f                ; VIA: disable every interrupt source
        sta VIA_IER

        lda #0
        sta PX
        sta PX+1
        ; colours: bank 1, entries 1-3 (entry 16 is bank 1's transparent 0)
        VADDR PAL + 17 * 2
        VPUT16 $0F00            ; 17 red
        VPUT16 $0FF0            ; 18 yellow
        VPUT16 $0FFF            ; 19 white

        ; copy the 128-byte pattern to $06000
        VADDR $06000
        ldx #0
:       lda ball,x
        sta VID_DATA
        inx
        cpx #128
        bne :-

        ; sprite 0
        VADDR SPR + 0 * 8
        VPUT16 100              ; X
        VPUT16 80               ; Y
        VPUT16 $06000 / 32      ; PATTERN
        VPUT SPR_W16 | SPR_H16 | SPR_FRONT   ; ATTR
        VPUT $10                ; OPTS: 4bpp, bank 1

        ; turn it all on
        VADDR REG_MODE
        VPUT 1
        VADDR REG_SPRITE_CTRL
        VPUT 1

forever:
        ldx #0
        stx PX
        stx PX+1
loop:
        jsr _delay
        inc PX
        bne :+
        inc PX+1            ; low byte wrapped from 255 to 0
:
        VADDR SPR + 0 * 8
        lda PX              ; low
        sta VID_DATA
        lda PX+1            ; high
        sta VID_DATA
        VPUT16 80               ; Y
        lda PX
        lda PX+1
        cmp #>304       ; high byte first
        bne :+          ; high bytes differ: the flags already give the answer
        lda PX
        cmp #<304       ; high bytes equal: the low byte decides
:       bcs forever     ; PX >= 304
        jmp loop

_delay:
        phx
        phy
        ldx #0
loop_x:
        ldy #0
loop_y:
        
        iny
        cpy #255
        bne loop_y
        inx
        cpx #4
        bne loop_x
        ply
        plx
        rts


font:
.include "../boot/hardware/font.s"

ball:
        .byte $00, $00, $00, $10, $01, $00, $00, $00   ; .......11.......
        .byte $00, $00, $11, $11, $11, $11, $00, $00   ; ....11111111....
        .byte $00, $10, $31, $33, $22, $12, $01, $00   ; ...1133322211...
        .byte $00, $31, $33, $33, $23, $22, $12, $00   ; ..133333322221..
        .byte $10, $31, $44, $34, $33, $22, $12, $01   ; .11344433322211.
        .byte $10, $33, $44, $34, $33, $22, $22, $01   ; .13344433322221.
        .byte $10, $33, $44, $34, $33, $22, $22, $01   ; .13344433322221.
        .byte $11, $33, $33, $33, $23, $22, $22, $11   ; 1133333332222211
        .byte $11, $32, $33, $33, $22, $22, $22, $11   ; 1123333322222211
        .byte $10, $22, $33, $23, $22, $22, $22, $01   ; .12233322222221.
        .byte $10, $22, $22, $22, $22, $22, $22, $01   ; .12222222222221.
        .byte $10, $21, $22, $22, $22, $22, $12, $01   ; .11222222222211.
        .byte $00, $21, $22, $22, $22, $22, $12, $00   ; ..122222222221..
        .byte $00, $10, $21, $22, $22, $12, $01, $00   ; ...1122222211...
        .byte $00, $00, $11, $11, $11, $11, $00, $00   ; ....11111111....
        .byte $00, $00, $00, $10, $01, $00, $00, $00   ; .......11.......

.segment "BSS"
