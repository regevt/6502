; quickstart.s - the first program from docs/graphics-card/00-quick-start.md:
; a dark blue screen and a yellow square that glides to the right.
.setcpu "65C02"
.include "video.inc"

xpos = $80                      ; zero page: the square's X position

.segment "CODE"
start:
        sei                     ; interrupts off: we wait with WAI instead
        ldx #$ff
        txs
        lda #$7f
        sta $800E               ; VIA: no interrupts (the keyboard would wake WAI)

        ; 1. Colours: entry 1 = dark blue, entry 17 = yellow
        SETPAL 1, $0013
        SETPAL 17, $0FF0

        ; 2. An 8x8 sprite pattern at $00000: every pixel colour 1
        VADDR $00000
        ldx #32                 ; 8x8 pixels at 4 bits = 32 bytes
@fill:  VPUT $11                ; two pixels of colour 1
        dex
        bne @fill

        ; 3. Sprite 0: at (0, 116), pattern $00000, 8x8, in front, palette bank 1
        VADDR SPR
        VPUT16 0                ; X
        VPUT16 116              ; Y
        VPUT16 $00000 / 32      ; pattern address / 32
        VPUT SPR_W8 | SPR_H8 | SPR_FRONT
        VPUT $10                ; bank 1: colour 1 shows palette entry 17

        ; 4. Switch on: layer mode, backdrop colour 1, vblank interrupt, sprites
        VADDR REG_MODE
        VPUT 1                  ; MODE
        VPUT 1                  ; BACKDROP
        VPUT IRQ_VBLANK         ; IRQ_ENABLE
        VADDR REG_SPRITE_CTRL
        VPUT 1
        lda #$ff
        sta VID_ACK             ; forget anything pending

        stz xpos
loop:   wai                     ; sleep until the next vertical blank
        lda #IRQ_VBLANK
        sta VID_ACK             ; let /IRQ go again
        inc xpos
        VADDR SPR + S_X         ; move sprite 0
        lda xpos
        sta VID_DATA
        VPUT 0                  ; X high byte
        bra loop
