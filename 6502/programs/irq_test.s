; irq_test.s - tests the video card's interrupts with a real interrupt handler.
;
; Load at $0400 and run it (emulator: Load binary..., address 0400, set PC).
; Needs a boot ROM whose IRQ vector jumps through irq_vector ($02FE).
;
; With interrupts on (CLI), it puts its own handler in front of the ROM's:
;   - the raster interrupt at logical line 120 turns the console's blue
;     (palette entry 4) green, so the bottom half of the screen is green;
;   - the vertical blank turns it blue again and counts frames: every 60
;     frames (one second) the program prints the count of seconds;
;   - keyboard interrupts from the VIA are passed on to the ROM's handler,
;     so keys still work: the program echoes them in brackets. Keys from the
;     serial port are echoed too.
; Escape (keyboard or serial) goes back to the monitor through RESET, which
; also turns the card's interrupts off and puts the colours back.
;
; What to look for: a steady line across the middle of the screen (no
; flicker or jumping), seconds that keep time with a clock, and every key
; you type echoed once.
;
; The card can't be read, so the handler can't ask it which interrupt fired.
; It keeps only one of the two enabled at a time and knows which one is
; next (see docs/graphics-card/09-interrupts-and-timing.md).

.setcpu "65C02"

.import irq_vector, irq, keyboard, ECHO, RESET
.importzp HAS_KEY_DATA

VID_ADDR    = $8801             ; video address: write bank, high, low
VID_DATA    = $8802             ; write a byte, address += 1
VID_ACK     = $8803             ; clear pending interrupt bits
VIA_IFR     = $800D
ACIA_DATA   = $8400
ACIA_STATUS = $8401

IRQ_VBLANK  = $01
IRQ_RASTER  = $02
RASTER_AT   = 120               ; logical line (0-239): the middle

PAL4        = $1F008            ; palette entry 4: the console's blue
REG_IRQ_ENABLE  = $1F402
REG_RASTER_LINE = $1F403

BLUE_LO = $0C                   ; $000C, as in the ROM's console palette
BLUE_HI = $00
GREEN_LO = $60                  ; $0060
GREEN_HI = $00

; ---------------------------------------------------------------- zero page

phase       = $80               ; 0: the raster is next, 1: the vblank is next
frames      = $81               ; frames into the current second
seconds     = $82
tick        = $83               ; set by the handler once a second
num         = $84

.macro VADDR addr
        lda #^(addr)
        sta VID_ADDR
        lda #>(addr)
        sta VID_ADDR
        lda #<(addr)
        sta VID_ADDR
.endmacro

.macro VPUT value
        lda #value
        sta VID_DATA
.endmacro

.segment "CODE"

start:
        sei
        stz phase
        stz frames
        stz seconds
        stz tick

        ldx #0
@title: lda title, x
        beq @titled
        jsr ECHO
        inx
        bra @title
@titled:

        ; Card: forget old events, raster at RASTER_AT, raster enabled.
        lda #$ff
        sta VID_ACK
        VADDR REG_RASTER_LINE
        VPUT RASTER_AT
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_RASTER

        ; Our handler first; it passes the VIA's interrupts on to irq.
        lda #<handler
        sta irq_vector
        lda #>handler
        sta irq_vector+1
        cli

main:
        lda tick
        beq @keys
        stz tick
        lda seconds
        jsr print_dec
        lda #' '
        jsr ECHO

@keys:  jsr keyboard            ; the ROM's buffer, filled by its handler
        bit HAS_KEY_DATA
        bmi @got
        lda ACIA_STATUS
        and #$08                ; serial byte waiting?
        beq main
        lda ACIA_DATA
@got:   cmp #$1B                ; Escape: back to the monitor
        beq quit
        pha
        lda #'['
        jsr ECHO
        pla
        jsr ECHO
        lda #']'
        jsr ECHO
        bra main

quit:   sei
        jmp RESET               ; resets the vector, the card and the VIA

; Print A (0-255) in decimal, without leading zeros.
print_dec:
        ldx #0                  ; 0 until a digit has been printed
        ldy #100
        jsr @digit
        ldy #10
        jsr @digit
        clc
        adc #'0'
        jmp ECHO
@digit: sty num
        ldy #'0'
@sub:   cmp num
        bcc @out
        sbc num
        iny
        bra @sub
@out:   cpy #'0'
        bne @print
        cpx #0
        beq @skip               ; a leading zero
@print: pha
        tya
        jsr ECHO
        pla
        ldx #1
@skip:  rts

; ---------------------------------------------------------------- interrupts

handler:
        pha
        lda VIA_IFR
        bpl @card               ; bit 7: the VIA (the keyboard)
        pla
        jmp irq                 ; the ROM's keyboard handler (ends with RTI)
@card:  lda phase
        bne @vblank

        ; The raster line: green from here down, then wait for the vblank.
        ; Clear both bits: the card set the vblank bit at the last vblank
        ; too (bits are raised even when not enabled), and enabling vblank
        ; with it still set would interrupt again at once.
        lda #IRQ_RASTER | IRQ_VBLANK
        sta VID_ACK
        VADDR PAL4
        VPUT GREEN_LO
        VPUT GREEN_HI
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_VBLANK
        lda #1
        sta phase
        pla
        rti

@vblank:
        ; The vertical blank: blue again for the top, then wait for the raster.
        lda #IRQ_RASTER | IRQ_VBLANK
        sta VID_ACK
        VADDR PAL4
        VPUT BLUE_LO
        VPUT BLUE_HI
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_RASTER
        stz phase
        inc frames
        lda frames
        cmp #60
        bcc @done
        stz frames
        inc seconds
        lda #1
        sta tick
@done:  pla
        rti

title:  .byte $0D, "irq_test: the bottom half should be green, a count every second.", $0D
        .byte "Type keys: they are echoed in brackets. Escape: back to the monitor.", $0D, 0
