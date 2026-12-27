; kbtest -- try a PS/2 keyboard on two wires, without the keyboard adapter.
;
;   keyboard clock -> CB1 (J5 pin 3), and 4.7k to +5 V
;   keyboard data  -> PB7 (J5 pin 12), and 4.7k to +5 V
;
; Take the adapter's own wires off those two pins first. Type "kbtest" on the
; serial terminal: the keyboard can't, now. Every key code is printed in hex,
; with its key: 1C a when it goes down, F0 1C when it comes up. Q in the
; terminal stops, and says how many codes were right and wrong.
;
; Anything else that happens on the two wires is reported in brackets.

.import OUTCH, PRBYTE, print_inline, irq_vector
.import VIA_PORTB, VIA_DDRB, VIA_PCR, VIA_IFR, VIA_IER, ACIA_STATUS, ACIA_DATA

; Zero page
bits     = $30          ; how many bits of this code came
code     = $31
parity   = $32          ; bit 7: 1 if an odd number of 1s came
quiet    = $33          ; counts up; a bit makes it 0
ring_in  = $34
ring_out = $35
old_irq  = $36          ; 2 bytes
old_pcr  = $38
good     = $39          ; 2 bytes
bad      = $3B          ; 2 bytes
released = $3D          ; not 0: the last code was F0
pulses   = $3E          ; how often the clock fell since the last whole code
clocked  = $3F          ; not 0: the clock has fallen at least once
level    = $40          ; the data wire: $80 or 0
moves    = $41          ; not 0: the data wire changed, before any clock
slow     = $42          ; counts up: when to look at the data wire
ring     = $1000        ; 256 bytes: codes that came
ring_ok  = $1100        ; 256 bytes: 0 for a right one

start:
        sei
        lda irq_vector
        sta old_irq
        lda irq_vector+1
        sta old_irq+1
        lda #<bit_came
        sta irq_vector
        lda #>bit_came
        sta irq_vector+1
        lda VIA_PCR
        sta old_pcr
        and #%11101111  ; CB1: when the clock falls
        sta VIA_PCR
        lda #%01111111  ; only CB1 may interrupt
        sta VIA_IER
        lda #%10010000
        sta VIA_IER
        stz VIA_DDRB
        stz bits
        stz quiet
        stz ring_in
        stz ring_out
        stz good
        stz good+1
        stz bad
        stz bad+1
        stz released
        stz pulses
        stz clocked
        stz moves
        stz slow
        lda VIA_PORTB   ; forget what came before
        and #$80
        sta level
        cli

        jsr print_inline
        .byte $0D, $0A, "kbtest 2. Press keys on the PS/2 keyboard. Q here stops.", $0D, $0A, 0
        bit VIA_PORTB
        bmi loop
        jsr print_inline
        .byte "The data wire (PB7) is low: check it, and its 4.7k.", $0D, $0A, 0

loop:
        lda ACIA_STATUS ; a key in the terminal?
        and #$08
        beq no_stop
        lda ACIA_DATA
        and #%11011111
        cmp #'Q'
        bne no_stop
        jmp stop
no_stop:
        lda VIA_IFR     ; CB1's flag stays set? Then the interrupt, which
        and #%00010000  ; clears it, doesn't get through
        beq irq_ok
        nop
        lda VIA_IFR
        and #%00010000
        beq irq_ok
        lda VIA_PORTB
        jsr print_inline
        .byte "(CB1 moved, but there was no interrupt) ", 0
irq_ok:
        lda clocked     ; no clock yet: look at the data wire, too, but only
        bne timer       ; now and then, as reading it can hide a clock pulse
        inc slow
        bne timer
        lda moves       ; it moved last time, and still no clock?
        bne only_data
        lda VIA_PORTB
        and #$80
        cmp level
        beq timer
        sta level
        inc moves
timer:  lda pulses      ; the clock fell, and then nothing for a few ms: not a
        beq go_whole    ; whole code
        inc quiet
        beq report
go_whole:
        jmp whole
report:
        sei
        ldx pulses
        ldy bits
        stz pulses
        stz bits
        cli
        phx
        jsr count_bad
        cpy #0
        beq data_high
        jsr print_inline
        .byte "(half a code", 0
        bra say_pulses
data_high:
        jsr print_inline
        .byte "(clock, but the data wire stays high", 0
say_pulses:
        jsr print_inline
        .byte ": $", 0
        pla
        jsr PRBYTE
        jsr print_inline
        .byte " pulses) ", 0
        bra whole
only_data:
        stz moves
        jsr print_inline
        .byte "(the data wire moves, but the clock doesn't) ", 0
whole:
        ldx ring_out
        cpx ring_in
        bne new_code
        jmp loop
new_code:
        inc ring_out
        lda ring_ok,x
        beq right
        lda ring,x
        pha
        jsr count_bad
        jsr print_inline
        .byte "(bad: ", 0
        pla
        jsr PRBYTE
        jsr print_inline
        .byte ") ", 0
        stz released
        jmp loop

right:
        inc good
        bne no_carry
        inc good+1
no_carry:
        lda ring,x
        pha
        jsr PRBYTE
        lda #' '
        jsr OUTCH
        pla
        cmp #$F0        ; the next code is a key that comes up
        beq up
        cmp #$E0        ; one of the grey keys: more follows
        beq go_loop
        ldy released
        bne end_line
        ldx #keys_end-keys-2
find:   cmp keys,x
        beq found
        dex
        dex
        bpl find
        bra end_line
found:  lda keys+1,x
        jsr OUTCH
end_line:
        stz released
        jsr print_inline
        .byte $0D, $0A, 0
        jmp loop
up:     sta released
go_loop:
        jmp loop

stop:
        sei
        lda old_irq
        sta irq_vector
        lda old_irq+1
        sta irq_vector+1
        lda old_pcr
        sta VIA_PCR
        lda VIA_PORTB
        lda #%00010010
        sta VIA_IFR
        lda #%10010010
        sta VIA_IER
        cli
        jsr print_inline
        .byte $0D, $0A, "Right codes: $", 0
        lda good+1
        jsr PRBYTE
        lda good
        jsr PRBYTE
        jsr print_inline
        .byte "  wrong: $", 0
        lda bad+1
        jsr PRBYTE
        lda bad
        jsr PRBYTE
        jsr print_inline
        .byte $0D, $0A, 0
        rts

count_bad:
        inc bad
        bne counted
        inc bad+1
counted:
        rts

; The clock fell: take one bit. A code is a 0, 8 bits (the lowest first), a
; parity bit that makes the number of 1s odd, and a 1.
bit_came:
        pha
        lda VIA_PORTB   ; bit 7 = the data wire (and the interrupt is done)
        phx
        stz quiet
        inc pulses
        ldx #1
        stx clocked
        ldx bits
        beq first
        cpx #9
        bcs last_two
        asl             ; carry = the bit
        ror code        ; into bit 7
        bpl next
flip:   lda parity
        eor #$80
        sta parity
next:   inc bits
        plx
        pla
        rti

first:  asl
        bcs done        ; not a 0: no start
        stz parity
        bra next

last_two:
        bne last
        asl             ; the parity bit
        bcs flip
        bra next

last:   ldx ring_in     ; now both bits 7 must be 1
        and parity
        eor #$80
        and #$80
        sta ring_ok,x
        lda code
        sta ring,x
        inc ring_in
        stz bits
        stz pulses
done:   plx
        pla
        rti

; Key code, key
keys:
        .byte $1C,"a", $32,"b", $21,"c", $23,"d", $24,"e", $2B,"f", $34,"g"
        .byte $33,"h", $43,"i", $3B,"j", $42,"k", $4B,"l", $3A,"m", $31,"n"
        .byte $44,"o", $4D,"p", $15,"q", $2D,"r", $1B,"s", $2C,"t", $3C,"u"
        .byte $2A,"v", $1D,"w", $22,"x", $35,"y", $1A,"z", $45,"0", $16,"1"
        .byte $1E,"2", $26,"3", $25,"4", $2E,"5", $36,"6", $3D,"7", $3E,"8"
        .byte $46,"9", $4E,"-", $55,"=", $41,",", $49,".", $4A,"/", $4C,";"
keys_end:
