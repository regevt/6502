.setcpu "65C02"

.include "../boot/hardware/via.s"


.segment "CODE"

NOTHIG = $BD  ; 10111101
REG    = $42  ; 01000010
DATA   = $2   ; 00000010

    STZ VIA_PCR
    LDA #%10000010   ; bit 7: switch on, bit 1: CA1
    STA VIA_IER

    ; Port A
    lda VIA_DDRA
    ora #REG
    sta VIA_DDRA                ; Set PA 1 and 6 OUTPUT
    lda #0
    sta VIA_PORTB
    lda VIA_PORTA
    and #NOTHIG
    sta VIA_PORTA

    ; Port B
    LDA #$FF
    STA VIA_DDRB          ; Port B = input (free)
    LDA #0
    STA VIA_PORTB

; Shortest test: register 0 = $06, 1 = $01, 7 = $3E, 8 = $0F. That plays an A (440 Hz) on channel A.

;   Channel A tone, low byte
    ldx #$00
    ldy #$06
    jsr @send_cmd

;   Channel A tone, high byte
    ldx #$01
    ldy #$01
    jsr @send_cmd

;   Mixer and port directions
    ldx #$07
    ldy #$3E
    jsr @send_cmd

;   Channel A volume
    ldx #$08
    ldy #$0F
    jsr @send_cmd

@loop:
    bra @loop

@send_cmd:
    SEI
    lda #0
    sta VIA_PORTB
    lda VIA_PORTA
    and #NOTHIG
    sta VIA_PORTA

    txa
    sta VIA_PORTB
    lda VIA_PORTA
    ora #REG
    sta VIA_PORTA

    lda VIA_PORTA
    and #NOTHIG
    sta VIA_PORTA
    
    tya
    sta VIA_PORTB
    lda VIA_PORTA
    ora #DATA
    sta VIA_PORTA

    lda VIA_PORTA
    and #NOTHIG
    sta VIA_PORTA

    CLI
    rts

; PA1 (BDIR)	PA6 (BC1)	The AY does
; 0	                0	    Nothing
; 1	                1	    Takes the register number from port B
; 1	                0	    Takes the value from port B

; No.	Hex	Manual	What it does	            Bits used
; 0	    $00	R0	    Channel A tone, low byte	0–7
; 1	    $01	R1	    Channel A tone, high part	0–3
; 2	    $02	R2	    Channel B tone, low byte	0–7
; 3	    $03	R3	    Channel B tone, high part	0–3
; 4	    $04	R4	    Channel C tone, low byte	0–7
; 5	    $05	R5	    Channel C tone, high part	0–3
; 6	    $06	R6	    Noise speed (0–31, lower = 
;                   brighter hiss)	            0–4
; 7	    $07	R7	    Mixer and port directions	0–7
; 8	    $08	R10	    Channel A volume	        0–4
; 9	    $09	R11	    Channel B volume	        0–4
; 10	$0A	R12	    Channel C volume	        0–4
; 11	$0B	R13	    Envelope speed, low byte    0–7
; 12	$0C	R14	    Envelope speed, high byte	0–7
; 13	$0D	R15	    Envelope shape (writing 
;                   it restarts the envelope)	0–3
; 14	$0E	R16	    I/O port A                 	0–7
; 15	$0F	R17	    I/O port B                 	0–7

; Register 7: the mixer
; Bit	7	            6	            5	    4	    3	    2	    1	    0
; 	    Port B output	Port A output	Noise C	Noise B	Noise A	Tone C	Tone B	Tone A

; Value	    Gives you
; $3E	    Tone on A only
; $38   	Tone on A, B and C
; $37   	Noise on A only
; $3F   	Everything off

; Registers 8, 9 and 10: volume
; 0–15 ($00–$0F): fixed volume, 0 is silent
; 16 ($10): the envelope controls the volume

; Register 13: envelope shape
; Value	    Shape
; 0	        Fades out, then silent
; 4     	Rises, then silent
; 8     	Fades out, repeating
; 10    	Down and up, repeating
; 11    	Fades out, then jumps to full volume and stays
; 12    	Rises, repeating
; 13    	Rises, then stays at full volume
; 14    	Up and down, repeating

; Values 1–3 and 9 do the same as 0, and 5–7 and 15 the same as 4.

; Formulas for your clock
; Tone = 115,200 / frequency
; Noise = 115,200 / frequency
; Envelope = 7,200 × seconds for one ramp

