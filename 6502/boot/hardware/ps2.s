; ps2.s -- a PS/2 keyboard on two wires, for both halves of the ROM:
; hardware/keyboard.s and ../basic/min_mon.s include this file.
;
;   clock -> VIA CA1, and 4.7k to +5 V
;   data  -> VIA PA7, and 4.7k to +5 V
;
; The SD card and the sound chip are on port A, too. Reading or writing VIA_PORTA
; clears CA1's flag, and a bit from the keyboard could get lost: all code but
; this uses VIA_PORTA_2, the same port without that.
;
; Each time the clock falls, CA1 interrupts and there's one bit on PA7. A key
; code is 11 bits: a 0, the code (lowest bit first), a parity bit that makes
; the number of 1s odd, and a 1. A key sends its code when it goes down, and
; $F0 and its code when it comes up. Some keys have $E0 in front.
;
; Timer 2 runs from each bit: if it runs out, a new code starts. So a lost bit
; can't spoil the codes after it.
;
; Before including it, define these, 1 byte each:
;   kb_state    0: no code yet, 1: its 8 bits, 2: the parity bit, 3: the last bit
;   kb_code     the code
;   kb_parity   bit 0: the parity bit
;   kb_flags    the bits below

KB_CAPS     = %00000001         ; Caps Lock is on
KB_SHIFT_L  = %00000010         ; these keys are down
KB_SHIFT_R  = %00000100
KB_CTRL     = %00001000
KB_CAPS_KEY = %00010000
KB_EXTENDED = %01000000         ; $E0 came
KB_RELEASE  = %10000000         ; $F0 came

KB_TIMEOUT  = 4                 ; timer 2: 1024 cycles or a little more, 0.6 ms

; Start: no code, no key down. Changes nothing else.
kb_reset:
  stz kb_state
  stz kb_flags
  rts

; Codes may have been missed (interrupts were off for long): forget half a
; code, and the keys that were down. Changes A.
kb_missed:
  lda #<~KB_CAPS
  trb kb_flags
  stz kb_state
  rts

; Call this from the interrupt handler, soon: the bit is there for only 30 us.
; Carry set = a key was pressed, its character is in A.
; Carry clear = not (yet); X = $FF: it wasn't the keyboard that interrupted.
; Changes A and X.
;
; The next bit can come 110 cycles after this one, so most of the work waits
; for the last bit.
kb_bit:
  lda VIA_IFR
  ldx VIA_PORTA                 ; (this clears CA1's flag)
  and #%00100010                ; timer 2, CA1
  cmp #%00000010
  bne @look                     ; not CA1, or it's a new code
@in_time:
  lda #KB_TIMEOUT               ; start timer 2 again
  sta VIA_T2C_H
  txa
  asl                           ; carry = the bit
  ldx kb_state
  beq @first
  dex
  bne @end
  ror kb_code
  bcs @all_8                    ; the 1 from @first came out
  rts

@first:
  bcs @no                       ; not a 0: no code starts
  lda #%10000000                ; this 1 comes out after 8 bits
  sta kb_code
  inc kb_state
  rts

@all_8:
  inc kb_state
@no:
  clc
  rts

@look:
  cmp #%00100010
  bne @other
  stz kb_state                  ; timer 2 ran out
  bra @in_time
@other:
  ldx #$FF
  clc
  rts

@end:
  dex
  bne @last
  rol kb_parity                 ; bit 0 = the parity bit
  inc kb_state
  clc
  rts

@last:
  stz kb_state
  bcc @no                       ; not a 1: skip this code
  ldx kb_code
  txa                           ; bit 0 of A = all the bits of the code, added
  lsr
  lsr
  lsr
  lsr
  eor kb_code
  sta kb_code
  lsr
  lsr
  eor kb_code
  sta kb_code
  lsr
  eor kb_code
  eor kb_parity
  lsr
  bcc @no                       ; not odd: skip this code

; X = a whole code.
kb_key:
  lda #KB_RELEASE
  cpx #$F0
  beq @prefix
  lda #KB_EXTENDED
  cpx #$E0
  beq @prefix
  cpx #$AA                      ; just plugged in
  beq @plugged
  lda #KB_CTRL                  ; also the right one, with $E0
  cpx #$14
  beq @modifier
  bit kb_flags
  bvs @extended
  lda #KB_SHIFT_L
  cpx #$12
  beq @modifier
  lda #KB_SHIFT_R
  cpx #$59
  beq @modifier
  lda #KB_CAPS_KEY
  cpx #$58
  beq @caps
  bra @character

@plugged:
  jsr kb_reset
  clc
  rts

@prefix:                        ; the rest follows
  tsb kb_flags
  clc
  rts

@caps:                          ; it repeats while it's down: only the first
  bit kb_flags                  ; one counts
  bmi @up
  bne @done
  tsb kb_flags
  lda kb_flags
  eor #KB_CAPS
  sta kb_flags
  bra @done

@modifier:                      ; A = its bit
  bit kb_flags
  bmi @up
  tsb kb_flags
  bra @done
@up:
  trb kb_flags
@done:
  lda #KB_RELEASE | KB_EXTENDED
  trb kb_flags
  clc
  rts

@extended:
  bit kb_flags
  bmi @done
  txa
  ldx #KB_E0_KEYS - 1
@find:
  cmp kb_e0_codes, x
  beq @found
  dex
  bpl @find
  bra @done
@found:
  lda kb_e0_chars, x
  tax
  jmp @send

@character:
  lda kb_flags
  bmi @none                     ; it came up
  cpx #$80                      ; not in the tables
  bcs @none
  and #KB_SHIFT_L | KB_SHIFT_R
  bne @shifted
  lda kb_flags
  lsr                           ; carry = Caps Lock
  lda kb_plain, x
  bcc @have
  cmp #'a'                      ; it's for letters only
  bcc @have
  cmp #'z' + 1
  bcs @have
  and #%11011111
  bra @have
@shifted:
  lda kb_shifted, x
@have:
  tax                           ; X = the character; 0: none
  beq @none
  lda kb_flags
  and #KB_CTRL
  beq @send
  txa
  and #%11011111
  cmp #'A'
  bcc @send
  cmp #'Z' + 1
  bcs @send
  and #%00011111                ; Ctrl and a letter: 1 to 26
  tax
@send:
  jsr @done
  txa
  sec
  rts
@none:
  jmp @done

kb_e0_codes: .byte $75, $72, $6B, $74, $5A, $4A   ; up, down, left, right, and
kb_e0_chars: .byte $0B, $0A, $1C, $0C, $0D, $2F   ; Enter and / on the keypad
KB_E0_KEYS = * - kb_e0_chars

; The character of each key code (0: none): US layout.
kb_plain:
  .byte $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $09, $60, $00  ; $00
  .byte $00, $00, $00, $00, $00, $71, $31, $00, $00, $00, $7A, $73, $61, $77, $32, $00  ; $10
  .byte $00, $63, $78, $64, $65, $34, $33, $00, $00, $20, $76, $66, $74, $72, $35, $00  ; $20
  .byte $00, $6E, $62, $68, $67, $79, $36, $00, $00, $00, $6D, $6A, $75, $37, $38, $00  ; $30
  .byte $00, $2C, $6B, $69, $6F, $30, $39, $00, $00, $2E, $2F, $6C, $3B, $70, $2D, $00  ; $40
  .byte $00, $00, $27, $00, $5B, $3D, $00, $00, $00, $00, $0D, $5D, $00, $5C, $00, $00  ; $50
  .byte $00, $00, $00, $00, $00, $00, $08, $00, $00, $31, $00, $34, $37, $00, $00, $00  ; $60
  .byte $30, $2E, $32, $35, $36, $38, $1B, $00, $00, $2B, $33, $2D, $2A, $39, $00, $00  ; $70
kb_shifted:
  .byte $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $09, $7E, $00  ; $00
  .byte $00, $00, $00, $00, $00, $51, $21, $00, $00, $00, $5A, $53, $41, $57, $40, $00  ; $10
  .byte $00, $43, $58, $44, $45, $24, $23, $00, $00, $20, $56, $46, $54, $52, $25, $00  ; $20
  .byte $00, $4E, $42, $48, $47, $59, $5E, $00, $00, $00, $4D, $4A, $55, $26, $2A, $00  ; $30
  .byte $00, $3C, $4B, $49, $4F, $29, $28, $00, $00, $3E, $3F, $4C, $3A, $50, $5F, $00  ; $40
  .byte $00, $00, $22, $00, $7B, $2B, $00, $00, $00, $00, $0D, $7D, $00, $7C, $00, $00  ; $50
  .byte $00, $00, $00, $00, $00, $00, $08, $00, $00, $31, $00, $34, $37, $00, $00, $00  ; $60
  .byte $30, $2E, $32, $35, $36, $38, $1B, $00, $00, $2B, $33, $2D, $2A, $39, $00, $00  ; $70
