.setcpu "65C02"
;==============================================================================
;  console.s -- printing text and numbers
;==============================================================================
;
;  Prints through the ROM's OUTCH, which sends each character to the serial
;  port and the graphics card. Assembled on its own into hardware.lib
;  (programs/Makefile): a program gets these routines by importing them.
;
;      jsr print_inline
;      .byte "Size: ", 0
;      lda #<size
;      ldx #>size
;      jsr print_dec32         ; prints the 4-byte number at size in decimal
;      jsr shell_newline
;
;------------------------------------------------------------------------------
;  Routines
;------------------------------------------------------------------------------
;
;    print_inline     print the zero-ended string written right after the JSR
;    print_str        print the zero-ended string at A (low), X (high)
;    print_string     print the zero-ended string at string_ptr
;    print_dec32      print the 4-byte number at A/X in decimal
;    print_text       print text_len bytes at A/X as text (any line ending)
;    print_hex_dump   hex dump of Y lines of 16 bytes at A/X
;    hex_print_byte   print A as two hex digits (keeps X and Y)
;    print_space      print a space
;    shell_newline    print CR LF
;    get_char         wait for a key (PS/2 keyboard or serial port) → A
;    check_char       is there a key? Doesn't wait: carry set = yes, in A
;
;  All routines change A, X and Y unless their notes say otherwise.
;
;  OUTCH returns with A = 0: load A again for every character you print.
;
;==============================================================================

.import OUTCH, keyboard, ACIA_STATUS, ACIA_DATA
.importzp HAS_KEY_DATA

.export print_inline, print_str, print_string, print_dec32
.export print_text, text_len, print_hex_dump
.export hex_print_byte, print_space, shell_newline, get_char
.export check_char
.exportzp string_ptr


.segment "ZEROPAGE"
string_ptr:   .res 2    ; print_string: the string to print
con_ptr:      .res 2    ; print_dec32, print_text, print_hex_dump: the data

.segment "BSS"
text_len:     .res 2    ; print_text: how many bytes to print
prev_char:    .res 1    ; print_text: the last character printed
dump_lines:   .res 1    ; print_hex_dump: lines still to print
dec_work:     .res 4    ; print_dec32: a copy of the number, shifted out
dec_value:    .res 5    ; print_dec32: the number in decimal, 2 digits a byte


.segment "CODE"

;------------------------------------------------------------------------------
; print_inline: print the zero-ended string written right after the JSR,
; then carry on after it:
;       jsr print_inline
;       .byte "Hello", 0
;------------------------------------------------------------------------------
print_inline:
  pla                             ; the return address: the JSR's last byte
  sta string_ptr
  pla
  sta string_ptr + 1
  ldy #1                          ; the string starts one byte after it
@next:
  lda (string_ptr),y
  beq @end
  jsr OUTCH
  iny
  bne @next
@end:
  tya                             ; return to the 0 + 1: push string_ptr + Y
  clc
  adc string_ptr
  tax
  lda string_ptr + 1
  adc #0
  pha
  txa
  pha
  rts

;------------------------------------------------------------------------------
; print_str: print the zero-ended string at A (low), X (high).
; print_string: print the zero-ended string at string_ptr.
;------------------------------------------------------------------------------
print_str:
  sta string_ptr
  stx string_ptr + 1
print_string:
  ldy #0
@next:
  lda (string_ptr),y
  beq @done
  jsr OUTCH
  iny
  bne @next
  inc string_ptr + 1              ; more than 256 characters
  bra @next
@done:
  rts

;------------------------------------------------------------------------------
; print_dec32: print the 4-byte number (low byte first) at A (low), X (high)
; in decimal, without leading zeros:
;       lda #<file_size
;       ldx #>file_size
;       jsr print_dec32
;------------------------------------------------------------------------------
print_dec32:
  sta con_ptr
  stx con_ptr + 1
  ldy #3                          ; copy it: the conversion shifts it away
@copy:
  lda (con_ptr),y
  sta dec_work,y
  dey
  bpl @copy

  stz dec_value                   ; result = 0
  stz dec_value + 1
  stz dec_value + 2
  stz dec_value + 3
  stz dec_value + 4

  ; For each of the 32 bits, from the top: result = result * 2 + bit.
  ; In decimal mode ADC counts 00-99 in each byte, so the result stays in
  ; decimal digits, two to a byte.
  sed
  ldx #32
@bit:
  asl dec_work                    ; the next bit → carry
  rol dec_work + 1
  rol dec_work + 2
  rol dec_work + 3
  lda dec_value                   ; result = result + result + carry
  adc dec_value                   ; (written out: a CPY in a loop would
  sta dec_value                   ; change the carry between the bytes)
  lda dec_value + 1
  adc dec_value + 1
  sta dec_value + 1
  lda dec_value + 2
  adc dec_value + 2
  sta dec_value + 2
  lda dec_value + 3
  adc dec_value + 3
  sta dec_value + 3
  lda dec_value + 4
  adc dec_value + 4
  sta dec_value + 4
  dex
  bne @bit
  cld                             ; back to normal arithmetic

  ; Print the 10 digits, highest first, leaving out the leading zeros.
  ldx #0                          ; X = 0: no digit printed yet
  ldy #4
@print:
  lda dec_value,y
  lsr                             ; high digit: the top 4 bits
  lsr
  lsr
  lsr
  jsr @digit
  lda dec_value,y
  and #%00001111                  ; low digit: the bottom 4 bits
  jsr @digit
  dey
  bpl @print
  cpx #0                          ; nothing printed: the number is 0
  bne @printed
  lda #'0'
  jsr OUTCH
@printed:
  rts

; Print digit A, unless it's a 0 before the first other digit.
@digit:
  bne @show
  cpx #0
  beq @skip
@show:
  ldx #1                          ; from now on every digit counts
  ora #'0'                        ; 0-9 → '0'-'9'
  jmp OUTCH
@skip:
  rts

;------------------------------------------------------------------------------
; print_text: print text_len bytes at A (low), X (high) as text. Any line
; ending gives a new line:
;   $0D alone (old Mac, Commodore), $0A alone (Linux), $0D $0A (Windows).
;------------------------------------------------------------------------------
print_text:
  sta con_ptr
  stx con_ptr + 1
  ldy #0
@next:
  lda text_len                    ; all printed?
  ora text_len + 1
  beq @done
  lda (con_ptr),y
  jsr print_text_char
  lda text_len                    ; text_len = text_len - 1
  bne @low_only
  dec text_len + 1
@low_only:
  dec text_len
  iny
  bne @next
  inc con_ptr + 1                 ; on to the next 256 bytes
  bra @next
@done:
  rts

; Print character A, turning its line ending into CR LF. Keeps X and Y.
print_text_char:
  pha
  cmp #$0D                        ; carriage return
  beq @new_line
  cmp #$0A                        ; line feed...
  bne @plain
  lda prev_char                   ; ...right after a carriage return: the CR
  cmp #$0D                        ; already gave the new line
  beq @remember
@new_line:
  jsr shell_newline
  bra @remember
@plain:
  jsr OUTCH
@remember:
  pla
  sta prev_char
  rts

;------------------------------------------------------------------------------
; print_hex_dump: print Y lines of 16 bytes from A (low), X (high), as
;   0c00  67 67 67 67 67 67 67 67  67 67 67 67 67 67 67 67  gggggggggggggggg
;------------------------------------------------------------------------------
print_hex_dump:
  sta con_ptr
  stx con_ptr + 1
  sty dump_lines
@line:
  jsr hex_dump_line
  dec dump_lines
  bne @line
  rts

; Print the 16 bytes at con_ptr as one line, then move con_ptr on 16.
hex_dump_line:
  lda con_ptr + 1                 ; the address
  jsr hex_print_byte
  lda con_ptr
  jsr hex_print_byte
  jsr print_space
  jsr print_space

  ldy #0                          ; the 16 bytes in hex
@hex:
  lda (con_ptr),y
  jsr hex_print_byte
  jsr print_space
  iny
  cpy #8                          ; an extra space in the middle
  bne @not_middle
  jsr print_space
@not_middle:
  cpy #16
  bne @hex

  jsr print_space
  ldy #0                          ; the same 16 bytes as characters
@ascii:
  lda (con_ptr),y
  cmp #' '                        ; control codes and bytes from 128 up
  bcc @dot                        ; show as '.'
  cmp #128
  bcc @show
@dot:
  lda #'.'
@show:
  jsr OUTCH
  iny
  cpy #16
  bne @ascii

  jsr shell_newline
  clc                             ; con_ptr = con_ptr + 16
  lda con_ptr
  adc #16
  sta con_ptr
  lda con_ptr + 1
  adc #0
  sta con_ptr + 1
  rts

;------------------------------------------------------------------------------
; hex_print_byte: print A as two hex digits. Changes A only.
;------------------------------------------------------------------------------
hex_print_byte:
  phx
  pha
  lsr                             ; high digit: the top 4 bits
  lsr
  lsr
  lsr
  tax
  lda hex_chars,x
  jsr OUTCH
  pla
  and #%00001111                  ; low digit: the bottom 4 bits
  tax
  lda hex_chars,x
  jsr OUTCH
  plx
  rts

;------------------------------------------------------------------------------
; print_space: print a space. shell_newline: print CR LF. Change A only.
;------------------------------------------------------------------------------
print_space:
  lda #' '
  jmp OUTCH

shell_newline:
  lda #$0D
  jsr OUTCH
  lda #$0A
  jmp OUTCH

;------------------------------------------------------------------------------
; check_char: is there a key from the PS/2 keyboard or the serial port?
; Doesn't wait. Changes A and X.
;   carry set   = a key arrived: it's in A (Enter is $0D)
;   carry clear = no key
;------------------------------------------------------------------------------
check_char:
  jsr keyboard                    ; a key in the PS/2 buffer?
  bit HAS_KEY_DATA                ; bit 7 set: yes, and it's in A
  bmi @got
  lda ACIA_STATUS                 ; a byte from the serial port?
  and #$08                        ; bit 3: a byte has arrived
  beq @none
  lda ACIA_DATA
@got:
  sec
  rts
@none:
  clc
  rts

;------------------------------------------------------------------------------
; get_char: wait for a key and return it in A. Doesn't print it.
; Changes A and X.
;------------------------------------------------------------------------------
get_char:
  jsr check_char
  bcc get_char                    ; no key yet: ask again
  rts


.segment "RODATA"

hex_chars: .byte "0123456789abcdef"
