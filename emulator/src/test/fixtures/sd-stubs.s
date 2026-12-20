; Stand-ins for the boot-shell routines programs/sd_test imports, so the test
; can run it on its own: output goes straight to the ACIA, sys_exit stops the CPU.
.setcpu "65C02"
.export acia_print_char, shell_newline, hex_print_byte, sys_exit, shell_rx_sleep_seconds
.export VIA_PORTA, VIA_DDRA

VIA_PORTA = $8001
VIA_DDRA  = $8003
ACIA_TX   = $8400

.segment "CODE"
acia_print_char:
  sta ACIA_TX
  rts

shell_newline:
  pha
  lda #$0d
  jsr acia_print_char
  lda #$0a
  jsr acia_print_char
  pla
  rts

hex_print_byte:
  pha
  lsr
  lsr
  lsr
  lsr
  jsr @nibble
  pla
  pha
  jsr @nibble
  pla
  rts
@nibble:
  and #$0f
  ora #'0'
  cmp #'9'+1
  bcc @out
  adc #6
@out:
  jmp acia_print_char

sys_exit:
  stp

shell_rx_sleep_seconds:
  rts
