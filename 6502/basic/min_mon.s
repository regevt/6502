; minimal monitor for EhBASIC and 6502 simulator V1.05
; tabs converted to space, tabwidth=6

      .include "basic.s"

; Dynamic vector calculation based on IRQ routine size
IRQ_vec     = VEC_SV+2        ; IRQ code vector ($0208)
NMI_vec     = IRQ_vec + (NMI_CODE - IRQ_CODE) ; Dynamically offset NMI vector

HAS_KEY_DATA = Ibuffe+1
kb_buffer    = Ibuffe+2       ; single-byte buffer (comment about 256 bytes is stale)

PORT_INPUT  = %00000000
PORT_OUTPUT = %11111111
VDP_BASE  = $8800               ; Data Port     (A0 = 0)

      .segment "CODE"         ; pretend this is in a 1/8K ROM

ACIA_RX      = $8400
ACIA_TX      = $8400
ACIA_STATUS  = $8401
ACIA_COMMAND = $8402
ACIA_CONTROL = $8403

VIA_PORTB   = $8000
VIA_PORTA   = $8001
VIA_DDRB    = $8002
VIA_DDRA    = $8003
VIA_T1C_L   = $8004
VIA_T1C_H   = $8005
VIA_T1L_L   = $8006
VIA_T1L_H   = $8007
VIA_T2C_L   = $8008
VIA_T2C_H   = $8009
VIA_SR      = $800a
VIA_ACR     = $800b
VIA_PCR     = $800c
VIA_IFR     = $800d
VIA_IER     = $800e
VIA_PORTA_2 = $800f


; reset vector points here

RES_vec
      ; Configure VIA CA1 interrupt on positive edge
      LDA #%00010000   ; CA1/CB1 positive edge
      STA VIA_PCR

      ; enable CA1 interrupt (write with bit7=1 to set bits)
      ; bit7=1 (set), bit1=1 (CA1 interrupt enable) --> %10000010
      LDA #%10010000
      STA VIA_IER

      ; Port directions
      LDA #PORT_INPUT
      STA VIA_DDRB          ; Port B = input (keyboard)
      LDA #PORT_OUTPUT
      STA VIA_DDRA          ; Default Port A = outputs (VGA data)

      ; Ensure both shared-bus devices are disabled initially (avoid contention)
      LDA #0
      STA VIA_PORTB
      STA VIA_PORTA

      CLD                     ; clear decimal mode
      LDX   #$FF              ; empty stack
      TXS                     ; set the stack
      JSR ACIAsetup
      JSR video_reset         ; the video card keeps its state over a 6502 reset

      LDA #$00
      STA kb_buffer
      STA HAS_KEY_DATA

      CLI                     ; Enable CPU interrupts (clear I flag)

; set up vectors and interrupt code, copy them to page 2
      LDY   #END_CODE-LAB_vec ; set index/count
LAB_stlp
      LDA   LAB_vec-1,Y       ; get byte from interrupt code
      STA   VEC_IN-1,Y        ; save to RAM
      DEY                     ; decrement index/count
      BNE   LAB_stlp          ; loop if more to do

      JMP   LAB_COLD


ACIAsetup
      LDA #$00                ; write anything to status register for program reset
      STA ACIA_STATUS
      LDA #$0B                ; %0000 1011 = Receiver odd parity check
                              ;              Parity mode disabled
                              ;              Receiver normal mode
                              ;              RTSB Low, trans int disabled
                              ;              IRQB disabled
                              ;              Data terminal ready (DTRB low)
      STA ACIA_COMMAND        ; set command register  
      LDA #$1F                ; %0001 1111 = 19200 Baud
                              ;              External receiver
                              ;              8 bit words
                              ;              1 stop bit
      STA ACIA_CONTROL        ; set control register  
      RTS

; Put the video card back to console mode with the console's standard
; colours (the same as video_reset in boot/boot.s). The card isn't on the
; 6502's reset line, so without this a program that changed its mode or
; palette leaves it that way after reset. Register 1 ($8801) takes a 3-byte
; video address (bank, high, low), register 2 ($8802) writes a byte there,
; register 3 ($8803) acknowledges interrupts. The control registers are at
; $1F400, the palette at $1F000.
VIDEO_ADDR = VDP_BASE + 1
VIDEO_DATA = VDP_BASE + 2
VIDEO_ACK  = VDP_BASE + 3

video_reset
      LDA #$01                ; control registers $1F400
      STA VIDEO_ADDR
      LDA #$F4
      STA VIDEO_ADDR
      STZ VIDEO_ADDR
      LDX #9                  ; MODE 0 (console), backdrop 0, interrupts,
video_reset_ctrl              ; raster line, copper and its address,
      STZ VIDEO_DATA          ; sprites: all 0
      DEX
      BNE video_reset_ctrl
      LDA #$FF                ; clear any pending interrupt
      STA VIDEO_ACK
      LDA #$01                ; palette $1F000
      STA VIDEO_ADDR
      LDA #$F0
      STA VIDEO_ADDR
      STZ VIDEO_ADDR
      LDX #0
video_reset_pal
      LDA video_console_palette,X
      STA VIDEO_DATA
      INX
      CPX #32
      BNE video_reset_pal
      RTS

; Palette entries 0-15, two bytes each (G<<4|B, R): black, red, green,
; yellow, blue, magenta, cyan, white, then the bright ones.
video_console_palette
      .byte $00, $00, $00, $0C, $C0, $00, $C0, $0C, $0C, $00, $0C, $0C, $CC, $00, $CC, $0C
      .byte $88, $08, $00, $0F, $F0, $00, $F0, $0F, $8F, $00, $0F, $0F, $FF, $00, $FF, $0F

ACIAout
      PHA                     ; save A
      LDA ACIA_STATUS         ; Read (and ignore) ACIA status register
      PLA                     ; restore A
      STA ACIA_TX             ; write byte
      STA VDP_BASE
      JSR ACIAdelay           ; delay because of bug
      RTS

ACIAdelay
      PHY                     ; Save Y Reg
      PHX                     ; Save X Reg
DELAY_LOOP
      LDY   #6                ; Get delay value (clock rate in MHz 2 clock cycles)
MINIDLY
      LDX   #$68              ; Seed X reg
DELAY_1
      DEX                     ; Decrement low index
      BNE   DELAY_1           ; Loop back until done
      DEY                     ; Decrease by one
      BNE   MINIDLY           ; Loop until done
      PLX                     ; Restore X Reg
      PLY                     ; Restore Y Reg
DELAY_DONE
      RTS                     ; Delay done, return

ACIAin
      CLI
      CLC
      BIT   HAS_KEY_DATA       ; Check if an IRQ keyboard key is buffered
      BPL   check_acia         ; Bit 7 = 0 means no keyboard data
      LDA   kb_buffer           ; read buffer

; Convert Line Feed ($0A) to Carriage Return ($0D)
      CMP   #$0A
      BNE   irq_not_lf
      LDA   #$0D
irq_not_lf:

      ; Force lowercase ('a'-'z') to uppercase ('A'-'Z')
      CMP   #'a'
      BCC   irq_not_lower
      CMP   #'z'+1
      BCS   irq_not_lower
      AND   #$DF              ; Clear bit 5
irq_not_lower:
      
      STZ   HAS_KEY_DATA        ; clear flag — 65C02 STZ, doesn't touch X or Y
      JSR   ACIAdelay
      SEC                       ; flag byte received
      RTS

check_acia
      LDA   ACIA_STATUS
      AND   #$08
      BEQ   LAB_nobyw
      LDA   ACIA_RX
      SEC
      RTS

LAB_nobyw
      CLC
no_load
no_save
      RTS

; Print A as two hex digits, e.g. $0A -> prints "0A"
; Trashes A, uses stack to preserve the original byte
PrintHex
      PHA                      ; save original byte
      LSR   A                  ; shift high nibble into low nibble
      LSR   A
      LSR   A
      LSR   A
      JSR   PrintNibble        ; print high nibble
      PLA                      ; restore original byte
      AND   #$0F               ; mask low nibble
                                ; fall through to PrintNibble

PrintNibble
      CMP   #$0A
      BCC   LAB_digit          ; branch if 0-9
      CLC
      ADC   #'A'-10             ; convert 10-15 to 'A'-'F'
      JMP   LAB_prnib
LAB_digit
      CLC
      ADC   #'0'                ; convert 0-9 to '0'-'9'
LAB_prnib
      JSR   ACIAout
      RTS

; vector tables

LAB_vec
      .word ACIAin            ; byte in from simulated ACIA / Keyboard
      .word ACIAout           ; byte out to simulated ACIA
      .word no_load           ; null load vector for EhBASIC
      .word no_save           ; null save vector for EhBASIC

; EhBASIC IRQ support
IRQ_CODE
      pha
      txa
      pha
      tya
      pha
      
      ; 1. Notify EhBASIC software polling flag
      LDA   IrqBase           
      LSR                     
      ORA   IrqBase           
      STA   IrqBase           

      ; ----- disable CA1/CB1 interrupt -----
      LDA   #%00010000
      STA   VIA_IER       ; clear CA1/CB1 interrupt enable
      
      NOP                      ; TEMP DEBUG: let keyboard data settle before sampling
      NOP
      ; NOP
      ; NOP

      LDA   #PORT_INPUT
      STA   VIA_DDRB          ; Port B = input (keyboard)

      LDA   VIA_PORTB
      AND   #$7F              ; Mask 7-bit ASCII
      STA   kb_buffer
      
      LDX   #$80
      STX   HAS_KEY_DATA

      ; ----- acknowledge/read IFR so VIA clears internal flags -----
      LDA   #%00010000
      STA   VIA_IFR
    
      ; ----- re-enable CA1/CB1 interrupt -----
      LDA   #%10010000
      STA   VIA_IER       ; set CA1/CB1 interrupt enable

      pla
      tay
      pla
      tax
      pla

      RTI

; EhBASIC NMI support
NMI_CODE
      PHA                     ; save A
      LDA   NmiBase           ; get the NMI flag byte
      LSR                     ; shift the set b7 to b6, and on down ...
      ORA   NmiBase           ; OR the original back in
      STA   NmiBase           ; save the new NMI flag byte
      PLA                     ; restore A
      RTI

END_CODE

; system vectors

      .segment "VECTORS"

      .word NMI_vec           ; NMI vector
      .word RES_vec           ; RESET vector
      .word IRQ_vec           ; IRQ vector

      .end RES_vec            ; set start at reset vector