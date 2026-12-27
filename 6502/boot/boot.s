.setcpu "65C02"
; Boot ROM for 6502 computer: the reset code, Wozmon and the keyboard handler.
; Reset ends in the shell (shell.s); its "mon" command starts Wozmon.
; backup/boot.s is the version that started in Wozmon.

.export OUTCH, keyboard, ACIA_STATUS, ACIA_DATA, monitor
.export VIA_PORTA, VIA_DDRA, VDP_BASE
.exportzp HAS_KEY_DATA
; for the assembler's list of names (shell.s)
.export RESET, ECHO, PRBYTE, PRHEX, GETLINE, IN, irq, irq_vector, speaker_beep, acia_delay
.export ACIA_COMMAND, ACIA_CONTROL, VIA_PORTB, VIA_DDRB, VIA_SR, VIA_ACR, VIA_PCR
.export VIA_IFR, VIA_IER, VIA_T1C_L, VIA_T1C_H, VIA_T1L_L, VIA_T1L_H, VIA_T2C_L, VIA_T2C_H
.import shell_start, shell_return

.include "hardware/acia.s"
.include "hardware/via.s"
.include "hardware/speaker.s"

.segment "CODE"

XAML  = $24                            ; Last "opened" location Low
XAMH  = $25                            ; Last "opened" location High
STL   = $26                            ; Store address Low
STH   = $27                            ; Store address High
L     = $28                            ; Hex value parsing Low
H     = $29                            ; Hex value parsing High
YSAV  = $2A                            ; Used to see if hex value is given
MODE  = $2B                            ; $00=XAM, $7F=STOR, $AE=BLOCK XAM
ATSOL = $2C                            ; Bit 7 set = cursor at start of line (see ECHO)

HAS_KEY_DATA = $02

IN    = $0200                          ; Input buffer ($0200-$027F)
irq_vector = $02FE                     ; 2 bytes: the IRQ handler; RESET sets it to irq
.globalzp kb_wptr, kb_rptr, kb_flags   ; zero page, defined in hardware/keyboard.s

PORT_INPUT  = %00000000
PORT_OUTPUT = %11111111

VDP_BASE  = $8800               ; Data Port     (A0 = 0)

RESET:
    ; Configure VIA CA1 interrupt on positive edge
    LDA #%00010001   ; CA1/CB1 positive edge
    STA VIA_PCR

    ; enable CA1 interrupt (write with bit7=1 to set bits)
    ; bit7=1 (set), bit1=1 (CA1 interrupt enable) --> %10000010
    LDA #%10010010
    STA VIA_IER

    ; Port A
    lda #$01
    sta VIA_DDRA                ; Set PA0 OUTPUT
    lda #$00                    
    sta VIA_PORTA

    ; Port B
    LDA #PORT_INPUT
    STA VIA_DDRB          ; Port B = input (keyboard)
    LDA #0
    STA VIA_PORTB

    lda #$00
    sta kb_flags
    sta kb_wptr
    sta kb_rptr
    ; JSR SHELL_NEWLINE

    LDA     #$1F            ; 8-N-1, 19200 baud.
    STA     ACIA_CONTROL
    LDA     #$0B            ; No parity, no echo, no interrupts.
    STA     ACIA_COMMAND

    JSR     video_reset     ; the video card keeps its state over a 6502 reset

    ; The IRQ vector at $FFFE jumps through irq_vector, so a program can put
    ; its own handler first (and pass the keyboard's interrupts on to irq).
    LDA     #<irq
    STA     irq_vector
    LDA     #>irq
    STA     irq_vector+1

    ; Interrupts on only now: a card interrupt left on by the last program
    ; is switched off by video_reset, so it can't reach the keyboard handler.
    CLI

    JSR     speaker_beep
    JMP     shell_start

monitor:                    ; Wozmon
    STZ     ATSOL           ; Cursor not known to be at a line start.
    LDA     #$1B            ; Begin with escape.
NOTCR:
                CMP     #$08           ; Backspace key?
                BEQ     BACKSPACE      ; Yes.
                CMP     #$1B           ; ESC?
                BEQ     ESCAPE         ; Yes.
                INY                    ; Advance text index.
                BPL     NEXTCHAR       ; Auto ESC if line longer than 127.

ESCAPE:
                LDA     #$5C           ; "\".
                JSR     ECHO           ; Output it.

GETLINE:
                LDA     #$0D           ; New line (ECHO adds the LF)
                JSR     ECHO

                LDY     #$01           ; Initialize text index.
BACKSPACE:      DEY                    ; Back up text index.
                BMI     GETLINE        ; Beyond start of line, reinitialize.

NEXTCHAR:
                JSR     keyboard
                BIT     HAS_KEY_DATA
                BMI     keyboard_has_data
                LDA     ACIA_STATUS    ; Check status.
                AND     #$08           ; Key ready?
                BEQ     NEXTCHAR       ; Loop until ready.
                LDA     ACIA_DATA      ; Load character. B7 will be '0'.
keyboard_has_data:
                STA     IN,Y           ; Add to text buffer.
                JSR     ECHO           ; Display character.
                CMP     #$0D           ; CR?
                BNE     NOTCR          ; No.

                LDY     #$FF           ; Reset text index.
                LDA     #$00           ; For XAM mode.
                TAX                    ; X=0.
SETBLOCK:
                ASL
SETSTOR:
                ASL                    ; Leaves $7B if setting STOR mode.
                STA     MODE           ; $00 = XAM, $74 = STOR, $B8 = BLOK XAM.
BLSKIP:
                INY                    ; Advance text index.
NEXTITEM:
                LDA     IN,Y           ; Get character.
                CMP     #$0D           ; CR?
                BEQ     GETLINE        ; Yes, done this line.
                CMP     #$2E           ; "."?
                BCC     BLSKIP         ; Skip delimiter.
                BEQ     SETBLOCK       ; Set BLOCK XAM mode.
                CMP     #$3A           ; ":"?
                BEQ     SETSTOR        ; Yes, set STOR mode.
                CMP     #$52           ; "R"?
                BEQ     RUN            ; Yes, run user program.
                AND     #$DF           ; Small letters, too.
                CMP     #$51           ; "Q"?
                BEQ     QUIT           ; Yes, back to the shell.
                STX     L              ; $00 -> L.
                STX     H              ;    and H.
                STY     YSAV           ; Save Y for comparison

NEXTHEX:
                LDA     IN,Y           ; Get character for hex test.
                EOR     #$30           ; Map digits to $0-9.
                CMP     #$0A           ; Digit?
                BCC     DIG            ; Yes.
                ADC     #$88           ; Map letter "A"-"F" to $FA-FF.
                CMP     #$FA           ; Hex letter?
                BCC     NOTHEX         ; No, character not hex.
DIG:
                ASL
                ASL                    ; Hex digit to MSD of A.
                ASL
                ASL

                LDX     #$04           ; Shift count.
HEXSHIFT:
                ASL                    ; Hex digit left, MSB to carry.
                ROL     L              ; Rotate into LSD.
                ROL     H              ; Rotate into MSD's.
                DEX                    ; Done 4 shifts?
                BNE     HEXSHIFT       ; No, loop.
                INY                    ; Advance text index.
                BNE     NEXTHEX        ; Always taken. Check next character for hex.

NOTHEX:
                CPY     YSAV           ; Check if L, H empty (no hex digits).
                BEQ     ESCAPE         ; Yes, generate ESC sequence.

                BIT     MODE           ; Test MODE byte.
                BVC     NOTSTOR        ; B6=0 is STOR, 1 is XAM and BLOCK XAM.

                LDA     L              ; LSD's of hex data.
                STA     (STL,X)        ; Store current 'store index'.
                INC     STL            ; Increment store index.
                BNE     NEXTITEM       ; Get next item (no carry).
                INC     STH            ; Add carry to 'store index' high order.
TONEXTITEM:     JMP     NEXTITEM       ; Get next command item.

RUN:
                JSR     RUNPROG        ; Call the program at the XAM index: its RTS
                JMP     GETLINE        ;  comes back here, to a new command line.
QUIT:           JMP     shell_return
RUNPROG:        JMP     (XAML)         ; (No JSR (addr) on the 65C02: JSR here, then JMP.)

NOTSTOR:
                BMI     XAMNEXT        ; B7 = 0 for XAM, 1 for BLOCK XAM.

                LDX     #$02           ; Byte count.
SETADR:         LDA     L-1,X          ; Copy hex data to
                STA     STL-1,X        ;  'store index'.
                STA     XAML-1,X       ; And to 'XAM index'.
                DEX                    ; Next of 2 bytes.
                BNE     SETADR         ; Loop unless X = 0.
                LDA     IN,Y           ; "ADDR:" (a store line)?
                CMP     #$3A
                BEQ     TONEXTITEM     ; Yes, don't print the old contents.
                LDX     #$00           ; X = 0 and Z = 1: print the address.

NXTPRNT:
                BNE     PRDATA         ; NE means no address to print.
                LDA     #$0D           ; CR.
                JSR     ECHO           ; Output it.
                LDA     XAMH           ; 'Examine index' high-order byte.
                JSR     PRBYTE         ; Output it in hex format.
                LDA     XAML           ; Low-order 'examine index' byte.
                JSR     PRBYTE         ; Output it in hex format.
                LDA     #$3A           ; ":".
                JSR     ECHO           ; Output it.

PRDATA:
                LDA     #$20           ; Blank.
                JSR     ECHO           ; Output it.
                LDA     (XAML,X)       ; Get data byte at 'examine index'.
                JSR     PRBYTE         ; Output it in hex format.
XAMNEXT:        STX     MODE           ; 0 -> MODE (XAM mode).
                LDA     XAML
                CMP     L              ; Compare 'examine index' to hex data.
                LDA     XAMH
                SBC     H
                BCS     TONEXTITEM     ; Not less, so no more data to output.

                INC     XAML
                BNE     MOD8CHK        ; Increment 'examine index'.
                INC     XAMH

MOD8CHK:
                LDA     XAML           ; Check low-order 'examine index' byte
                AND     #$07           ; For MOD 8 = 0
                BPL     NXTPRNT        ; Always taken.

PRBYTE:
                PHA                    ; Save A for LSD.
                LSR
                LSR
                LSR                    ; MSD to LSD position.
                LSR
                JSR     PRHEX          ; Output hex digit.
                PLA                    ; Restore A.

PRHEX:
                AND     #$0F           ; Mask LSD for hex print.
                ORA     #$30           ; Add "0".
                CMP     #$3A           ; Digit?
                BCC     ECHO           ; Yes, output it.
                ADC     #$06           ; Add offset for letter.

; Output A on the ACIA and the Pico; A is preserved. A CR goes out as CR LF,
; so lines don't overwrite each other, and is dropped when the cursor is
; already at the start of a line, so there are no blank lines.
ECHO:
                PHA                    ; Save A.
                CMP     #$0D           ; CR?
                BNE     ECHO_CHAR      ; No.
                BIT     ATSOL          ; Already at the start of a line?
                BMI     ECHO_DONE      ; Yes, nothing to do.
                JSR     OUTCH          ; CR
                LDA     #$0A
                JSR     OUTCH          ; LF
                LDA     #$80
                STA     ATSOL          ; Now at the start of a line.
                BRA     ECHO_DONE
ECHO_CHAR:
                JSR     OUTCH
                STZ     ATSOL          ; Something on the line now.
ECHO_DONE:
                PLA                    ; Restore A.
                RTS                    ; Return.

OUTCH:                                 ; Send A to the ACIA and the Pico, then wait.
                STA     ACIA_DATA      ; Output character.
                sta     VDP_BASE
                LDA     #$FF           ; Initialize delay loop.
TXDELAY:        DEC                    ; Decrement A.
                BNE     TXDELAY        ; Until A gets to 0.
                RTS

keyboard:
                LDA     #0
                STA     HAS_KEY_DATA
                SEI
                LDA     kb_rptr
                CMP     kb_wptr
                CLI
                BEQ     keyboard_skip   ; Buffer empty -> HAS_KEY_DATA remains 0

                LDX     kb_rptr
                LDA     kb_buffer, x    ; Read character into A
                INC     kb_rptr

                LDX     #$80            ; Use X to set Bit 7 = 1 without touching A
                STX     HAS_KEY_DATA
keyboard_skip:
                RTS                     ; A holds character, HAS_KEY_DATA = $80

; Put the video card back to console mode with the console's standard
; colours. The card isn't on the 6502's reset line, so without this a
; program that changed its mode or palette leaves it that way after reset.
; Register 1 ($8801) takes a 3-byte video address (bank, high, low),
; register 2 ($8802) writes a byte there, register 3 ($8803) acknowledges
; interrupts. The control registers are at $1F400, the palette at $1F000.
VIDEO_ADDR = VDP_BASE + 1
VIDEO_DATA = VDP_BASE + 2
VIDEO_ACK  = VDP_BASE + 3

video_reset:
                LDA     #$01            ; control registers $1F400
                STA     VIDEO_ADDR
                LDA     #$F4
                STA     VIDEO_ADDR
                STZ     VIDEO_ADDR
                LDX     #9              ; MODE 0 (console), backdrop 0,
@ctrl:          STZ     VIDEO_DATA      ; interrupts, raster line, copper
                DEX                     ; and its address, sprites: all 0
                BNE     @ctrl
                LDA     #$FF            ; clear any pending interrupt
                STA     VIDEO_ACK
                LDA     #$01            ; palette $1F000
                STA     VIDEO_ADDR
                LDA     #$F0
                STA     VIDEO_ADDR
                STZ     VIDEO_ADDR
                LDX     #0
@pal:           LDA     video_console_palette,X
                STA     VIDEO_DATA
                INX
                CPX     #32
                BNE     @pal
                RTS

; Palette entries 0-15, two bytes each (G<<4|B, R): black, red, green,
; yellow, blue, magenta, cyan, white, then the bright ones.
video_console_palette:
        .byte $00, $00, $00, $0C, $C0, $00, $C0, $0C, $0C, $00, $0C, $0C, $CC, $00, $CC, $0C
        .byte $88, $08, $00, $0F, $F0, $00, $F0, $0F, $8F, $00, $0F, $0F, $FF, $00, $FF, $0F

irq:
    pha
    txa
    pha
    tya
    pha

    ; ----- disenable CA1/CB1 interrupt -----
    LDA #%00010010
    STA VIA_IER       ; clear CA1/CB1 interrupt enable

    LDA #PORT_INPUT
    STA VIA_DDRB          ; Port B = input (keyboard)

    ; read key from port b
    LDA VIA_PORTB
    AND #$7F               ; Mask 7-bit ASCII
    
    LDX kb_wptr
    STA kb_buffer, x
    INC kb_wptr

    LDA #0
    STA VIA_PORTB

    ; ----- acknowledge/read IFR so VIA clears internal flags -----
    ; LDA #0
    LDA VIA_IFR
    
    ; ----- re-enable CA1/CB1 interrupt -----
    LDA #%10010010
    STA VIA_IER       ; set CA1/CB1 interrupt enable

    ; restore registers
    pla
    tay
    pla
    tax
    pla
    RTI

nmi:
    RTI

irq_entry:
    JMP (irq_vector)

test_string: .BYTE $0D,$0A,"6502: ",$00

.include "hardware/keyboard.s"
.exportzp kb_wptr, kb_rptr         ; for shell.s

.segment "VECTORS"
    .word   nmi             ; NMI vector
    .word   RESET           ; RESET vector
    .word   irq_entry       ; IRQ vector: through irq_vector in RAM
