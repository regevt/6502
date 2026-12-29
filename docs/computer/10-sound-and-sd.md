# 10. Sound and the SD card

## The sound chip

An AY-3-8910 plays three notes at once, plus noise. It is connected to the
VIA: port B carries the numbers, and two pins of port A tell the chip what to
do with them. Once a note is set, it keeps playing while your program does
other things.

### Wiring the sound chip

| AY pin | Name | Connect to |
| --- | --- | --- |
| 37 | DA0 | PB0 (J5 pin 5) |
| 36 | DA1 | PB1 (J5 pin 6) |
| 35 | DA2 | PB2 (J5 pin 7) |
| 34 | DA3 | PB3 (J5 pin 8) |
| 33 | DA4 | PB4 (J5 pin 9) |
| 32 | DA5 | PB5 (J5 pin 10) |
| 31 | DA6 | PB6 (J5 pin 11) |
| 30 | DA7 | PB7 (J5 pin 12) |
| 27 | BDIR | PA1 (J4 pin 6), and 10 kΩ to ground |
| 29 | BC1 | PA6 (J4 pin 11), and 10 kΩ to ground |
| 28 | BC2 | +5 V |
| 25 | A8 | +5 V |
| 24 | /A9 | Ground |
| 22 | Clock | CLK (J1 pin 35) |
| 23 | /RESET | /RES (J1 pin 36) |
| 40 | Vcc | +5 V |
| 1 | Vss | Ground |

Put a 100 nF capacitor between pins 40 and 1, close to the chip. Leave pins 2,
5, 26 and 39 open. Pins 6 to 21 are 16 extra input and output pins: leave them open
if you don't use them.

The sound comes out of pins 4 (A), 3 (B) and 38 (C). For a mono line-out:

| Part | From | To |
| --- | --- | --- |
| Wire | Pins 4, 3 and 38 | Each other |
| 1 kΩ | The joined pins | Ground |
| Capacitor, 1 to 10 µF | The joined pins (+ side) | Tip and ring of a 3.5 mm socket |
| Wire | Ground | Sleeve of the socket |

> **Important:** connect the socket's sleeve. Without it the speakers buzz,
> even with the computer switched off.

The output is for speakers with their own amplifier. It is too weak for
headphones or a bare speaker.

### Playing a note

This program plays an A (440 Hz) on channel A:

```asm
; sound.s: play an A (440 Hz) on channel A
.setcpu "65C02"
.import VIA_PORTA_2, VIA_DDRA, VIA_PORTB, VIA_DDRB

NOTHING = %10111101             ; and: BDIR and BC1 off
REG     = %01000010             ; ora: BDIR and BC1 on
DATA    = %00000010             ; ora: BDIR on

.segment "CODE"
start:  lda VIA_PORTA_2
        and #NOTHING
        sta VIA_PORTA_2
        lda VIA_DDRA
        ora #REG
        sta VIA_DDRA            ; PA1 and PA6 are outputs
        lda #$FF
        sta VIA_DDRB            ; port B is output

        ldx #$00                ; channel A tone, low byte
        ldy #$06
        jsr send_cmd
        ldx #$01                ; channel A tone, high part
        ldy #$01
        jsr send_cmd
        ldx #$07                ; mixer: only tone A on
        ldy #$3E
        jsr send_cmd
        ldx #$08                ; channel A volume: full
        ldy #$0F
        jsr send_cmd

loop:   bra loop

; Put Y in register X of the sound chip
send_cmd:
        sei
        stx VIA_PORTB           ; the register number
        lda VIA_PORTA_2
        ora #REG
        sta VIA_PORTA_2         ; "take the register number"
        and #NOTHING
        sta VIA_PORTA_2         ; "nothing"

        sty VIA_PORTB           ; the value
        lda VIA_PORTA_2
        ora #DATA
        sta VIA_PORTA_2         ; "take the value"
        and #NOTHING
        sta VIA_PORTA_2         ; "nothing"
        cli
        rts
```

The note plays until you press Reset. To get the prompt back while it plays,
write `rts` in place of `loop: bra loop`.

BDIR and BC1 tell the chip what to do:

| BDIR (PA1) | BC1 (PA6) | The chip |
| --- | --- | --- |
| 0 | 0 | Does nothing, whatever is on port B |
| 1 | 1 | Takes the register number from port B |
| 1 | 0 | Takes the value from port B |
| 0 | 1 | Puts the register's value on port B. Make port B an input first |

> **Important:** change port B only while the chip does nothing. Until then it
> follows port B, and ends up with the last number it saw. Go back to
> "nothing" within 10 µs (18 cycles) after "take the value".

### Notes

The tone number is `115,200 / frequency`. The middle octave:

| Note | Number | Low byte | High part | | Note | Number | Low byte | High part |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| C | 440 | `$B8` | `$01` | | F# | 311 | `$37` | `$01` |
| C# | 416 | `$A0` | `$01` | | G | 294 | `$26` | `$01` |
| D | 392 | `$88` | `$01` | | G# | 277 | `$15` | `$01` |
| D# | 370 | `$72` | `$01` | | A | 262 | `$06` | `$01` |
| E | 349 | `$5D` | `$01` | | A# | 247 | `$F7` | `$00` |
| F | 330 | `$4A` | `$01` | | B | 233 | `$E9` | `$00` |

One octave higher is half the number, one octave lower is double.

### Sound chip registers

The chip's data manual numbers the registers in octal: its R10 is register 8.

| Register | Data manual | Sets | Values |
| --- | --- | --- | --- |
| 0 | R0 | Channel A tone, low byte | 0–255 |
| 1 | R1 | Channel A tone, high part | 0–15 |
| 2 | R2 | Channel B tone, low byte | 0–255 |
| 3 | R3 | Channel B tone, high part | 0–15 |
| 4 | R4 | Channel C tone, low byte | 0–255 |
| 5 | R5 | Channel C tone, high part | 0–15 |
| 6 | R6 | Noise: low numbers hiss, high numbers rumble | 0–31 |
| 7 | R7 | Mixer | See below |
| 8 | R10 | Channel A volume | 0–15, or 16 for the envelope |
| 9 | R11 | Channel B volume | 0–15, or 16 for the envelope |
| 10 | R12 | Channel C volume | 0–15, or 16 for the envelope |
| 11 | R13 | Envelope time, low byte | 0–255 |
| 12 | R14 | Envelope time, high byte | 0–255 |
| 13 | R15 | Envelope shape. Writing it starts the envelope | 0–15 |
| 14 | R16 | The chip's own port A | 0–255 |
| 15 | R17 | The chip's own port B | 0–255 |

**Register 7, the mixer.** For sound, 0 is on and 1 is off:

| Bit | 7 | 6 | 5 | 4 | 3 | 2 | 1 | 0 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Sets | Port B: 1 = output | Port A: 1 = output | Noise C | Noise B | Noise A | Tone C | Tone B | Tone A |

| Value | Plays |
| --- | --- |
| `$3E` | Tone on A |
| `$38` | Tone on A, B and C |
| `$37` | Noise on A |
| `$3F` | No tone or noise |

To silence a channel, set its volume to 0.

**Registers 11 to 13, the envelope** changes the volume for you. All channels share
it. Its time is `7,200 × seconds`: half a second is 3,600 (`$10` in register 11,
`$0E` in register 12). The shapes:

| Shape | Volume |
| --- | --- |
| 0 | Fades out, then silence |
| 4 | Rises, then silence |
| 8 | Fades out, again and again |
| 10 | Down and up, again and again |
| 11 | Fades out, then stays at full |
| 12 | Rises, again and again |
| 13 | Rises, then stays at full |
| 14 | Up and down, again and again |

For a bell, add this to the program above, in place of the volume:

```asm
        ldx #$0B                ; envelope time: 3,600, half a second
        ldy #$10
        jsr send_cmd
        ldx #$0C
        ldy #$0E
        jsr send_cmd
        ldx #$08                ; channel A follows the envelope
        ldy #$10
        jsr send_cmd
        ldx #$0D                ; shape 0: fade out. The note starts here
        ldy #$00
        jsr send_cmd
```

The full story is in the chip's
[data manual](../datasheets/AY-3-8910-manual-1979.pdf). The
[emulator](../appendix/g-emulator.md#sound-chip) has the sound chip too.

## The SD card

An SD card socket is wired to VIA port A. The card runs in **SPI mode**,
driven bit by bit in software.

| VIA pin | SD signal | Direction |
| --- | --- | --- |
| PA2 | CLK | Out |
| PA3 | /CS | Out |
| PA4 | MISO (DO) | In |
| PA5 | MOSI (DI) | Out |

SD cards are 3.3 V devices: the socket needs a regulator and level
shifters, as on most SD card modules for microcontrollers.

To work with the files on a card, use the commands of
[the shell](05-monitor.md#the-shell). To read or write files from a program, use the SD card library
([Printing a file from the SD card](12-programming.md#printing-a-file-from-the-sd-card)).
Format the card FAT16.

### SPI exchange

SPI mode 0: CLK idles low; data changes while CLK is low and is sampled on
the rising edge. One bit:

1. put the bit on MOSI (PA5);
2. raise CLK (PA2);
3. read MISO (PA4);
4. lower CLK.

Eight bits make a byte; /CS stays low for a whole command.

### Card initialisation

| Step | Command | Purpose |
| --- | --- | --- |
| 1 | 74+ clocks, /CS high | Wake the card |
| 2 | `CMD0` | Go idle (enter SPI mode) |
| 3 | `CMD8` | Check the voltage range |
| 4 | `ACMD41`, repeated | Wait until the card is ready |
| 5 | `CMD58` | Read the OCR: byte or block addressing |
| 6 | `CMD17` | Read one 512-byte block |

The commands are in the
[SD Physical Layer Simplified Specification](https://www.sdcard.org/downloads/pls/).
At about 100 cycles a bit, one 512-byte block takes about 0.4 million
cycles (0.2 s).
