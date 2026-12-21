# 10. Sound and the SD card

## The speaker

A speaker or piezo buzzer is driven from **VIA PA0**. Sound is made by
toggling the pin. The monitor beeps at reset with `speaker_beep`
(`6502/boot/hardware/speaker.s`).

### Tones

The half-period of a square wave, in cycles, is `1,843,200 / (2 × f)`:

| Note | Frequency | Half-period |
| --- | --- | --- |
| A4 | 440 Hz | 2,095 cycles |
| C5 | 523 Hz | 1,762 cycles |
| A5 | 880 Hz | 1,047 cycles |

```asm
; Square wave on PA0. X = half-period in units of 5 cycles, Y = half-periods
tone:
        lda #%00000001
        tsb VIA_DDRA            ; PA0 output, other pins unchanged
@cycle: lda VIA_PORTA
        eor #%00000001          ; toggle PA0
        sta VIA_PORTA
        phx
@wait:  dex                     ; 2 cycles
        bne @wait               ; 3 cycles
        plx
        dey
        bne @cycle
        rts
```

For a tone that runs while the CPU does other work, toggle PA0 from a VIA
timer 1 interrupt ([Timers](07-via.md#timers)).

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

### Software

| | |
| --- | --- |
| `6502/programs/sd_test` | Initialises the card and prints its first two blocks in hex. It imports routines from the mike42 shell ROM and does not link against the monitor ([Known issues](../appendix/i-known-issues.md)) |
| File system | None |
| BASIC `LOAD`, `SAVE` | Do nothing |

The emulator has an SD card on the same pins
([The emulator](../appendix/g-emulator.md#sd-card)).
