# 10. Sound and the SD card

## The speaker

A small speaker (or piezo buzzer) is driven from **VIA PA0**. There's no sound
chip: the CPU makes sound by switching the pin on and off. The monitor beeps
once at reset with `speaker_beep` (`6502/boot/hardware/speaker.s`).

### Making a tone

A square wave is the pin toggling at a steady rate. The half-period in
cycles is `clock / (2 × frequency)`: at 1.8432 MHz, 440 Hz needs a toggle
every 2,095 cycles.

```asm
; Square wave on PA0: X = half-period in units of ~5 cycles, Y = cycles to play
tone:
        lda #%00000001
        tsb VIA_DDRA            ; PA0 output (65C02 TSB: set bit, keep the rest)
@cycle: lda VIA_PORTA
        eor #%00000001          ; flip PA0
        sta VIA_PORTA
        phx
@wait:  dex                     ; 2 cycles
        bne @wait               ; 3 cycles
        plx
        dey
        bne @cycle
        rts
```

For a tone that doesn't keep the CPU busy, use VIA timer 1 in free-running
mode with an interrupt that flips PA0 (see [The VIA](07-via.md#timers)).

The [**AY-3-8910** datasheet](../datasheets/AY-3-8910A.pdf) is in `docs/datasheets/`: a three-voice sound chip that
would fit in a free I/O slot, if you want real sound later.

> **Note.** `speaker_beep` in `6502/boot/hardware/speaker.s` has a bug: it writes
> `ORA %00000001` and `AND %11111110` without `#`, so it combines port A with
> the bytes at zero page `$01` and `$FE` instead of the constants. See
> [Known issues](14-known-issues.md).

## The SD card

An SD card socket is wired to VIA port A and driven in **SPI mode** by bit-banging:
the program sets and reads the pins one bit at a time.

| VIA pin | SD signal | Direction |
| --- | --- | --- |
| PA2 | CLK | out |
| PA3 | CS (active low) | out |
| PA4 | MISO / DO | in |
| PA5 | MOSI / DI | out |

SD cards run at 3.3 V, so the 5 V VIA pins need level shifting between them
(SD card modules for microcontrollers usually include a regulator and a
shifter).

### Status

This is work in progress:

- `6502/programs/sd_test` (an assembly file without the `.s`) initialises the card
  and prints its first two 512-byte blocks in hex. It comes from the mike42
  project and imports routines from the mike42 shell ROM (`acia_print_char`,
  `shell_newline`, `hex_print_byte`, `sys_exit`, …), which the current
  monitor doesn't have. It runs in the emulator's tests with stand-ins for
  those routines (`emulator/src/test/fixtures/sd-stubs.s`), but not on the
  board with today's ROM.
- There's no file system code yet, and BASIC's `LOAD`/`SAVE` do nothing.

### How the SPI exchange works

SPI mode 0: the clock idles low; data changes while the clock is low and is
read on the rising edge. To send and receive one bit:

1. put the next bit on MOSI (PA5),
2. raise CLK (PA2),
3. read MISO (PA4),
4. lower CLK.

Eight of those per byte, with CS low for the whole command. Initialising a
card is a fixed sequence: at least 74 clocks with CS high, then `CMD0` (go
idle), `CMD8` (check voltage), `ACMD41` repeated until the card is ready,
`CMD58` (read the OCR, to learn whether addresses are bytes or blocks). Then
`CMD17` reads one 512-byte block. `sd_test` does exactly this; read it
alongside the [SD Physical Layer Simplified Specification](https://www.sdcard.org/downloads/pls/).

Bit-banging is slow: around 100 cycles a bit, so reading a 512-byte block
takes about 0.4 million cycles (a fifth of a second at 1.8432 MHz).

### In the emulator

The emulator has an SD card on the same pins, backed by a disk image file
(`sdcard` in `machine.json`). It understands the commands above and many
more, saves written blocks back into the image, and its Debugger tab shows
the card's state and the last commands. See
[The emulator](13-emulator.md#sd-card).
