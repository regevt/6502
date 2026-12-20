# 7. The VIA

The **W65C22S** Versatile Interface Adapter at `$8000` is the computer's
general-purpose I/O chip: two 8-bit ports, two 16-bit timers, a shift
register, and four handshake lines (CA1, CA2, CB1, CB2) that can raise
interrupts. Its ports come out on headers **J4** (port A) and **J5** (port B).
Datasheet: [w65c22.pdf](../datasheets/w65c22.pdf).

## Registers

| Address | Name | Register |
| --- | --- | --- |
| `$8000` | `VIA_PORTB` | ORB / IRB: port B data |
| `$8001` | `VIA_PORTA` | ORA / IRA: port A data (with handshake) |
| `$8002` | `VIA_DDRB` | port B direction: 1 = output |
| `$8003` | `VIA_DDRA` | port A direction: 1 = output |
| `$8004` | `VIA_T1C_L` | timer 1 counter low (read clears T1's flag) / latch low |
| `$8005` | `VIA_T1C_H` | timer 1 counter high (write starts the timer) |
| `$8006` | `VIA_T1L_L` | timer 1 latch low |
| `$8007` | `VIA_T1L_H` | timer 1 latch high |
| `$8008` | `VIA_T2C_L` | timer 2 low |
| `$8009` | `VIA_T2C_H` | timer 2 high (write starts it) |
| `$800A` | `VIA_SR` | shift register |
| `$800B` | `VIA_ACR` | auxiliary control: timer modes, shift register mode, latching |
| `$800C` | `VIA_PCR` | peripheral control: CA1/CA2/CB1/CB2 modes |
| `$800D` | `VIA_IFR` | interrupt flags |
| `$800E` | `VIA_IER` | interrupt enable |
| `$800F` | `VIA_PORTA_2` | port A data, without handshake |

The names are from `6502/boot/hardware/via.s`.

### Interrupt flags and enables

| Bit | Source |
| --- | --- |
| 7 | IFR: any enabled flag set (the /IRQ output). IER: write 1 = set the bits that are 1, 0 = clear them |
| 6 | timer 1 |
| 5 | timer 2 |
| 4 | CB1 edge |
| 3 | CB2 edge |
| 2 | shift register |
| 1 | CA1 edge |
| 0 | CA2 edge |

Writing to IER: `%1xxxxxxx` enables the sources whose bits are 1;
`%0xxxxxxx` disables them. `LDA #$7F`, `STA VIA_IER` turns all of them off.
Clear a flag by writing 1 to it in IFR (or by reading/writing the port that
goes with it).

### PCR: edge modes

| Bits | Line | Setting used here |
| --- | --- | --- |
| 0 | CA1 edge: 0 falling, 1 rising | monitor: rising |
| 1–3 | CA2 mode | input, falling edge |
| 4 | CB1 edge: 0 falling, 1 rising | rising (keyboard strobe) |
| 5–7 | CB2 mode | input, falling edge |

## What each pin does on this machine

### Port A (J4)

| Pin | Used for | Direction |
| --- | --- | --- |
| PA0 | speaker | output |
| PA1 | free | |
| PA2 | SD card CLK | output |
| PA3 | SD card CS (active low) | output |
| PA4 | SD card MISO (data from the card) | input |
| PA5 | SD card MOSI (data to the card) | output |
| PA6, PA7 | free | |
| CA1 | free (the monitor enables its interrupt: see [Known issues](14-known-issues.md)) | |
| CA2 | free | |

### Port B (J5)

| Pin | Used for | Direction |
| --- | --- | --- |
| PB0–PB6 | keyboard: 7-bit ASCII from the adapter | input |
| PB7 | keyboard adapter (always 0) | input |
| CB1 | keyboard strobe: a rising edge per key | interrupt |
| CB2 | free | |

### Header pinout

Both headers are 2×6, with power on the first two pins:

| J4 pin | Signal | | J5 pin | Signal |
| --- | --- | --- | --- | --- |
| 1 | +5 V | | 1 | +5 V |
| 2 | GND | | 2 | GND |
| 3 | CA1 | | 3 | CB1 |
| 4 | CA2 | | 4 | CB2 |
| 5, 6 | PA0, PA1 | | 5, 6 | PB0, PB1 |
| 7, 8 | PA2, PA3 | | 7, 8 | PB2, PB3 |
| 9, 10 | PA4, PA5 | | 9, 10 | PB4, PB5 |
| 11, 12 | PA6, PA7 | | 11, 12 | PB6, PB7 |

## Using the ports

```asm
        lda #%00101101          ; PA0, PA2, PA3, PA5 outputs
        sta VIA_DDRA
        lda VIA_PORTA
        ora #%00000001          ; PA0 high
        sta VIA_PORTA
```

Read-modify-write the port so you don't disturb the other pins (and do it
with interrupts off if an interrupt handler also writes the port).

Reading an output pin returns the value you wrote; reading an input pin
returns the level on it.

## Timers

The timers count down at the CPU clock rate (PHI2).

**Timer 1** can be one-shot or free-running (ACR bits 6–7). Free-running
with the latch set to *n*, it sets its flag every *n* + 2 cycles: a steady
"tick" interrupt. It can also toggle PB7, but on this machine PB7 belongs to
the keyboard adapter, so don't enable that (ACR bit 7).

```asm
; Timer 1: an interrupt every 10,000 cycles
        lda #%01000000          ; T1 free-running, PB7 untouched
        sta VIA_ACR
        lda #<(10000 - 2)
        sta VIA_T1C_L
        lda #>(10000 - 2)
        sta VIA_T1C_H           ; starts counting
        lda #%11000000          ; enable the T1 interrupt
        sta VIA_IER
```

**Timer 2** is a one-shot (or counts pulses on PB6). Handy for a delay you
poll: write the count, then wait for IFR bit 5.

Remember that both ROMs' interrupt handlers treat every interrupt as a key
press. Enable timer interrupts only with your own handler, or poll the flags
in IFR with interrupts off.

## The shift register

The shift register can send or receive 8 bits on CB2 with a clock on CB1. On
this machine CB1 is the keyboard strobe, so the shift register can't be used
without moving the keyboard. (It would make a much faster SD card interface
than bit-banging; something to consider for a future board.)
