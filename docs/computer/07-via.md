# 7. The VIA

The **W65C22S** Versatile Interface Adapter at `$8000` has two 8-bit ports,
two 16-bit timers, a shift register and four handshake lines. Port A is on
header J4, port B on J5. Datasheet: [w65c22.pdf](../datasheets/w65c22.pdf).

## Registers

| Address | Name | Access | Function |
| --- | --- | --- | --- |
| `$8000` | `VIA_PORTB` | R/W | Port B data |
| `$8001` | `VIA_PORTA` | R/W | Port A data, with handshake |
| `$8002` | `VIA_DDRB` | R/W | Port B direction: 1 = output |
| `$8003` | `VIA_DDRA` | R/W | Port A direction: 1 = output |
| `$8004` | `VIA_T1C_L` | R/W | R: timer 1 counter low; clears the T1 flag. W: latch low |
| `$8005` | `VIA_T1C_H` | R/W | Timer 1 counter high. W: load and start |
| `$8006` | `VIA_T1L_L` | R/W | Timer 1 latch low |
| `$8007` | `VIA_T1L_H` | R/W | Timer 1 latch high |
| `$8008` | `VIA_T2C_L` | R/W | R: timer 2 counter low; clears the T2 flag. W: latch low |
| `$8009` | `VIA_T2C_H` | R/W | Timer 2 counter high. W: load and start |
| `$800A` | `VIA_SR` | R/W | Shift register |
| `$800B` | `VIA_ACR` | R/W | Auxiliary control |
| `$800C` | `VIA_PCR` | R/W | Peripheral control |
| `$800D` | `VIA_IFR` | R/W | Interrupt flags |
| `$800E` | `VIA_IER` | R/W | Interrupt enable |
| `$800F` | `VIA_PORTA_2` | R/W | Port A data, no handshake |

Names are from `6502/boot/hardware/via.s`. The registers repeat through
`$83FF`.

### IFR and IER

| Bit | IFR | IER |
| --- | --- | --- |
| 7 | Any enabled flag set (/IRQ active) | W: 1 = set the bits written as 1; 0 = clear them |
| 6 | Timer 1 | Timer 1 |
| 5 | Timer 2 | Timer 2 |
| 4 | CB1 edge | CB1 edge |
| 3 | CB2 edge | CB2 edge |
| 2 | Shift register | Shift register |
| 1 | CA1 edge | CA1 edge |
| 0 | CA2 edge | CA2 edge |

Clear a flag by writing 1 to it in IFR, or by reading or writing the port
that goes with it. `LDA #$7F`, `STA VIA_IER` disables all VIA interrupts.

### PCR

| Bits | Function | Monitor setting |
| --- | --- | --- |
| 0 | CA1 edge: 0 falling, 1 rising | Falling (keyboard clock) |
| 1–3 | CA2 mode | Input, falling edge |
| 4 | CB1 edge: 0 falling, 1 rising | Falling |
| 5–7 | CB2 mode | Input, falling edge |

### ACR

| Bits | Function |
| --- | --- |
| 7 | 1 = timer 1 drives PB7 |
| 6 | Timer 1: 0 one-shot, 1 free-running |
| 5 | Timer 2: 0 one-shot, 1 count PB6 pulses |
| 2–4 | Shift register mode |
| 1 | Port B input latching |
| 0 | Port A input latching |

> **Note:** the keyboard uses timer 2. Keep ACR bit 5 at 0.

## Port pins

### Port A (J4)

| Pin | Function | Direction |
| --- | --- | --- |
| PA0 | Free | |
| PA1 | Sound chip BDIR | Out |
| PA2 | SD card CLK | Out |
| PA3 | SD card /CS | Out |
| PA4 | SD card MISO | In |
| PA5 | SD card MOSI | Out |
| PA6 | Sound chip BC1 | Out |
| PA7 | Keyboard data | In |
| CA1 | Keyboard clock | Interrupt |
| CA2 | Free | |

### Port B (J5)

| Pin | Function | Direction |
| --- | --- | --- |
| PB0–PB7 | Sound chip DA0–DA7 | Out |
| CB1, CB2 | Free | |

Header pinouts are in [Connectors](../appendix/d-connectors.md#j4-and-j5-via-ports).

## Using the ports

```asm
        lda #%00101101          ; PA0, PA2, PA3, PA5 outputs
        sta VIA_DDRA
        lda VIA_PORTA_2
        ora #%00000001          ; PA0 high, other pins unchanged
        sta VIA_PORTA_2
```

> **Note:** for port A, use `VIA_PORTA_2` (`$800F`), as here. With
> `VIA_PORTA`, a key can get lost. Keep PA7 an input: it belongs to the
> keyboard.

Reading a port returns the written value for output pins and the pin level
for input pins.

> **Note:** change port bits with read-modify-write, and with interrupts
> disabled if an interrupt handler writes the same port.

## Timers

The timers count down at the CPU clock rate.

**Timer 1**, free-running with latch *n*, sets its flag every *n* + 2
cycles:

```asm
; Timer 1 interrupt every 10,000 cycles
        lda #%01000000          ; T1 free-running, PB7 not driven
        sta VIA_ACR
        lda #<(10000 - 2)
        sta VIA_T1C_L
        lda #>(10000 - 2)
        sta VIA_T1C_H           ; load and start
        lda #%11000000          ; enable the T1 interrupt
        sta VIA_IER
```

**Timer 2** is a one-shot, or counts pulses on PB6. For a delay, write the
count and poll IFR bit 5. The keyboard uses it too: turn interrupts off
(`SEI`) while you do.

> **Note:** the ROMs' interrupt handlers only know the keyboard's interrupt.
> Enable timer interrupts only with your own handler
> ([Your own interrupt handler](05-monitor.md#your-own-interrupt-handler)),
> or poll IFR with interrupts disabled.

## Shift register

The shift register clocks data on CB1 and moves it on CB2. Both are free.
