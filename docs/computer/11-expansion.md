# 11. The expansion connector

**J1** is a 2×20 header with the whole system bus: address and data lines,
the eight I/O selects, the clock and the control lines. The graphics card
connects here.

## Pinout

| Pin | Signal | | Pin | Signal |
| --- | --- | --- | --- | --- |
| 1 | +5 V | | 2 | GND |
| 3 | A0 | | 4 | D0 |
| 5 | A1 | | 6 | D1 |
| 7 | A2 | | 8 | D2 |
| 9 | A3 | | 10 | D3 |
| 11 | A4 | | 12 | D4 |
| 13 | A5 | | 14 | D5 |
| 15 | A6 | | 16 | D6 |
| 17 | A7 | | 18 | D7 |
| 19 | A8 | | 20 | /IO0 (`$8000`, VIA) |
| 21 | A9 | | 22 | /IO1 (`$8400`, ACIA) |
| 23 | A10 | | 24 | /IO2 (`$8800`, graphics card) |
| 25 | A11 | | 26 | /IO3 (`$8C00`) |
| 27 | A12 | | 28 | /IO4 (`$9000`) |
| 29 | A13 | | 30 | /IO5 (`$9400`) |
| 31 | A14 | | 32 | /IO6 (`$9800`) |
| 33 | A15 | | 34 | /IO7 (`$9C00`) |
| 35 | PHI2 (printed **CLK**) | | 36 | /RES |
| 37 | /NMI | | 38 | /IRQ |
| 39 | R/W (printed **/RW**) | | 40 | /RAMWE (printed **/RW2**) |

All signals are 5 V logic. The /IO selects are active low and not
qualified by PHI2. **/RAMWE** is low while PHI2 is high during every write
cycle, at any address.

## Free I/O slots

| Slot | Address |
| --- | --- |
| IO3 | `$8C00–$8FFF` |
| IO4 | `$9000–$93FF` |
| IO5 | `$9400–$97FF` |

IO6 and IO7 (`$9800–$9FFF`) belong to [the ROM switch](#the-rom-switch).

A device with a few registers decodes the low address lines and repeats
through its slot. A device can also decode A10–A12 itself to take several
slots. `$A000–$BFFF` is not decoded; a card can decode it (A15 = 1,
A14 = 0, A13 = 1) for 8 KB of RAM or ROM.

## The ROM switch

One chip lets the shell's `basic` command change from the shell to BASIC. It
also makes the graphics card's
[write strobe](../appendix/e-graphics-card-hardware.md#the-write-strobe). It is
a GAL16V8, programmed with `6502/gal/romswitch.jed`:

```
minipro -p GAL16V8B -w 6502/gal/romswitch.jed
```

Give the type printed on your chip after `-p`.

| GAL pin | Connect to |
| --- | --- |
| 1 | J1 pin 36, /RES |
| 2 | J1 pin 34, /IO7 |
| 3 | J1 pin 32, /IO6 |
| 4 | J1 pin 40, /RAMWE (printed **/RW2**) |
| 5 | J1 pin 24, /IO2 |
| 6 | J1 pin 39, R/W (printed **/RW**) |
| 7–11 | Ground |
| 12–17 | Nothing |
| 18 | ROM pin 1. Disconnect SW2 from it first |
| 19 | The graphics card's level shifter, channel 9 (the write strobe) |
| 20 | +5 V, with 100 nF to ground close to the chip |

> **Note:** /RW and /RW2 are next to each other on J1. Don't swap them: with
> pins 4 and 6 the wrong way round, the screen stays empty.

| Do this | The computer uses |
| --- | --- |
| Reset | The shell |
| Write any value to `$9800` | The shell |
| Write any value to `$9C00` | BASIC |

> **Note:** VIA pin PA4 is where the SD card sends its data. Don't make it an
> output in your own programs while a card is in. A 1 kΩ resistor between the
> card's MISO and PA4 protects both if one does.

## Adding a device

### Write-only device

Store the data bus at the end of a write to the slot, when the data is
valid. The strobe depends on the chip that holds the byte:

| Chip | Strobe | Gate | Connect it to |
| --- | --- | --- | --- |
| 74HC573 | NOR(/IOn, /RAMWE): high during the write | 74HC02 | LE (pin 11) |
| 74HC574 | OR(/IOn, /RAMWE): low during the write | 74HC32 | CLK (pin 11) |

> **Note:** the two strobes can't be swapped. A 74HC574 stores when its
> clock rises. With the NOR strobe that is the start of the write, before
> the data is valid.

The graphics card uses
`/IO2 low AND R/W low` and samples the bus itself
([Graphics card hardware](../appendix/e-graphics-card-hardware.md#the-write-strobe)).

### Readable device

A device drives the data bus only while its select is low, R/W is high and
PHI2 is high. At all other times its outputs are off. 65xx-family chips
take /CS, R/W and PHI2 and do this themselves. For other logic, use a
74HC245 or 74HC541 enabled by `NOT /IOn AND R/W AND PHI2`.

### Interrupts

Pull /IRQ (pin 38) low only through an open-drain or open-collector output
(a 2N7000, a 74HC05 gate). Never drive it high. The device needs a status
bit the handler can test and a way to clear the request.

> **Note:** a second interrupt source works only with the diode on J3
> pins 3–4 ([The IRQ line](04-cpu.md#the-irq-line)).

### Power

The L7805 supplies about 1 A with a heat sink. It dissipates
(input voltage − 5 V) × current. A Pico draws 25–50 mA.

## Timing

At 1.8432 MHz a cycle is 543 ns, with PHI2 high for about half of it.

| Signal | Valid |
| --- | --- |
| Address, R/W | From early in the cycle, while PHI2 is low |
| Write data | From shortly after PHI2 rises until just after it falls |
| Read data | Must be on the bus before PHI2 falls |

Exact figures are in the [W65C02S datasheet](../datasheets/w65c02s.pdf).
