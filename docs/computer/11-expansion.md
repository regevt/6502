# 11. The expansion connector

**J1** is a 2×20 pin header with the whole system bus on it: every address
and data line, the eight I/O selects, the clock and the control lines. The VGA
card plugs in here, and so would anything else you add.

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
| 23 | A10 | | 24 | /IO2 (`$8800`, VGA card) |
| 25 | A11 | | 26 | /IO3 (`$8C00`) |
| 27 | A12 | | 28 | /IO4 (`$9000`) |
| 29 | A13 | | 30 | /IO5 (`$9400`) |
| 31 | A14 | | 32 | /IO6 (`$9800`) |
| 33 | A15 | | 34 | /IO7 (`$9C00`) |
| 35 | PHI2 | | 36 | /RES |
| 37 | /NMI | | 38 | /IRQ |
| 39 | R/W | | 40 | /RAMWE |

All signals are 5 V logic. The I/O selects are active low and are **not**
qualified by the clock (see [Address decoding](02-memory-map.md#io)).
`/RAMWE` is the RAM's write strobe: low exactly while PHI2 is high during
**any** write cycle, whatever the address.

## Free I/O slots

| Slot | Address | Status |
| --- | --- | --- |
| IO3 | `$8C00–$8FFF` | free on the schematic (older notes call it the IRQ controller) |
| IO4 | `$9000–$93FF` | free |
| IO5 | `$9400–$97FF` | free |
| IO6 | `$9800–$9BFF` | free |
| IO7 | `$9C00–$9FFF` | free |

Each slot is 1 KB. A device with few registers uses the low address lines to
pick a register and ignores the rest (so it repeats through the slot); a
device with memory (a RAM card, a video card with directly mapped memory) can
use the whole 1 KB, or decode A10–A12 itself to take several slots.

`$A000–$BFFF` isn't decoded at all; a card could decode it itself
(A15 = 1, A14 = 0, A13 = 1) for 8 KB of extra RAM or ROM.

## Adding a device

### A write-only device (a latch, a display, the VGA card)

Store the data bus into the device on the end of a write to its slot:

```
strobe (active high) = /IOn low AND /RAMWE low
                     = NOR(/IOn, /RAMWE)            one 74HC02 gate
```

`/RAMWE` already combines "write" and "PHI2 high", so the device latches when
the strobe falls (the end of PHI2), when the data is certainly valid. A
74HC574 or 74HC573 latch clocked or enabled by this strobe holds the byte for
slower logic.

The VGA card uses a simpler strobe, `/IO2 low AND R/W low`, high for the whole
write cycle, with A0 and A1 to pick one of four registers; the Pico itself
picks the moment to read the bus (see
[the graphics card's hardware chapter](../graphics-card/01-hardware.md#the-write-strobe)).

### A readable device

A device that answers reads must drive the data bus **only** while:

- its select is low,
- R/W is high (a read), and
- PHI2 is high.

At all other times its outputs must be off (high impedance), or it will fight
the CPU, RAM or ROM. Most 65xx-family chips (VIA, ACIA, the AY-3-8910 with a
little glue) take /CS, R/W and PHI2 directly and do this themselves. For
anything else, use a 74HC245 or 74HC541 buffer enabled by
`NOT /IOn AND R/W AND PHI2`.

### Interrupts

Pull /IRQ (pin 38) low **only** with an open-drain or open-collector output
(a 2N7000, a 74HC05 gate, a chip with an open-drain IRQ pin). Never drive it
high: other chips share the line. The device needs a register bit that says
"it was me" and a way to clear the request, so the interrupt handler can
find and silence it.

On this board the VIA's IRQB drives the line high when idle, so a second
interrupt source only works once the J3 jumper on pins 3–4 is replaced by a
diode: see [The IRQ line](03-cpu-clock-reset.md#the-irq-line).

### Power

The board's 5 V comes from an L7805 regulator, good for about 1 A with a
heat sink; the board itself uses little. A Pico draws about 25–50 mA. Add up
the cards you plug in and keep well under the regulator's limit (it gets
hot: the input voltage minus 5 V, times the current, is burned in it).

## Timing

At 1.8432 MHz a clock cycle is 543 ns and PHI2 is high for about half of it.
Within that time:

- addresses and R/W are stable from early in the cycle (while PHI2 is low),
- on a write, the CPU puts the data on the bus shortly after PHI2 rises and
  holds it until a little after PHI2 falls,
- on a read, the device must have its data on the bus before PHI2 falls.

The [W65C02S datasheet](../datasheets/w65c02s.pdf) has the exact figures. The
74LS138's delay (around 30 ns) and the 150 ns of the EEPROM are what limit the
clock speed; at under 2 MHz there's plenty of margin.
