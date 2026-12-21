# 4. CPU, reset and interrupts

## The W65C02S

WDC's CMOS 6502. Beyond the NMOS 6502 instruction set it has `BRA`, `STZ`,
`PHX`, `PHY`, `PLX`, `PLY`, `INC A`, `DEC A`, `TRB`, `TSB`, `BBR`, `BBS`,
`RMB`, `SMB`, `WAI` and `STP`, and the `(zp)` addressing mode. `JMP ($xxFF)`
reads its vector correctly, and the decimal flag is cleared by reset and
interrupts. Assemble with `--cpu 65C02`. See
[Appendix J](../appendix/j-instruction-set.md).

### Pin connections

| Pin | Name | Connected to |
| --- | --- | --- |
| 37 | PHI2 in | Oscillator X1 |
| 40 | /RES | DS1813 reset chip |
| 4 | /IRQ | J3, 3.3 kΩ pull-up (R4), J1 pin 38 |
| 6 | /NMI | J3, J1 pin 37 |
| 2 | RDY | 3.3 kΩ to +5 V |
| 36 | BE | 3.3 kΩ to +5 V |
| 38 | /SO | +5 V |
| 34 | R/W | RAM/ROM logic, VIA, ACIA, J1 pin 39 (high = read) |
| 7, 5, 1 | SYNC, /ML, /VP | Not connected |
| 3, 39 | PHI1 out, PHI2 out | Not connected |

RDY and BE are pulled up, not tied: a device on J1 can pull them low for
wait states or to take the bus.

## Clock

Oscillator X1 runs at **1.8432 MHz**. Its output, PHI2, clocks the CPU and
the VIA, drives the RAM write strobe, and is the ACIA's baud-rate clock
(XTLI). The serial baud rates are fixed fractions of the CPU clock, so a
different oscillator changes them.

| | |
| --- | --- |
| Clock | 1.8432 MHz |
| One cycle | 0.543 µs |
| ACIA setting `$1F` | 19,200 baud |
| W65C02S limit at 5 V | 14 MHz |

## Reset

The DS1813-5 holds /RES low for about 150 ms after power-on, whenever the
supply drops below about 4.5 V, and while the reset button is held. /RES
goes to the CPU, the VIA, the ACIA and J1 pin 36. It does not reach the
graphics card.

On reset the CPU sets the I flag, clears the D flag and jumps through
`$FFFC`. It does not set the stack pointer or the A, X and Y registers.

| Device | After reset |
| --- | --- |
| VIA | All pins inputs, interrupts disabled |
| ACIA | Reset |
| RAM | Unchanged |
| Graphics card | Unchanged by /RES; both ROMs put it back in console mode ([The monitor](05-monitor.md#reset)) |

## Vectors

| Address | Vector | Monitor | BASIC |
| --- | --- | --- | --- |
| `$FFFA` | NMI | `nmi`: `RTI` | `NMI_vec`, in RAM page 2 |
| `$FFFC` | RESET | `RESET` | `RES_vec` |
| `$FFFE` | IRQ, BRK | `irq_entry`: `JMP (irq_vector)` | `IRQ_vec`, in RAM page 2 |

Both ROMs route IRQs through RAM, so a program can install its own
handler: the monitor through `irq_vector` at `$02FE`
([Your own interrupt handler](05-monitor.md#your-own-interrupt-handler)),
BASIC through code copied to page 2 ([Interrupts under BASIC](06-basic.md#interrupts)).

## Interrupts

### The IRQ line

/IRQ is active low, pulled up by R4 (3.3 kΩ). Devices pull it low with
open-drain outputs. Jumper block J3 selects which chips are connected:

| J3 pins | Joins | Fit for |
| --- | --- | --- |
| 3–4 | /IRQ – VIA IRQB | VIA interrupts (the keyboard). Fit a diode, not a jumper (below) |
| 1–2 | /NMI – ACIA IRQ | ACIA interrupts as NMI |
| 2–4 | ACIA IRQ – VIA IRQB | With 3–4: ACIA interrupts on /IRQ |

Devices on J1 reach /IRQ through pin 38.

> **Note:** the W65C22**S** IRQB output is totem-pole: it drives the line
> high when idle and overrides every other device. Fit a Schottky diode
> (1N5819 or BAT85) in place of the J3 3–4 jumper, **anode on pin 3
> (/IRQ), cathode on pin 4 (VIA IRQB)**. The W65C22N has an open-drain IRQB
> and needs no diode.

### IRQ sequence

When /IRQ is low and the I flag is clear, the CPU finishes the current
instruction, pushes PC and P, sets I, clears D and jumps through `$FFFE`.
The handler must:

1. find the device that is interrupting, from its status register;
2. clear that device's request;
3. return with `RTI`.

A request that is not cleared keeps /IRQ low, and the CPU interrupts again
at once.

| Source | Status | Cleared by |
| --- | --- | --- |
| VIA | IFR (`$800D`) bit 7 | Writing the flag to IFR, or reading the port |
| ACIA | Status (`$8401`) bit 7 | Reading the status register |
| Graphics card | Not readable | Writing the bit to IRQ_ACK (`$8803`) |

Both ROMs' handlers treat every interrupt as a key from the VIA. Another
source needs its own handler in front of them.

### NMI

/NMI is edge-triggered: each high-to-low change interrupts, whatever the I
flag. It is connected only if J3 pins 1–2 join the ACIA. The monitor's NMI
handler is a single `RTI`.

### WAI

`WAI` stops the CPU until /IRQ or /NMI goes low. With the I flag set, the
CPU then continues with the next instruction instead of taking the
interrupt: a way to wait for one event without a handler
([Waiting for a frame](../graphics-card/09-interrupts-and-timing.md#waiting-for-a-frame-sei--wai)).
