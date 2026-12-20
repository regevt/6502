# 3. CPU, clock, reset and interrupts

## The W65C02S

The CPU is WDC's current CMOS 6502. Compared with the original NMOS 6502 it
has extra instructions (`BRA`, `STZ`, `PHX`/`PHY`/`PLX`/`PLY`, `INC A`,
`TRB`/`TSB`, `BBR`/`BBS`/`RMB`/`SMB`, `WAI`, `STP`), an `(zp)` addressing
mode, and fixes for the old bugs (`JMP ($xxFF)` works, decimal flags are
right). Assemble with `--cpu 65C02`. The instructions are listed in
[the appendix](16-instruction-set.md).

### Pins on this board

| Pin | Name | Connection | Meaning |
| --- | --- | --- | --- |
| 37 | PHI2 in | oscillator X1 | the clock |
| 40 | /RES | DS1813 reset chip | reset |
| 4 | /IRQ | J3 jumpers, 3.3 kΩ pull-up | maskable interrupt |
| 6 | /NMI | J3 jumpers (and J1) | non-maskable interrupt |
| 2 | RDY | 3.3 kΩ to +5 V | always ready (no wait states) |
| 36 | BE | 3.3 kΩ to +5 V | bus always enabled |
| 38 | /SO | +5 V | set-overflow unused |
| 34 | R/W | RAM/ROM logic, VIA, ACIA, J1 | high = read |
| 7, 5, 1 | SYNC, /ML, /VP | not connected | |
| 3, 39 | PHI1, PHI2 out | not connected | the board uses the oscillator's PHI2 everywhere |

RDY and BE are pulled up through resistors rather than tied to 5 V, so a
device on the expansion connector could pull them low (to add wait states,
or to take over the bus) if you ever need that.

## The clock

The oscillator X1 is a 4-pin "can" in a DIP-8 footprint. Its output, PHI2,
goes to the CPU, the VIA, the ACIA's **XTLI** pin (its baud-rate clock) and
the RAM write strobe.

X1 is a **1.8432 MHz** oscillator, the standard baud-rate crystal, so the
CPU clock and the serial port's baud clock are the same. The ROM sets the
ACIA to its "19,200 baud" setting (`$1F`), which is exact at this clock.
`cycle.py`, the emulator (`"clockHz": 1843200` in `machine.json`) and every
cycle count in this book use the same speed.

| | At 1.8432 MHz |
| --- | --- |
| One cycle | 0.543 µs |
| Cycles per millisecond | 1,843 |
| ACIA setting `$1F` gives | 19,200 baud |
| Cycles per 60 Hz video frame | about 30,750 |
| W65C02S limit at 5 V | 14 MHz |

The parts would run much faster than this (the W65C02S to 14 MHz; the
AT28C256's 150 ns access time allows a few MHz), but the ACIA's baud rates
are fixed fractions of the clock, so a faster CPU clock means the ACIA needs
its own crystal.

## Reset

The DS1813-5 holds /RES low for about 150 ms after power comes up (and if
the 5 V supply sags below about 4.5 V), and also debounces the reset button
SW3. /RES goes to the CPU, the VIA, the ACIA and the expansion connector.

On reset the CPU:

1. sets the I flag (interrupts off) and, on the 65C02, clears the D flag;
2. reads the reset vector at `$FFFC/$FFFD` and jumps there.

The stack pointer and registers are **not** set: the ROM's reset code should
load the stack pointer itself (`LDX #$FF`, `TXS`). EhBASIC's does; the
monitor's doesn't (see [Known issues](14-known-issues.md)).

The VIA and ACIA reset their registers on /RES (all VIA pins become inputs,
interrupts off). RAM keeps its contents through a reset button press, so a
program loaded at `$0400` survives it.

## Vectors

| Address | Vector | Monitor ROM | BASIC ROM |
| --- | --- | --- | --- |
| `$FFFA` | NMI | `nmi`: just `RTI` | `NMI_vec` in RAM page 2: sets EhBASIC's NMI flag |
| `$FFFC` | RESET | `RESET` | `RES_vec` |
| `$FFFE` | IRQ / BRK | `irq_entry`: jumps through `irq_vector` (`$02FE`), which reset sets to `irq`, the keyboard handler | `IRQ_vec` in RAM page 2: keyboard + EhBASIC's IRQ flag |

The vectors are in ROM, so a program can't change where interrupts go
unless the ROM jumps through RAM. Both ROMs now do: the monitor through
`irq_vector` (see [Your own interrupt handler](05-monitor.md#your-own-interrupt-handler)),
and EhBASIC by copying its IRQ and NMI code into RAM (page 2) at start-up.

## Interrupts

### The IRQ line

/IRQ is one wire, active low, pulled up to 5 V (R4, 3.3 kΩ, at the jumper block). Any number of
open-drain (or open-collector) outputs can pull it low. Jumper block **J3**
decides which chips are connected:

| J3 pins | Joins | Fit the jumper to |
| --- | --- | --- |
| 3–4 | IRQ – VIAIRQ | let the VIA interrupt (needed for the keyboard) |
| 1–2 | NMI – ACIAIRQ | let the ACIA cause an NMI |
| 2–4 | ACIAIRQ – VIAIRQ | with 3–4 also fitted: both chips on /IRQ |

(The ROMs don't use ACIA interrupts: serial input is polled.)

Devices on the expansion connector reach /IRQ through J1 pin 38. The
graphics card uses that, through a channel of its level shifter, so it can
only pull the line low.

**The VIA's IRQB is not open-drain** (see the [W65C22 datasheet](../datasheets/w65c22.pdf)). The W65C22**S** (the S version fitted
here) has a totem-pole IRQB output: when it isn't interrupting, it drives
the line *high*. With the jumper on J3 pins 3–4 that's harmless while the
VIA is the only interrupt source, but it fights any other device pulling
/IRQ low: the graphics card's interrupt, for one, never reaches the CPU.
The fix is a Schottky diode (1N5819 or BAT85) **in place of the 3–4
jumper**, anode on pin 3 (/IRQ), cathode on pin 4 (VIAIRQ). The VIA can
still pull /IRQ low through it; it can no longer hold it high, and R4 does
that job. (The W65C22**N** has an open-drain IRQB and needs no diode.)

### What happens on an IRQ

If the I flag is clear, at the end of the current instruction the CPU pushes
the program counter and the status register, sets I, and jumps through
`$FFFE`. The handler must find out **which device** pulled /IRQ low (by
reading each device's status register), clear that device's request, and
return with `RTI`. If it doesn't clear the request, /IRQ stays low and the
CPU interrupts again straight away.

Both ROMs' handlers assume the interrupt came from the VIA (the keyboard) and
read port B without checking. That's fine while the keyboard is the only
interrupt source, but any other source (a VIA timer, the ACIA, the VGA card)
needs a smarter handler. The boot monitor's IRQ vector goes through RAM, so a
program can put one in front of the ROM's: see
[Your own interrupt handler](05-monitor.md#your-own-interrupt-handler),
[The keyboard](09-keyboard.md#the-interrupt-handlers) and
[the graphics card's interrupts](../graphics-card/09-interrupts-and-timing.md).

### `WAI`

The 65C02's `WAI` stops the CPU until /IRQ or /NMI goes low. With I set
(`SEI`), it then carries on with the next instruction instead of calling the
handler: an exact, cheap way to wait for one particular event, as long as
nothing else interrupts.

### NMI

/NMI is edge-triggered: the CPU responds to each high-to-low change, whatever
the I flag says. Nothing uses it on this machine unless J3 connects the ACIA.
It is also on J1 pin 37.
