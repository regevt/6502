# E. Graphics card hardware

## Block diagram

```
 6502 bus (5 V)              level shifter        Pico 2 (3.3 V)         Screen
 ─────────────               (BSS138, 12 ch)      ──────────────         ──────
 D0-D7 ────────────────────► ch 1-8  ─────────►  GPIO 0-7
 write strobe ─────────────► ch 9    ─────────►  GPIO 8
 A0, A1 (J1 pins 3, 5) ────► ch 10-11 ────────►  GPIO 9-10
 /IRQ (J1 pin 38) ◄────────  ch 12   ◄─────────  GPIO 26
                                                 GPIO 11-19 ──► VGA board ─► R, G, B
                                                 GPIO 20    ──► HSYNC, or TV sync
                                                 GPIO 21    ──► VSYNC
                                 jumper to GND ► GPIO 22  (TV output)
```

The card never drives the data bus. On the computer side it drives only
/IRQ, and only low. Pin assignment: [Connectors](d-connectors.md#graphics-card-pico-2-gpio).

A full-size Pico 2 is required: the card uses GPIO 0–22 and 26.

## Bus interface

### Address decoding

The card is selected by IO2 (`$8800–$8BFF`). Only A0 and A1 reach the
Pico, so the four ports repeat every 4 bytes.

### The write strobe

```
write strobe = (/IO2 low) AND (R/W low)
```

Pin 19 of [the ROM switch chip](../computer/11-expansion.md#the-rom-switch)
makes it.

The strobe is high for the whole of a write cycle to `$8800–$8BFF`, about
512–528 ns at 1.8432 MHz.

### Sampling

| Signal | Sampled | Reason |
| --- | --- | --- |
| A0, A1 | 3 times: about 116, 352 and 432 ns after the strobe rises; the majority is used | Rejects short glitches on the address lines |
| Strobe | Again at about 432 ns | A pulse already ended is ignored |
| D0–D7 | Just after the strobe falls | The bus still holds the byte |

The times are set in `graphics-card/memin.pio`. A0 and A1 have the Pico's
internal pull-downs: unconnected, every write goes to the console.

### Bus quality

| Measure | Detail |
| --- | --- |
| Ground wires | Several between the computer, the level shifter and the Pico; one next to A0 and A1 |
| Decoupling | 100 nF ceramic across each supply: level shifter LV and HV, the ROM switch chip, Pico 3V3 and VSYS |
| No external pull-downs on A0, A1 | They would weaken the level shifter's high level |
| Short wires | Strobe, A0, A1; away from PHI2 |

[`video_steps`](h-troubleshooting.md#video_steps) shows misplaced bytes at
a glance.

### Level shifting

The 12-channel BSS138 board needs **LV** from the Pico's 3V3 (OUT), **HV**
from the computer's +5 V, and a common ground. Every bus input goes through
it.

> **Note:** an RP2350 pin is not 5 V tolerant while the Pico is unpowered.

## Colour output

The card outputs 3 bits per channel (512 colours) through the resistor
ladders of a **Waveshare VGA PS2 Board**
([product page](https://www.waveshare.com/vga-ps2-board.htm),
[schematic](https://www.waveshare.com/wiki/VGA_PS2_Board)):

| Input | Resistor | Weight |
| --- | --- | --- |
| `VGA_x2` | 500 Ω (2 × 1 kΩ in parallel) | Highest |
| `VGA_x1` | 1 kΩ | Middle |
| `VGA_x0` | 2 kΩ | Lowest |

Bit 0 of each colour is on the lowest GPIO of its group. Header wiring:
[Connectors](d-connectors.md#graphics-card-vga-board-header).

> **Note:** never connect the board's header pins 9, 10 or 12 to the Pico.
> They are the analog colour outputs.

### The 75 Ω resistors

The board has a 75 Ω resistor from each colour output to ground. With the
monitor's own 75 Ω input this halves the level:

| | Full white |
| --- | --- |
| Board's 75 Ω fitted | 3.3 V × 37.5 / (286 + 37.5) ≈ 0.38 V |
| Board's 75 Ω removed | 3.3 V × 75 / (286 + 75) ≈ 0.69 V |

(286 Ω is one colour's three ladder resistors in parallel.) Remove the
three resistors marked `750`; leave the 150 pF capacitors. Afterwards each
of VGA socket pins 1, 2 and 3 measures about 286 Ω to ground, unpowered.

## VGA

640×480 at 60 Hz, 25 MHz pixel clock, with GPIO 22 open. Mode 1 pixels are
2×2.

## SCART (TV)

With GPIO 22 jumpered to ground the card outputs RGB with composite sync:
312 lines at 50 Hz, each logical line drawn once. The TV needs an
RGB-capable SCART input. Wiring: [Connectors](d-connectors.md#scart).

| Signal | Detail |
| --- | --- |
| R, G, B | VGA board header pins 12, 9, 10 (the same signals as VGA socket pins 1, 2, 3). Needs the 75 Ω resistors removed |
| Sync | GPIO 20 through 470 Ω to SCART pin 20 |
| RGB select | SCART pin 16 at 1–3 V: Pico 3V3 (OUT) through 100 Ω |
| Input select | SCART pin 8: about 12 V selects 4:3, 5–8 V 16:9. Many TVs switch at 5 V (+5 V through 1 kΩ); otherwise select AV on the TV |

| Mode | On a TV |
| --- | --- |
| 1 | The 320×240 picture, one TV line per logical line |
| 0 | Every other line of the 640×480 console: all 30 rows of 80 columns, characters 8 lines high |

The jumper is read at power-on: switch the card off and on after moving
it. Firmware built with `TV_60HZ` = 1 in `vga_core.h` outputs 262 lines at
60 Hz instead.

> **Note:** connect one screen at a time. Two 75 Ω inputs on the colour
> outputs halve the brightness.

## Interrupt line

GPIO 26 drives /IRQ (J1 pin 38) through level shifter channel 12. The
channel's pull-ups make it an open-drain output:

| GPIO 26 | /IRQ |
| --- | --- |
| Low | Pulled low: interrupt |
| Input (released) | Released |
| Pico unpowered or starting | Released |

The firmware holds GPIO 26 low while `pending AND IRQ_ENABLE` ≠ 0. The card
works without the wire, without interrupts.

> **Note:** the VIA's totem-pole IRQB holds /IRQ high unless J3 pins 3–4
> have the diode ([The IRQ line](../computer/04-cpu.md#the-irq-line)).

## Power

Feed the Pico's **VSYS** from the computer's +5 V through a Schottky diode
(1N5819, anode on +5 V), so the board and USB can both be connected. Join
the grounds of the Pico, the computer, the level shifter and the screen.

## Parts

| Qty | Part | Use |
| --- | --- | --- |
| 1 | Raspberry Pi Pico 2 | Controller |
| 1 | Waveshare VGA PS2 Board, 75 Ω resistors removed | Colour DAC, sync, VGA socket |
| 1 | 12-channel BSS138 level shifter | Bus inputs, /IRQ |
| | [ROM switch chip](../computer/11-expansion.md#the-rom-switch), pin 19 | Write strobe (part of the computer) |
| 2 | 1N5819 | VSYS feed; J3 pins 3–4 |
| 5 | 100 nF ceramic capacitor | Decoupling |
| 1 | 2-pin header and jumper | Output select |
| | For SCART: | |
| 1 | SCART plug or lead | |
| 1, 1 | 470 Ω, 100 Ω | Sync, RGB select |
