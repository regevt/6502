# D. Connectors

## J1: expansion

| Pin | Signal | | Pin | Signal |
| --- | --- | --- | --- | --- |
| 1 | +5 V | | 2 | GND |
| 3, 5, 7, … 33 | A0, A1, A2, … A15 | | 4, 6, … 18 | D0, D1, … D7 |
| | | | 20, 22, … 34 | /IO0, /IO1, … /IO7 |
| 35 | PHI2 (printed **CLK**) | | 36 | /RES |
| 37 | /NMI | | 38 | /IRQ |
| 39 | R/W (printed **/RW**) | | 40 | /RAMWE (printed **/RW2**) |

Pin by pin: [The expansion connector](../computer/11-expansion.md#pinout).

## J3: interrupt routing

| Pin | Signal | | Pin | Signal |
| --- | --- | --- | --- | --- |
| 1 | /NMI | | 2 | ACIA IRQ |
| 3 | /IRQ | | 4 | VIA IRQB |

| Link | Effect |
| --- | --- |
| 3–4 | VIA on /IRQ. Fit a Schottky diode, anode on pin 3, cathode on pin 4 |
| 1–2 | ACIA on /NMI. Fit a jumper: it also keeps /NMI high |
| 2–4 | Leave open |

/IRQ needs a resistor of 3.3 kΩ or 4.7 kΩ from J1 pin 38 to +5 V
([The IRQ line](../computer/04-cpu.md#the-irq-line)).

## J4 and J5: VIA ports

| J4 pin | Signal | Use | | J5 pin | Signal | Use |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | +5 V | | | 1 | +5 V | |
| 2 | GND | | | 2 | GND | |
| 3 | CA1 | Keyboard clock | | 3 | CB1 | |
| 4 | CA2 | | | 4 | CB2 | |
| 5 | PA0 | | | 5 | PB0 | Sound DA0 |
| 6 | PA1 | Sound BDIR | | 6 | PB1 | Sound DA1 |
| 7 | PA2 | SD CLK | | 7 | PB2 | Sound DA2 |
| 8 | PA3 | SD /CS | | 8 | PB3 | Sound DA3 |
| 9 | PA4 | SD MISO | | 9 | PB4 | Sound DA4 |
| 10 | PA5 | SD MOSI | | 10 | PB5 | Sound DA5 |
| 11 | PA6 | Sound BC1 | | 11 | PB6 | Sound DA6 |
| 12 | PA7 | Keyboard data | | 12 | PB7 | Sound DA7 |

The keyboard's wiring, with its two resistors, is in
[The keyboard](../computer/09-keyboard.md#connecting-a-keyboard), and the sound chip's in
[The sound chip](../computer/10-sound-and-sd.md#wiring-the-sound-chip).

## J6: serial

| Pin | Signal | Connect to the adapter's |
| --- | --- | --- |
| 1 | GND | GND |
| 2 | UART_TX (ACIA TxD) | RX |
| 3 | UART_RX (ACIA RxD) | TX |
| 4 | Not connected | |
| 5 | UART_RTS (ACIA /RTS) | CTS |
| 6 | GND | |

5 V TTL levels. The pin order differs from FTDI cables: wire each signal
individually.

## Graphics card: Pico 2 GPIO

| GPIO | Signal | Direction | Through |
| --- | --- | --- | --- |
| 0–7 | D0–D7 | In | Level shifter channels 1–8 |
| 8 | Write strobe | In | Channel 9 |
| 9 | A0 (J1 pin 3) | In | Channel 10 |
| 10 | A1 (J1 pin 5) | In | Channel 11 |
| 11, 12, 13 | Blue bits 0, 1, 2 | Out | VGA board |
| 14, 15, 16 | Green bits 0, 1, 2 | Out | VGA board |
| 17, 18, 19 | Red bits 0, 1, 2 | Out | VGA board |
| 20 | HSYNC (VGA), composite sync (TV) | Out | VGA board |
| 21 | VSYNC (VGA) | Out | VGA board |
| 22 | Output select: open = VGA, GND = TV | In, pull-up | Jumper |
| 26 | /IRQ (J1 pin 38) | Open drain | Channel 12 |
| 27, 28 | Free | | |

## Graphics card: VGA board header

Waveshare VGA PS2 Board, 2×10 header:

| Pin | Signal | Connect to |
| --- | --- | --- |
| 20, 18, 16 | `VGA_B0`, `VGA_B1`, `VGA_B2` | GPIO 11, 12, 13 |
| 13, 14, 11 | `VGA_G0`, `VGA_G1`, `VGA_G2` | GPIO 14, 15, 16 |
| 19, 17, 15 | `VGA_R0`, `VGA_R1`, `VGA_R2` | GPIO 17, 18, 19 |
| 7 | `VGAHS` | GPIO 20 |
| 8 | `VGAVS` | GPIO 21 |
| 3 or 4 | GND | Pico GND |
| 12, 9, 10 | Analog R, G, B | SCART only |
| 1, 2, 5, 6 | VCC, PS/2 | Nothing |

## SCART

| SCART pin | Signal | From |
| --- | --- | --- |
| 15 | Red | VGA board pin 12 |
| 11 | Green | VGA board pin 9 |
| 7 | Blue | VGA board pin 10 |
| 20 | Composite sync | GPIO 20 through 470 Ω |
| 16 | RGB select | Pico 3V3 (OUT) through 100 Ω |
| 8 | Input select (optional) | +5 V through 1 kΩ |
| 5, 9, 13 | Blue, green, red ground | GND |
| 17, 18 | Sync ground, RGB select ground | GND |
| 21 | Shield | GND |

Leave pins 1, 3 and 19 unconnected. Pins 2, 4 and 6 are audio.
Details: [Graphics card hardware](e-graphics-card-hardware.md#scart-tv).
