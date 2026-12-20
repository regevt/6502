# 1. Hardware

[← Quick start](00-quick-start.md) · [Contents](README.md) · [Next: Registers and video memory →](02-registers-and-memory.md)

> This is the wiring for the firmware in `graphics-card/`. It runs on the
> real card over VGA; the SCART (TV) output hasn't been tried yet.

## Overview

```
 6502 bus (5 V)                  level shifter        Pico 2 (3.3 V)         Screen
 ─────────────                   (BSS138, 12 ch)      ──────────────         ──────
 D0-D7 ───────────────────────► ch 1-8  ─────────►  GPIO 0-7
 data ready ────────────────────► ch 9    ─────────►  GPIO 8
 A0, A1 (J1 pins 3, 5) ─────────► ch 10-11 ────────►  GPIO 9-10
 /IRQ (J1 pin 38) ◄─────────────  ch 12   ◄─────────  GPIO 26
                                                      GPIO 11-19 ──► VGA PS2 Board ─► R, G, B
                                                      GPIO 20    ──► HSYNC (VGA) or sync (SCART)
                                                      GPIO 21    ──► VSYNC (VGA)
                                      jumper to GND ► GPIO 22  (TV instead of VGA)
```

The card only listens to the data bus; it never drives it, so there is no
bus contention to worry about. The only line it drives on the 6502 side is
/IRQ, and only ever low.

**VGA is the normal output.** With nothing on GPIO 22 the card starts as a
VGA card (640×480 at 60 Hz). A jumper from GPIO 22 to ground makes it a TV
card instead (SCART RGB, 240 lines at 50 Hz), for when a SCART lead is
connected; see [SCART](#scart-tv). The colour pins are the same for both.

## Pin assignment

| Pico 2 GPIO | Signal | Direction | Level shifter |
| --- | --- | --- | --- |
| 0–7 | D0–D7 | in | channels 1–8 |
| 8 | Data ready (write strobe) | in | channel 9 |
| 9 | A0 (J1 pin 3) | in | channel 10 |
| 10 | A1 (J1 pin 5) | in | channel 11 |
| 11, 12, 13 | Blue bit 0–2 | out, to the breakout | no |
| 14, 15, 16 | Green bit 0–2 | out, to the breakout | no |
| 17, 18, 19 | Red bit 0–2 | out, to the breakout | no |
| 20 | HSYNC (VGA) or composite sync (TV) | out | no |
| 21 | VSYNC (VGA; held low in TV mode) | out | no |
| 22 | TV jumper: open = VGA, ground = TV | in (pull-up) | no |
| 26 | IRQ: low = interrupt | out (open drain) | channel 12 |
| 27, 28 | free (kept for sound later) | | |

All 12 channels of the BSS138 level-shifter board are used: 11 bus inputs
and the IRQ.

**If you're converting the current console card:** D0–D7 on GPIO 0–7 and the
data-ready strobe on GPIO 8 stay where they are. New are A0 and A1, the IRQ
through the 12th channel, the VGA breakout on GPIO 11–21 and the jumper.

The order matters to the firmware: GPIO 0–10 are read together (one PIO
instruction), and the 9 colour pins must be consecutive, blue lowest.

A **full-size Pico 2** is needed. The RP2350-Zero brings out only 20 pins on
its edge (GPIO 0–15 and 26–29), and the card uses GPIO 0–22 and 26.

## The 6502 side

### Address decoding

The card answers on the board's **IO2** select (`$8800–$8BFF`). Only A0 and
A1 reach the Pico, so the four registers repeat every 4 bytes across the
whole 1 KB block: `$8804` is the same as `$8800`, and so on. Use
`$8800–$8803`. A0 and A1 come from pins 3 and 5 of the expansion connector J1
(see [The expansion connector](../computer/11-expansion.md#pinout)).

### The write strobe

The console's existing "data ready" glue logic is the strobe. It is **high
for the whole cycle of a write to the card**:

```
data ready = (/IO2 is low) AND (R/W is low)
```

It covers all of `$8800–$8BFF`, so all four registers. D0–D7 go from the data
bus through the level shifter straight to the Pico.

### When the card samples the bus

At 1.8432 MHz a cycle is 543 ns. Data ready rises early in a write cycle, as
soon as the address and R/W settle, and falls when the next cycle starts.
Measured on the real card, a write pulse lasts 512–528 ns.

| Signal | Read at | Why |
| --- | --- | --- |
| A0, A1 | three times: ~116, ~352 and ~432 ns after data ready rises; the majority wins | see below |
| data ready | again at ~432 ns | a pulse that has already ended isn't a write: it's ignored |
| D0–D7 | just after data ready falls | the bus still holds the byte for a moment after the 6502 lets go |

**Why three readings.** With breadboard wiring, A0 and A1 pick up short
glitches while the 6502 switches the data lines, about 150–300 ns into the
cycle. A single reading sometimes caught one, and the byte went to the
wrong register: a data byte read as register 3 is thrown away, and every
byte after it lands one address early. In a busy test (the text screen of
`video_steps`), about one write in fifty disagreed between the readings;
the majority put every one of them in the right register. The times are in
`graphics-card/memin.pio`.

To check the bus on your own build, run
[`6502/programs/video_steps.bin`](12-emulator-and-tools.md#video_steps-one-feature-at-a-time):
each screen shows at a glance whether bytes went astray.

### Keeping the bus quiet

The three readings cope with short glitches, but a quiet bus is still worth
having:

- **Ground wires.** Run more than one ground wire between the 6502 board and
  the Pico and level shifter, spread along the bundle. If you can only spare
  one, lay it right next to A0 and A1, between them and the data lines.
- **Decoupling.** A 100 nF ceramic capacitor across the supply pins of each
  chip on the path, close to the pins: the level shifter (both its LV and HV
  sides), the data ready gate, and the Pico's 3V3 and VSYS.
- **No external pull-downs on A0 and A1.** The firmware already turns on the
  Pico's internal pull-downs on GPIO 9 and 10, so an unconnected pin reads 0
  (every write then goes to the console). The 6502 drives both pins through
  the level shifter, whose pull-up resistors make the high level; a strong
  external pull-down would fight them and give a weaker high.
- **Short wires** for data ready, A0 and A1, kept away from PHI2.

### Level shifting

The Pico 2's pins accept 3.3 V. Keep the shifters on every bus input, even
though the RP2350 is 5 V tolerant while powered: a pin that sees 5 V before
the Pico has power can be damaged. The jumper only connects a pin to ground,
so it needs no shifter.

The BSS138 board needs both supplies: **LV** to the Pico's 3V3 (OUT), **HV**
to the 6502 board's +5 V, and a common ground.

## Colour: the VGA breakout

The card outputs **9-bit colour, "3-3-3"**: 3 bits each of red, green and
blue, 512 different colours. The palette still holds 4096-colour entries
(`$0RGB`); each channel is rounded to the nearest of 8 levels on the way out
(see [The palette](04-palette.md#what-the-screen-shows)).

The resistors that turn the pins into the 0.7 V colour signals are on a
**Waveshare VGA PS2 Board** ([product page](https://www.waveshare.com/vga-ps2-board.htm),
[schematic](https://www.waveshare.com/wiki/VGA_PS2_Board)). For each colour
it has a 3-bit resistor ladder:

| Input | Resistor | Step |
| --- | --- | --- |
| `VGA_x2` | 500 Ω (two 1 kΩ in parallel) | biggest |
| `VGA_x1` | 1 kΩ | middle |
| `VGA_x0` | 2 kΩ | smallest |

That's the order the firmware sends: bit 0, the smallest step, on the lowest
GPIO of each colour.

### Wiring the board

The board has a 2×10 header, numbered as below (odd pins in one row, even in
the other; check the numbers printed on the board):

| Header pin | Board signal | Connect to |
| --- | --- | --- |
| 20 | `VGA_B0` | GPIO 11 |
| 18 | `VGA_B1` | GPIO 12 |
| 16 | `VGA_B2` | GPIO 13 |
| 13 | `VGA_G0` | GPIO 14 |
| 14 | `VGA_G1` | GPIO 15 |
| 11 | `VGA_G2` | GPIO 16 |
| 19 | `VGA_R0` | GPIO 17 |
| 17 | `VGA_R1` | GPIO 18 |
| 15 | `VGA_R2` | GPIO 19 |
| 7 | `VGAHS` | GPIO 20 |
| 8 | `VGAVS` | GPIO 21 |
| 3 or 4 | GND | Pico GND |
| 1, 2 | VCC | nothing (only the PS/2 socket uses it) |
| 5, 6 | PS/2 data, clock | nothing |
| 12, 9, 10 | R, G, B: the ladder outputs | nothing for VGA; the SCART lead for a TV ([SCART](#scart-tv)) |

Never connect pins 9, 10 or 12 to the Pico: they are the analog colour
outputs, not inputs.

### Remove the 75-ohm resistors

The board also has a **75 Ω resistor from each colour output to ground**
(next to a 150 pF capacitor), meant for driving it from an FPGA. A monitor
already has its own 75 Ω on each colour input, so with both the load is
37.5 Ω and full white comes out at about **0.38 V instead of 0.7 V**: the
picture works but is about half as bright.

| | Full white (all 3 bits high) |
| --- | --- |
| With the board's 75 Ω + the monitor's | 3.3 V × 37.5 / (286 + 37.5) ≈ 0.38 V |
| Board's 75 Ω removed | 3.3 V × 75 / (286 + 75) ≈ 0.69 V, the VGA and SCART level |

(286 Ω is the three ladder resistors of one colour in parallel.)

Remove the three 75 Ω resistors: small surface-mount parts marked `750`, one
per colour, near the capacitors. Leave the 150 pF capacitors. Check with a
meter, board unpowered: from VGA socket pin 1, 2 or 3 to ground should read
about 286 Ω after, not about 60 Ω. Try the card first if you like; it works
either way, only dimmer with them in.

The picture on VGA is 640×480 at 60 Hz (25 MHz pixel clock), which any VGA
monitor and most VGA-to-HDMI converters accept.

### SCART (TV)

A CRT TV can't show VGA: it draws 15,625 lines a second, VGA twice as many.
With the **TV jumper** (GPIO 22 to ground) the card sends a TV picture
instead: 240 lines drawn once each, 312 lines a frame at 50 Hz, like a PAL
console. The TV needs an RGB-capable SCART socket.

The colours come from the same board: its header pins **12 (R), 9 (G) and 10
(B)** are the ladder outputs, the same signals as its VGA socket pins 1, 2
and 3. With the board's 75 Ω resistors removed, the TV's own 75 Ω inputs make
them the 0.7 V SCART RGB expects.

| SCART pin | Signal | From |
| --- | --- | --- |
| 15 | Red | board header pin 12 (R) |
| 11 | Green | board header pin 9 (G) |
| 7 | Blue | board header pin 10 (B) |
| 20 | Video in: composite sync | GPIO 20 (board header pin 7) through 470 Ω |
| 16 | RGB select (1–3 V) | Pico 3V3 (OUT) through 100 Ω, about 1.4 V |
| 8 | Input select | see below |
| 5, 9, 13 | Blue, green, red ground | GND |
| 17, 18 | Video and RGB-select ground | GND |
| 21 | Shield | GND |

The board's `VGAHS` goes straight to the VGA socket with no resistor, so the
470 Ω for the SCART sync is yours to add. The TV takes its timing from pin 20 and its colours from pins 7, 11 and 15
whenever pin 16 is high. GPIO 21 isn't used in TV mode.

**Pin 8** tells the TV to switch to the SCART input: about 12 V means a 4:3
picture (5–8 V means 16:9 on widescreen TVs). The board has no 12 V. Many
older 4:3 TVs switch with 5 V (+5 V through 1 kΩ), or select the AV input
with the TV's own button. Try without it first: if the TV already switches
to AV for a SCART-to-AV adapter, it will for this too.

Connect **one screen at a time**. A VGA monitor and a TV on the same colour
outputs would load them with two 75 Ω inputs and halve the brightness, and a
VGA monitor can't show the TV signal anyway.

**What the TV shows:**

| Mode | On a TV |
| --- | --- |
| Mode 1 (layers and sprites) | the whole 320×240 picture, one TV line per logical line, as on a 16-bit console |
| Mode 0 (text console) | every other line of the 640×480 console: all 30 rows of 80 columns, each character 8 lines high instead of 16. 80 columns is a lot for a small TV; expect soft text |

The TV mode is 50 Hz, which a Dutch (PAL) TV always takes; programs get 50
frames a second ([TV timing](09-interrupts-and-timing.md#tv-timing)). The
firmware can also do 60 Hz (set `TV_60HZ` to 1 in `vga_core.h` and
rebuild), but there's no jumper for it.

The jumper is read once, at power-on. The Pico isn't on the 6502's reset
line, so switch it off and on after moving the jumper.

## The interrupt line

The 6502's /IRQ is shared (VIA, ACIA, now the card) and active low, with a
pull-up on the board (3.3 kΩ through jumper J3 on this design). Every device
may only pull it **low** or let it go, never drive it high.

The card goes through the 12th channel of the BSS138 level shifter: GPIO 26
to the channel's LV side, the HV side to /IRQ (J1 pin 38). Each channel is a
transistor with pull-ups on both sides, which is exactly an open-drain
output:

- GPIO 26 driven **low** → the channel pulls /IRQ low → interrupt.
- GPIO 26 **released** (the firmware makes it an input) → the pull-ups hold
  /IRQ high → no interrupt from the card.
- Pico unpowered or starting up → the channel is off → /IRQ free.
- The VIA or ACIA pulling /IRQ low works as before; the channel never drives
  it high.

**The VIA needs a diode.** The board's W65C22**S** VIA has a totem-pole IRQB
output: it drives /IRQ *high* when it isn't interrupting, so it fights any
other device pulling the line low, and the card's interrupt never gets
through. Replace the J3 jumper on pins 3–4 with a Schottky diode (1N5819 or
BAT85), **anode on pin 3 (/IRQ), cathode on pin 4 (VIAIRQ)**: the VIA can
still pull /IRQ low through it, but can no longer hold it high. See
[The IRQ line](../computer/03-cpu-clock-reset.md#the-irq-line).

The firmware pulls GPIO 26 low exactly while an enabled interrupt is pending
(see [Interrupts and timing](09-interrupts-and-timing.md)). Programs that
don't enable the card's interrupts never see it; the card works without the
IRQ wire, it just can't tell the 6502 when a frame starts.

## Power

Feed the Pico 2's **VSYS** pin from the 6502 board's +5 V through a Schottky
diode (e.g. 1N5819, anode on +5 V). The diode stops the board's supply
fighting USB when the Pico is plugged into a computer for flashing. Connect
the grounds of the Pico, the 6502 board, the level shifter and the screen
together, with more than one wire if you can (see
[Keeping the bus quiet](#keeping-the-bus-quiet)).

## Bill of materials (new parts)

| Qty | Part | For |
| --- | --- | --- |
| 1 | Raspberry Pi Pico 2 (full size) | replaces the RP2350-Zero board |
| 1 | Waveshare VGA PS2 Board (75 Ω resistors removed) | colour, sync, VGA socket |
| 1 | 12-channel BSS138 level shifter | already on the existing build |
| 2 | 1N5819 | power, and the VIA's interrupt (J3 pins 3–4) |
| 5 | 100 nF ceramic capacitor | decoupling |
| 1 | 2-pin header + jumper | TV jumper |
| | for a TV: | |
| 1 | SCART plug or breakout (or the SCART-to-AV adapter, rewired) | |
| 1, 1 | 470 Ω, 100 Ω | SCART sync and RGB select |

## Flashing the firmware

See [Emulator and tools](12-emulator-and-tools.md#building-and-flashing-the-firmware).
