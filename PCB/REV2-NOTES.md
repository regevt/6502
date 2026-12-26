# Rev 2 board: what changed and what to check

The KiCad 9 project is `kicad/6502-computer.kicad_pro`. Preview: `rev2-preview-top.png`, schematic: `rev2-schematic.pdf`.
The case in `case/` was made for mike42's board and does not fit this one.
Gerbers for this board: `gerber/65c02-computer-rev-1.0-regev.zip` (the other folder in `gerber/` is mike42's original).

## Changes from mike42's rev 1.0

- Converted to KiCad 9. The schematic is now A2; the new circuits are on the right-hand side.
- Power: barrel jack, 7805 and 1N5819 removed. J11 (TinyTronics USB-C HW-189 adapter, 5.1k on CC1/CC2 for a fixed 5 V) or J10 (FTDI 5V pin), picked by SW4, then SW1 (on/off), F1 (1.1 A PTC) and C9 (470 µF) onto +5V.
- Graphics card: Pico 2 socket U12, two TXS0108E modules (U13 data bus, U14 strobe/A0/A1/IRQ), TV jumper JP1 on GPIO 22, VSYS fed through D3 1N5819.
- Video out: VGA socket J7 (HD-15, right edge) and SCART socket J8 (pro-SIGNAL PSG01601, front edge) on the board, no separate VGA board. 3-bit resistor DAC per colour: R10/R13/R16 2k (bit 0), R11/R14/R17 1k (bit 1), R12/R15/R18 510 (bit 2), for red/green/blue (GPIO 17-19, 14-16, 11-13). R19/R20 100 in HSYNC/VSYNC. SCART: R5 470 (composite sync from GPIO 20), R6 100 (RGB select from 3.3 V), R7 1k (input select from 5 V). VGA and SCART share the DAC: connect only one screen at a time.
- Write strobe: new U11 74LS04 and U10 74LS00, wired IO2 > U11 13/12 > U10 13, R/W > U11 11/10 > U10 12, U10 11 > U11 9/8 > U14 B1 > GPIO 8. Unused inputs to GND, unused outputs open.
- SD: micro SD module J9 on PA2 (SCK), PA3 (CS), PA4 (MISO), PA5 (MOSI).
- IRQ: D4 1N5817 (anode /IRQ, cathode VIA IRQB). Leave the J3 3-4 jumper off.
- Whole board re-laid out and re-routed (mike42's parts and traces moved too): 172 x 103.6 mm, a mounting hole in each corner, GND fill and stitching vias on both layers. Laid out like a C64:
  - Back edge (top of the preview), left to right: USB-C power, FTDI serial, SD slot, SCART, VGA. The Pico's own USB port is on the right edge.
  - Left edge: SW4 power source (USB-C | FTDI), SW1 on/off, SW2 ROM select (LO | HI), the power LED and the reset button.
  - Front edge: J1 bus header under the CPU, J4/J5 VIA ports under the VIA, J6 UART and the J3 jumpers under the ACIA.
  - Middle: level shifters and Pico at the back, ROM, RAM and the 74LS chips in the middle row, CPU, VIA, ACIA and the clock in the front row.
- Stacked parts: R5-R7, R10-R16, D3, C17, C18 sit under the Pico (U12); C13-C16 sit under the level shifters (U13, U14). Mount those three modules on 8.5 mm female header sockets, and solder the parts underneath first. `kicad/6502-computer.kicad_dru` tells DRC this is intended.
- U8/U9 labels fixed in the schematic (U8 is the RAM, U9 the ROM).

- Board silkscreen name: "65c02 Computer Rev 1.0, © 2026 Regev Tal-Snijder". mike42's credit was taken off the board; it stays in `SOURCE.txt` (CC BY 4.0 asks for credit, and that file gives it).

## Capacitors

- C1-C8 and C10-C18: 0.1 µF ceramic, 2.5 mm lead spacing (5 mm disc or the smaller multilayer type).
- C9: 470 µF electrolytic, 8 mm across, 3.5 mm lead spacing, 6.3 V or more.
- C13-C18 sit under modules: use multilayer ceramics (about 4 mm tall) and push them down flat, so they clear the module on its sockets.

## Check before ordering

1. TXS0108E module footprint (U13, U14): row spacing assumed 12.7 mm, pin order VA A1-A8 OE / VB B1-B8 GND. Measure your module.
2. FTDI module (J10) right-hand row: assumed GND, ?, TXL, 5V, 3V3, CTS, SLEEP, PWREN, ? (from the end the header was on). Only 5V (pad 13) and CTS (pad 15) are wired on that row; check both with a meter. Row spacing assumed 15.24 mm.
3. SD module (J9) outline: assumed about 24 x 42 mm, header GND VCC MISO MOSI SCK CS.
4. Set the FTDI module's jumper to 5V.
5. Do not connect an adapter to J6 while the FTDI module is in use.
6. VGA socket (J7): footprint is KiCad's `DSUB-15-HD_Socket_Horizontal_P2.29x2.54mm_EdgePinOffset8.35mm_Housed_MountingHolesOffset10.89mm` (pins 2.29 mm along a row, rows 2.54 mm apart, pegs 25 mm apart). Press a real connector onto a 1:1 print.
7. SCART socket (J8): custom footprint from the PSG01601 drawing. The pin rows are clear in the drawing; the two plastic tab slots (25 mm each side of centre, about 2 mm behind the back pin row) were hard to read, so they are cut generously (1.8 x 4.4 mm). Check against the real part.

## DRC status

0 unconnected items, 0 schematic parity issues, no clearance, short or silkscreen errors. Left: footprints that differ from the KiCad 9 library copies (mike42's older footprint versions and the edited module outlines; the pads match), 17 ground pads that join the ground fill with one thermal spoke instead of two (they are also joined by tracks), and one spot where the Pico outline crosses a pad under it (the board maker simply leaves the silkscreen off the pad).
