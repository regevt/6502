# 1. Overview

## The parts

| Ref | Part | Job |
| --- | --- | --- |
| U1 | WDC **W65C02S** | The CPU: an 8-bit 6502 with the CMOS extensions (`STZ`, `BRA`, `PHX`, `WAI`, ...) |
| U9 | Hitachi **HM62256** (or CY62256) | 32 KB static RAM at `$0000–$7FFF` |
| U8 | Atmel **AT28C256** | 32 KB EEPROM; 16 KB of it at a time at `$C000–$FFFF` |
| U3 | WDC **W65C22S** VIA | Two 8-bit ports, two timers, a shift register: keyboard, speaker, SD card |
| U6 | WDC **W65C51N** ACIA | Serial port (RS-232 levels need an adapter) |
| U2 | **74LS138** | Splits `$8000–$9FFF` into eight 1 KB I/O slots |
| U4 | **74LS00** | Four NAND gates: RAM/ROM selects and the write strobe |
| X1 | Oscillator can (DIP-8) | The system clock (PHI2), also the ACIA's baud clock |
| U7 | Maxim **DS1813-5** | Power-on reset and reset button debounce |
| U5 | **L7805** | 5 V regulator from the barrel jack |
| SW1 | Switch | Power |
| SW2 | Switch | ROM half: BASIC or the monitor |
| SW3 | Push button | Reset |
| J1 | 2×20 header | Expansion connector: the whole bus |
| J3 | 2×2 jumpers | Which chips may interrupt the CPU |
| J4, J5 | 2×6 headers | VIA port A and port B |
| J6 | 1×6 header | Serial (FTDI-style USB-serial adapter) |

Added to the board on this machine:

| Part | Connected to | Job |
| --- | --- | --- |
| Raspberry Pi Pico (JJ6502 VGA firmware), planned Pico 2 video chip | data bus, I/O slot 2 (`$8800`) | VGA output: text console now, the [graphics card](../graphics-card/README.md) later |
| ATmega328P PS/2 adapter | VIA port B and CB1 | PS/2 keyboard, sends ASCII |
| Speaker | VIA PA0 | Beeps |
| SD card socket | VIA PA2–PA5 | Storage (not finished) |

## Block diagram

```
                         ┌──────────────── 16-bit address bus ────────────────┐
                         │                 8-bit data bus                       │
   ┌────────┐      ┌─────┴─────┐   ┌──────────┐   ┌──────────┐   ┌──────────┐  │
   │ X1 osc │─PHI2▶│  W65C02   │◀─▶│ RAM 32K  │   │ ROM 32K  │   │ 74LS138  │──┘
   └────────┘      │   CPU     │   │ $0000-   │   │ (16K at  │   │ + 74LS00 │
   ┌────────┐      │           │   │  $7FFF   │   │ $C000-)  │   │ decoding │
   │ DS1813 │─RES─▶│           │   └──────────┘   └────▲─────┘   └──┬───────┘
   └───▲────┘      └─────▲─────┘                       │ SW2         │ IO0..IO7
     SW3                 │ /IRQ                       A14          │
                         │       ┌──────────────┬──────────────┬───┴──────────┐
                         │       │ IO0 $8000    │ IO1 $8400    │ IO2 $8800    │
                         │       ▼              ▼              ▼              │
                    J3 ──┤  ┌─────────┐   ┌─────────┐   ┌─────────────┐  IO3-IO7
                         ├──│ W65C22  │   │ W65C51  │   │ Pico VGA    │  free
                         │  │  VIA    │   │  ACIA   │   │ (on J1)     │  (on J1)
                         └──│         │   │         │   └──────┬──────┘
                            └┬───┬───┬┘   └────┬────┘          │
                             │   │   │         │ J6            VGA
                      PB0-7+CB1  │  PA0     serial
                         │    PA2-PA5  │
                   PS/2 adapter  SD   speaker
```

## Specifications

| | |
| --- | --- |
| CPU | W65C02S, 8-bit |
| Clock | one oscillator for the CPU and the ACIA: see [the clock](03-cpu-clock-reset.md#the-clock) |
| RAM | 32 KB (`$0000–$7FFF`) |
| ROM | 16 KB visible (`$C000–$FFFF`), two 16 KB images in one 32 KB EEPROM |
| I/O | 8 KB (`$8000–$9FFF`) in eight 1 KB slots, three used |
| Not decoded | 8 KB (`$A000–$BFFF`) |
| Serial | 19,200 baud, 8 data bits, no parity, 1 stop bit |
| Display | VGA 640×480 (text console), 320×240 graphics planned |
| Keyboard | PS/2, through an ASCII adapter, upper case |
| Software | Wozmon-style monitor; Lee Davison's Enhanced BASIC 2.22p5 |
| Power | barrel jack, 7–12 V DC, regulated to 5 V on the board |

## Where things are in the project

| Folder / file | What |
| --- | --- |
The repository has four folders:

| Folder / file | What |
| --- | --- |
| `6502/` | The computer itself: its ROMs, programs and tools (below) |
| `graphics-card/` | The Pico 2 graphics card's firmware (part II of this book) |
| `emulator/` | The PC emulator for the whole machine, graphics card included |
| `docs/` | This book; `docs/datasheets/` has the datasheets and the schematic |
| `Makefile` | Passes `make`, `make flashrom`, `make emu` and `make docs` on to the right folder |

In `6502/`:

| Folder / file | What |
| --- | --- |
| `6502/boot/` | The monitor ROM (`boot.s`) and drivers (`6502/boot/hardware/`) |
| `6502/basic/` | EhBASIC (`basic.s`) and its glue (`min_mon.s`) |
| `6502/programs/` | Programs that load at `$0400` |
| `6502/rom.bin` | The EEPROM image: BASIC, then the monitor |
| `6502/Makefile` | Builds `rom.bin` and the programs, flashes the EEPROM |
| `6502/waz.py` | Turns a program binary into monitor input (`waz.txt`) |
| `6502/rom.py` | Turns a binary into a C array (`rom.h`) |
| `6502/cycle.py` | Cycles for a delay at 1.8432 MHz |
