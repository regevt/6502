# The 6502 Computer

Programmer's reference and user's manual for a W65C02 computer built on
Michael Billington's [6502 computer](https://github.com/mike42/6502-computer)
board, and for its Raspberry Pi Pico 2 graphics card.

## Contents

| Part | Covers |
| --- | --- |
| [**I. The computer**](computer/README.md) | Specifications, memory map, CPU and interrupts, the monitor, BASIC, the VIA, the serial port, keyboard, sound and SD card, the expansion connector, programming in assembly |
| [**II. The graphics card**](graphics-card/README.md) | Registers and video memory, display modes, palette, tiles, bitmaps, sprites, the copper, interrupts and timing, the text console, recipes |
| [**Appendices**](appendix/README.md) | Register summaries, character codes, connectors, graphics card hardware, building and flashing, the emulator, troubleshooting, known issues, the instruction set, datasheets |

## Quick reference

| To | Go to |
| --- | --- |
| Switch on and type something | [Getting started](computer/02-getting-started.md) |
| Look up an address | [Memory map](computer/03-memory-map.md), [Computer reference](appendix/a-computer-reference.md) |
| Write and load a program | [Programming in assembly](computer/12-programming.md) |
| Draw on the screen | [Graphics card overview](graphics-card/01-overview.md), [Recipes](graphics-card/11-recipes.md) |
| Look up a graphics register | [Graphics card reference](appendix/b-graphics-reference.md) |
| Turn an image into a sprite | [Converting images to sprites](appendix/f-building.md#converting-images-to-sprites) |
| Turn an image into tiles and a map | [Converting images to tiles](appendix/f-building.md#converting-images-to-tiles) |
| Run without the hardware | [The emulator](appendix/g-emulator.md) |
| Find a file in the repository | [Repository](appendix/f-building.md#repository) |

## Conventions

| Notation | Meaning |
| --- | --- |
| `$C000` | Hexadecimal number |
| `%00010000` | Binary number |
| `$1F400` | 17-bit graphics card video address |
| `R`, `W`, `R/W` | Register can be read, written, or both |
| `/IRQ` | Active-low signal |
| `CONFIG` bit 0 | Bit 0 is the least significant bit |
| `VADDR`, `VPUT`, `COPPER` | Assembler macros from `video.inc`, not instructions ([Appendix L](appendix/l-macros.md)) |

Cycle counts are for the computer's 1.8432 MHz clock. Code examples are
ca65 assembly for the 65C02.

> **Note:** a boxed note marks a rule that is easy to break, or behaviour
> that differs from what you might expect.

Search with the box at the top of the page (or press `/`). ◐ switches
between light and dark.
