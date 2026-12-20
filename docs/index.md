# The 6502 Computer

A manual for a home-built **W65C02** computer: Michael Billington's
[6502 computer](https://github.com/mike42/6502-computer) board with a PS/2
keyboard, a serial port, a Wozmon-style monitor and EhBASIC in ROM, and a
Raspberry Pi Pico on the bus driving a VGA screen, which is growing into a
**graphics card** with tile layers, sprites, a 4096-colour palette and a
copper.

## The two parts

| Part | For |
| --- | --- |
| [**The computer**](computer/README.md) | how the machine is built and wired, the memory map, the ROMs, the I/O chips, writing and loading programs, the emulator |
| [**The graphics card**](graphics-card/README.md) | programming the Pico 2 video chip: registers, palette, tiles, bitmaps, sprites, the copper, interrupts, recipes |

## Where to start

| If you want to… | Read |
| --- | --- |
| understand the machine | [Overview](computer/01-overview.md), then [Memory map](computer/02-memory-map.md) |
| type something in and see it run | [The monitor](computer/05-monitor.md) or [BASIC](computer/06-basic.md) |
| write your first program | [Writing programs](computer/12-writing-programs.md) |
| draw on the screen | [Graphics card quick start](graphics-card/00-quick-start.md) |
| try it all without the hardware | [The emulator](computer/13-emulator.md) |
| look something up | [Computer reference](computer/15-reference.md), [graphics reference card](graphics-card/13-reference.md) |
| know what's broken or unfinished | [Known issues](computer/14-known-issues.md), [graphics card limits](graphics-card/14-limits-and-troubleshooting.md) |

## About this book

The pages are built from the Markdown files in `docs/` by
`docs/tools/build-site.mjs`, which needs only node:

```bash
make docs
```

writes the site to `docs/site/`; open `docs/site/index.html` in a browser
(it works straight from the disk). Edit the `.md` files, not the HTML; the
chapter order is in `docs/book.json`.

Use the search box (or press `/`) to find anything, and ◐ for dark mode.

> **Status (December 2026).** Part I describes the board as built, from the
> schematic and the ROM sources. The graphics card in Part II works in the
> emulator and its firmware builds, but hasn't run on hardware yet.
