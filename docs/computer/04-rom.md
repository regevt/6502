# 4. The ROM

## Two programs in one chip

The AT28C256 EEPROM holds 32 KB, but the CPU only sees 16 KB of it at
`$C000–$FFFF`. Switch **SW2** drives the EEPROM's A14 pin (`ROMSEL`) and so
picks which half you see:

| SW2 | EEPROM bytes | File | Program |
| --- | --- | --- | --- |
| low | `$0000–$3FFF` | `6502/basic/basic.bin` | Enhanced BASIC 2.22p5 ([BASIC](06-basic.md)) |
| high | `$4000–$7FFF` | `6502/boot/boot.bin` | the Wozmon-style monitor ([The monitor](05-monitor.md)) |

Each half is a complete ROM image with its own reset, IRQ and NMI vectors at
its top. Flip the switch, then press reset: the CPU starts in the other
program. (Flipping it while the CPU runs swaps the ROM under its feet and it
will crash; that's harmless, just press reset.)

## Building `rom.bin`

From the top of the repository (or in `6502/`):

```bash
make rom.bin
```

This runs `make` in `6502/basic/` and `6502/boot/` and joins the two images,
BASIC first:

```
rom.bin = basic/basic.bin (16 KB) + boot/boot.bin (16 KB)    = 32 KB
```

The sub-Makefiles call `ca65` and `ld65`. `6502/boot/Makefile` names the Mac
Homebrew paths in variables that it doesn't use; the rules call `ca65` and
`ld65` from your `PATH`, so it works on Linux too.

Both halves link with a config (`6502/basic/basic.cfg`, `6502/boot/boot.cfg`) that
puts `CODE` at `$C000`, `VECTORS` at `$FFFA`, and fills the rest with `$00`
so each image is exactly 16 KB.

Building the monitor also writes `6502/boot/generated/rom_defs.s`: every label and
constant in the monitor ROM as `.export` lines, made from the debug file by
`generate_rom_defs.py`. Programs link with it to call ROM routines by name
(see [Writing programs](12-writing-programs.md#calling-the-rom)).

## Flashing the EEPROM

With a TL866-family programmer and [minipro](https://gitlab.com/DavidGriffith/minipro):

```bash
make flashrom
```

which runs `minipro -p AT28C256 -u -w rom.bin` (`-u` turns off the chip's
software write protection first). Take the EEPROM out of the board to
program it; the board can't write to it (its /WE is tied high).

Programming the whole 32 KB each time is simplest, since both halves come
from one file.

## Before you flash: try it in the emulator

```bash
make emu
```

builds `rom.bin` and starts the emulator, which loads it with the same two
halves and a **ROM** switch in its toolbar ([The emulator](13-emulator.md)).
With "Reload ROM when rebuilt" ticked, every `make` reloads it.

`npm test` in `emulator/` includes a headless boot of `rom.bin`.

## Changing the ROM

- The monitor is `6502/boot/boot.s`, with its drivers in `6502/boot/hardware/`.
- BASIC's machine-specific parts (reset, I/O, interrupts) are all in
  `6502/basic/min_mon.s`; `6502/basic/basic.s` is EhBASIC itself and rarely needs
  touching.
- Keep the vectors: each image's last six bytes must point at its NMI, reset
  and IRQ code.
- Re-check every program that uses `rom_defs.s`: when the monitor changes,
  its routines move, and programs linked against the old addresses must be
  rebuilt.

## `rom.py`

`python3 rom.py <file.bin>` writes `rom.h`, a C array of the file's bytes
(16 per row). It was used to feed a ROM image to a microcontroller-based
programmer or ROM emulator; it isn't part of the normal build.
