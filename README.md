# 6502

A W65C02 computer (based on the mike42 6502 board), a Raspberry Pi Pico 2
graphics card for it, and a desktop emulator of both.

| Folder | What |
| --- | --- |
| [`6502/`](6502) | The computer: shell with a Wozmon-style monitor, and EhBASIC ROMs, programs, Python tools |
| [`graphics-card/`](graphics-card) | The Pico 2 firmware: VGA or SCART, tiles, sprites, copper |
| [`emulator/`](emulator) | The emulator (Electron), graphics card included |
| [`docs/`](docs) | The book, datasheets and the schematic |

## Build

Needs cc65 (`ca65`, `ld65`); the emulator also needs Node.js, the firmware the Pico SDK.

```bash
make            # 6502/rom.bin
make programs   # 6502/programs/*.bin
make flashrom   # burn the EEPROM (minipro)
make emu        # run the emulator
make docs       # build the book: docs/site/index.html
make venv       # Python environment for 6502/tools (waz.py, img2sprite.py, img2tiles.py)
```

The firmware builds with CMake: see [`graphics-card/README.md`](graphics-card/README.md).
Start reading the book at [`docs/index.md`](docs/index.md).
On GitHub, `.github/workflows/pages.yml` publishes it with GitHub Pages
(Settings > Pages > Source: GitHub Actions).
