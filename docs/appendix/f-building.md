# F. Building and flashing

## Repository

| Path | Contents |
| --- | --- |
| `Makefile` | Top-level targets ([Make targets](#make-targets)) |
| `README.md` | Short introduction |
| **`6502/`** | **The computer** |
| `6502/Makefile` | Builds `rom.bin` and the programs, flashes the EEPROM |
| `6502/rom.bin` | EEPROM image: BASIC, then the shell and monitor (built) |
| `6502/boot/` | Shell and monitor ROM: `boot.s` (reset, monitor, keyboard), `shell.s` (the shell), `boot.cfg`, `Makefile` |
| `6502/boot/backup/` | The earlier `boot.s`, which starts in the monitor, and `shell.s` as a program. Not built |
| `6502/boot/hardware/` | Drivers: `acia.s`, `via.s`, `speaker.s`, `keyboard.s` (in the ROM); `SD.s` (in the ROM and the hardware library); `font.s`, the 8×8 font for the graphics programs |
| `6502/boot/utils/` | Utilities in the ROM and the hardware library: `console.s` (printing text and numbers) |
| `6502/boot/generated/` | The ROM's symbols for programs, `rom_defs.s` and `rom_defs.o` (built) |
| `6502/basic/` | BASIC ROM: `basic.s` (EhBASIC), `min_mon.s` (this machine's I/O), `basic.cfg`, `Makefile` |
| `6502/programs/` | Programs loaded at `$0400`, `program.cfg`, `Makefile` |
| `6502/programs/edit.s`, `asm.s` | The editor (loaded at `$6400`) and the assembler: copy `edit.prg` and `asm.prg` to the card's folder `bin` |
| `6502/programs/help.txt` | What `help` and a command shows: copy it to the card's folder `bin` |
| `6502/programs/program.s` | Shell from the mike42 project: `echo`, `hello`, `rx` (XMODEM), `irqtest`, `run`, `dump` |
| `6502/programs/video_test.s` | Graphics card demonstration |
| `6502/programs/video_steps.s` | Graphics card test, one feature at a time ([Troubleshooting](h-troubleshooting.md#video_steps)) |
| `6502/programs/irq_test.s` | Graphics card interrupt test ([Troubleshooting](h-troubleshooting.md#irq_test)) |
| `6502/programs/sd_test.s` | SD card test |
| `6502/tools/` | Python tools ([Utilities](#utilities)), `requirements.txt`, and the venv `make venv` creates |
| `6502/tools/img2sprite.py` | Image to sprite data ([Converting images to sprites](#converting-images-to-sprites)) |
| `6502/tools/img2tiles.py` | Image to tiles and a tile map ([Converting images to tiles](#converting-images-to-tiles)) |
| `6502/tools/imgcommon.py` | Code shared by the two converters |
| `6502/tools/waz.py` | Binary to monitor input |
| `6502/tools/rom.py`, `cycle.py` | Binary to C array; delay in cycles |
| `6502/tools/generate_rom_defs.py` | Writes `rom_defs.s` from the monitor's debug file (run by the build) |
| **`graphics-card/`** | **Graphics card firmware** (Pico SDK, CMake) |
| `main.c` | Start-up and main loop |
| `vga_core.c`, `vga_core.h` | Video timing (VGA and TV), bus input, line drawing |
| `videochip.c`, `videochip.h` | Video chip: registers, layers, sprites, copper, interrupts |
| `escape_seq.c`, `vga_graphics.c`, `vga_fonts.c` | Text console: escape codes, drawing, fonts |
| `memin.pio` | Bus sampling |
| `hsync.pio`, `vsync.pio`, `scanline.pio`, `tvsync.pio` | Video signal generation |
| **`emulator/`** | **The emulator** (Electron, TypeScript): `src/`, `machine.json`, `package.json` ([The emulator](g-emulator.md)) |
| **`docs/`** | **This manual** |
| `docs/index.md`, `docs/book.json` | Front page, chapter order |
| `docs/computer/`, `docs/graphics-card/`, `docs/appendix/` | Parts I, II and the appendices |
| `docs/graphics-card/examples/` | `video.inc`, `quickstart.s`, `recipes.s` |
| `docs/datasheets/` | [Datasheets](k-datasheets.md) |
| `docs/tools/` | `build-site.mjs`, which builds `docs/site/` |
| `.github/workflows/pages.yml` | Builds the manual on GitHub and publishes it with GitHub Pages |

## Tools

| Tool | Used for | Install (Ubuntu) |
| --- | --- | --- |
| ca65, ld65 | ROM and programs | `sudo apt install cc65` |
| make | Everything | Usually installed |
| python3 | The tools in `6502/tools/`; the image converters need Pillow | Usually installed; `python3-venv` for `make venv` |
| minipro + TL866-family programmer | Flashing the EEPROM | [minipro](https://gitlab.com/DavidGriffith/minipro) |
| node | The emulator, this manual | [nodejs.org](https://nodejs.org) or nvm |
| Pico SDK, CMake, `arm-none-eabi-gcc` | Graphics card firmware | [Pico SDK](https://github.com/raspberrypi/pico-sdk) |

## Make targets

Run from the top of the repository:

| Target | Builds |
| --- | --- |
| `make` | `6502/rom.bin` |
| `make programs` | `6502/programs/*.bin`, and `*.prg` for the SD card, after the ROM (the programs link against its symbols) |
| `make build` | ROM, programs, then `waz.py` for the default program |
| `make flashrom` | Writes `rom.bin` to the EEPROM |
| `make venv` | Creates the Python environment in `6502/tools/` (Pillow, pyperclip) |
| `make run.python` | Runs `waz.py` in that environment, creating it first if needed |
| `make clean` | Removes all build output |
| `make clean.build` | Removes intermediate files, keeps the `.bin` and `.prg` files |
| `make emu` | Builds the ROM and starts the emulator |
| `make emu.deb` | Builds the emulator's installable package |
| `make vscode-debug` | Installs the VS Code debugger extension ([Debugging in VS Code](g-emulator.md#debugging-in-vs-code)) |
| `make docs` | Builds this manual into `docs/site/` |

## The ROM

```
rom.bin = basic/basic.bin (16 KB) + boot/boot.bin (16 KB)    = 32 KB
```

| Image | Source | Linker config |
| --- | --- | --- |
| `6502/basic/basic.bin` | `basic.s`, `min_mon.s` | `basic.cfg` |
| `6502/boot/boot.bin` | `boot.s`, `shell.s`, `hardware/*.s`, `utils/console.s` | `boot.cfg` |

Each config places `CODE` at `$C000` and `VECTORS` at `$FFFA`, and pads the
image to 16 KB. Building the monitor also writes
`6502/boot/generated/rom_defs.s` (with `6502/tools/generate_rom_defs.py`, from the
debug file): an `.export` for every label in `boot.s`, and `shell_return`, used by programs
([Calling the ROM](../computer/12-programming.md#calling-the-rom)).

> **Note:** each image must keep its vectors in its last six bytes.

The routines programs use have a jump at a fixed address, `$FFA0` and up
([list](a-computer-reference.md#rom-routines)). To add one, put a `JUMP` line at the
end of the list in `shell.s`.

> **Note:** never move the list or change its order: programs already on a card
> would stop working.

## Flashing the EEPROM

Take the AT28C256 out of the board (the board cannot write it), put it in
the programmer, and run:

```bash
make flashrom
```

which runs `minipro -p AT28C256 -u -w rom.bin`; `-u` removes the chip's
software write protection first.

## Programs

```bash
make programs
```

assembles every `.s` file in `6502/programs/` and links it with
`program.cfg`, `rom_defs.o` and `hardware.lib`
([The hardware library](../computer/12-programming.md#the-hardware-library)). A program is assembled again when it, or a
file it includes (such as a converted image), changes. Loading:
[Loading a program](../computer/05-monitor.md#loading-a-program-over-the-serial-port).

## Graphics card firmware

In `graphics-card/`:

```bash
cmake -S . -B build -G "Unix Makefiles" -DPICO_SDK_PATH=$HOME/pico-sdk -DPICO_BOARD=pico2
```

```bash
cmake --build build -j8
```

The result is `build/pico6502.uf2`. To flash it:

1. Hold **BOOTSEL** while connecting the Pico 2 by USB, or, with the
   firmware running, set its USB serial port to 1200 baud
   (`stty -F /dev/ttyACM0 1200`).
2. A drive named `RP2350` appears. Copy the `.uf2` file to it.
3. The Pico restarts with the new firmware.

With only USB power and a screen, the firmware shows a blue console screen.

The firmware can be checked against the emulator, frame by frame, with the
replay tool in the separate `pico-video-chip` project (`host/`):

```bash
make -C ~/Documents/projects/pico-video-chip/host check EMU=$PWD/emulator PROGRAM=$PWD/6502/programs/video_test.bin FW=$PWD/graphics-card
```

## Utilities

The Python tools are in `6502/tools/`. `make venv` creates a virtual
environment there with their packages: `6502/tools/.venv-linux`
(`6502/tools/.venv` on a Mac). Run a tool with that environment's
`bin/python3`, or with `python3` if the packages are installed.

| Command (in `6502/`) | Function |
| --- | --- |
| `python3 tools/waz.py [file.bin] [-a addr] [-o out.txt] [--no-run]` | Binary to monitor input ([The monitor](../computer/05-monitor.md#loading-a-program-over-the-serial-port)) |
| `python3 tools/img2sprite.py image [options]` | Image to sprite data ([below](#converting-images-to-sprites)) |
| `python3 tools/img2tiles.py image [options]` | Image to tiles and a tile map ([below](#converting-images-to-tiles)) |
| `python3 tools/rom.py file.bin` | Binary to a C array in `rom.h` |
| `python3 tools/cycle.py ms` | Cycles in *ms* milliseconds at 1.843 MHz |

## Converting images to sprites

`img2sprite.py` turns an image (PNG, GIF, BMP, …) into a ca65 source file
with sprite patterns and the palette entries they use. It needs Pillow.

```bash
python3 tools/img2sprite.py ship.png                       # one sprite, 4bpp: ship.s
python3 tools/img2sprite.py walk.png --size 16x16          # a sheet of 16x16 frames
python3 tools/img2sprite.py photo.png --bpp 8 --quantize   # up to 255 colours
```

| Option | Function |
| --- | --- |
| `-o file.s` | Output file (default: the image's name with `.s`) |
| `--name label` | Label prefix (default: the output file's name) |
| `--bpp 4` or `8` | Pattern format (default: 4) |
| `--size WxH` | Frame size, 8, 16, 32 or 64 each way (default: the whole image) |
| `--first n` | 8bpp: palette entry of the first colour (default: 1) |
| `--transparent RRGGBB` | This colour is transparent, as well as pixels with alpha below 128 |
| `--quantize` | Reduce the colours to what fits: 15 (4bpp), 256 − `first` (8bpp) |
| `--preview file.png` | Also write the frames as the card shows them (3 bits a channel), 4× larger |

**Frames.** An image larger than `--size` is a sheet: it is cut into frames
left to right, then top to bottom, and the frames are stored one after
another.

**Colours.** Every colour is rounded to 4 bits a channel for the palette
(the card then shows 3 bits a channel: [Output levels](../graphics-card/04-palette.md#output-levels)). In an RGB or RGBA
image the colours get values 1, 2, 3, … in the order they first appear; in
an indexed image the values are the image's palette indices, and index 0
is transparent. Value 0 is always transparent.

**Output.** For `ship.png`:

| Label | Contents |
| --- | --- |
| `ship_pattern` … `ship_pattern_end` | The patterns: copy to video memory at a multiple of 32 bytes |
| `ship_palette` | `ship_COLOURS` entries, 2 bytes each: 4bpp, copy to `PAL + (bank × 16 + 1) × 2`; 8bpp, to `PAL + ship_FIRST × 2` |
| `ship_WIDTH`, `ship_HEIGHT` | Frame size in pixels |
| `ship_FRAMES`, `ship_FRAME_BYTES` | Number of frames, bytes a frame |
| `ship_FRAME_UNITS` | `PATTERN` step from one frame to the next |
| `ship_ATTR` | Size bits for `ATTR`: add flips and a depth |
| `ship_OPTS` | Format bit for `OPTS`: for 4bpp, add the palette bank × 16 |
| `ship_COLOURS`, `ship_FIRST` | Palette entries used, and the first one |

```asm
        .include "ship.s"
        ; ... copy ship_pattern to $06000 and ship_palette to bank 2
        VADDR SPR + 0 * 8 + S_PATTERN
        VPUT16 $06000 / 32
        VPUT ship_ATTR | SPR_FRONT
        VPUT ship_OPTS | 2 << 4                ; palette bank 2
```

The data is in CPU memory: copy it with a routine such as
[`vcopy`](../graphics-card/11-recipes.md#copy-a-block-from-cpu-ram).

## Converting images to tiles

`img2tiles.py` turns an image into 8×8 tiles, a tile map that rebuilds the
image, and the palette entries, as a ca65 source file. It needs Pillow.

```bash
python3 tools/img2tiles.py level.png                    # 4bpp tiles and map: level.s
python3 tools/img2tiles.py title.png --bpp 8 --quantize # up to 255 colours
python3 tools/img2tiles.py font.png --no-dedupe         # every cell a tile, in order
```

| Option | Function |
| --- | --- |
| `-o file.s` | Output file (default: the image's name with `.s`) |
| `--name label` | Label prefix (default: the output file's name) |
| `--bpp 4` or `8` | Tile format (default: 4) |
| `--bank n` | 4bpp: first palette bank to use (default: 1; bank 0 is the console's colours) |
| `--first n` | 8bpp: palette entry of the first colour (default: 1) |
| `--map-width n` | Map width: 32, 64, 128 or 256 (default: the smallest that holds the image) |
| `--tile-base n` | Number of the first tile, for tiles stored after others (default: 0) |
| `--no-flip` | Do not reuse mirrored tiles |
| `--no-dedupe` | Store every 8×8 cell as a tile, left to right, top to bottom; no empty tile 0 |
| `--transparent RRGGBB` | This colour is transparent, as well as pixels with alpha below 128 |
| `--quantize [n]` | Reduce to *n* colours first (default: 15 for 4bpp, 256 − `first` for 8bpp) |
| `--preview file.png` | Also write the image rebuilt from the tiles and map, as the card shows it, 2× larger |

The image's width and height must be multiples of 8. It is cut into tiles
row by row:

- **Repeats are stored once.** A tile that is a mirror image of a stored one
  is drawn with the map entry's flip bits ([Map entries](../graphics-card/05-tiles-and-maps.md#map-entries)).
- **Tile 0 is the empty tile**, so the parts of a map cleared to 0 show
  nothing. Empty cells of the image map to it.
- **4bpp: one palette bank a tile.** Each tile has up to 15 colours; the
  converter shares the tiles out over banks `--bank`, `--bank` + 1, … and
  puts the bank in each map entry. The whole image can have more than 15
  colours, up to 15 a bank.
- **Indexed images** keep their palette indices. For 4bpp, index *i* is
  value *i* mod 16 in bank *i* ÷ 16, so all of a tile's indices must be in
  one block of 16; index 0 of each block is transparent.

**Output.** For `level.png`:

| Label | Contents |
| --- | --- |
| `level_tiles` … `level_tiles_end` | The tiles: copy to `TILE_ADDR + level_TILE_BASE × level_TILE_BYTES` |
| `level_map` … `level_map_end` | The map, `level_ROWS` rows of `level_MAP_W` entries: copy to `MAP_ADDR` |
| `level_palette` | `level_COLOURS` entries: copy to `PAL + level_FIRST × 2`. Entry 0 of each bank after the first is written as `$000` |
| `level_CONFIG` | The layer's `CONFIG`: on, tile type, map width and height |
| `level_TILES`, `level_TILE_BASE`, `level_TILE_BYTES` | Tiles stored, the first tile's number, bytes a tile |
| `level_COLS`, `level_ROWS`, `level_MAP_W` | Image size in tiles; map width |
| `level_FIRST`, `level_COLOURS` | First palette entry, and the number written |

```asm
        .include "level.s"
        ; ... copy level_tiles to $00000, level_map to $04000,
        ;     and level_palette to PAL + level_FIRST * 2
        VADDR LAYER0 + L_CONFIG
        VPUT level_CONFIG
        VPUT $00                ; MAP_ADDR  = $04000
        VPUT $40
        VPUT $00
        VPUT $00                ; TILE_ADDR = $00000
        VPUT $00
        VPUT $00
```

## This manual

```bash
make docs
```

writes `docs/site/`; open `docs/site/index.html` in a browser. The
chapters are the Markdown files in `docs/`, in the order given by
`docs/book.json`. Links to source files become pages of the site.

The build stops with an error on a broken link or a missing chapter.

### Publishing with GitHub Pages

`.github/workflows/pages.yml` builds the manual on GitHub and publishes it
with GitHub Pages. It runs on every push to `main` that changes `docs/`,
`6502/`, `emulator/` or `graphics-card/`, and from the repository's
**Actions** tab (**Manual**, **Run workflow**). A build that fails publishes
nothing.

To turn it on, once: on GitHub, **Settings**, **Pages**, **Build and
deployment**, **Source**: **GitHub Actions**. The manual is then at
`https://<user>.github.io/<repository>/`.
