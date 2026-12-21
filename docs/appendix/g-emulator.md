# G. The emulator

`emulator/` emulates this machine: the W65C02, the memory map, the VIA with
the keyboard adapter and SD card, the ACIA, the two-image ROM and its
switch, and the graphics card. It runs `rom.bin` and programs unchanged.
All options are in [`emulator/README.md`](../../emulator/README.md).

## Running

```bash
make emu
```

builds `rom.bin`, installs the emulator's packages on first use, and starts
it. As an installed application:

```bash
make emu.deb
```

```bash
sudo apt install ./emulator/release/6502-emulator_0.1.0_amd64.deb
```

Start **6502 Emulator** and open `emulator/machine.json` (**File › Open
Machine Config…**).

## The window

| Part | Function |
| --- | --- |
| Screen | The graphics card. Click it and type: keys go through the emulated keyboard adapter |
| Run, Pause, Step, Reset | CPU control. F9 run/pause, F10 step |
| ROM | Switch SW2: BASIC (low) or monitor (high); changing it resets |
| Insert…, Eject | SD card image |
| **Serial** tab | Terminal on the ACIA |
| **Debugger** tab | Registers, disassembly, breakpoints, memory, VIA, ACIA and SD state |
| **Config** tab | Machine description; **Reload ROM when rebuilt** |
| Load binary… | Load a file at an address (programs: `0400`), set PC, run |
| Type file… | Type a text file on the keyboard |
| Send to serial… | Send a file over the ACIA with a gap between characters |
| Ctrl+Shift+V | Type the clipboard on the keyboard |

**Reset** also resets the graphics card to its power-on state. While
paused, the screen shows the picture drawn from the current video memory;
while running, it is drawn line by line in step with the CPU.

## `machine.json`

```json
{
  "clockHz": 1843200,
  "regions": [
    { "type": "ram",  "name": "ram",     "start": "$0000", "end": "$7FFF", "init": "random" },
    { "type": "via",  "name": "via",     "start": "$8000", "end": "$83FF" },
    { "type": "acia", "name": "acia",    "start": "$8400", "end": "$87FF" },
    { "type": "pico", "name": "display", "start": "$8800", "end": "$8BFF" },
    { "type": "rom",  "name": "rom",     "start": "$C000", "end": "$FFFF",
      "file": "../6502/rom.bin", "banks": { "low": "$0000", "high": "$4000" }, "bank": "low" }
  ],
  "vga":      { "region": "display", "videoChip": true, "output": "vga", "rgb333": true },
  "keyboard": { "via": "via", "mode": "ascii", "upperCase": true, "dataPort": "B", "interrupt": "CB1" },
  "sdcard":   { "via": "via", "port": "A", "cs": "%00001000", "clk": "%00000100",
                "mosi": "%00100000", "miso": "%00010000", "image": "sd.img" },
  "serial":   { "acia": "acia", "charGapMicros": 600 }
}
```

(Shortened.)

| Setting | Function |
| --- | --- |
| `clockHz` | CPU clock: 1,843,200 |
| `"init": "random"` | RAM starts with random contents, as real static RAM does |
| `videoChip` | `true`: the full graphics card. `false`: console only; writes to `$8801–$8803` become console text |
| `output` | `"vga"`, `"tv50"` (the TV jumper), `"tv60"` (firmware built with `TV_60HZ`) |
| `rgb333` | `true`: colours rounded to the card's 3-bit output. `false`: full 12-bit colours |
| `charGapMicros` | Gap between characters for **Send to serial…** |
| `typeGapMicros` | Gap between keys for **Type file…** (30 ms) |
| Unmapped reads | Return `$FF` (`unmappedValue`) |

## Accuracy

The emulator follows the VIA's flags and timers, the ACIA's single receive
byte, the keyboard adapter's missing handshake, the console's fonts and
escape codes, the SD card's commands and the graphics card's line-by-line
drawing. It does not model electrical faults: wiring, pull-ups, level
shifter speed, marginal timing or supply noise.

| Difference | Emulator | Card |
| --- | --- | --- |
| CPU writes in the middle of a frame | Land on the current line | Land up to 2 lines later (VGA), 1 (TV) |
| Copper | Exact | Exact |

## SD card

`sdcard` puts an SD card on VIA port A, backed by an image file. Blocks
written by the CPU are saved to the file. To create an image:

```bash
truncate -s 32M emulator/sd.img
```

```bash
mkfs.fat -F 32 emulator/sd.img
```

## Command-line tools

In `emulator/`:

| Command | Function |
| --- | --- |
| `npm test` | Console, graphics card and SD card tests; boots `rom.bin` |
| `npm run shot -- prog.bin out.png 1 5` | Run a program at `$0400` without a window; save screenshots after 1 and 5 s of CPU time (`out-1s.png`, `out-5s.png`) |
| `VIDEO_OUTPUT=tv50 npm run shot -- …` | The same, with TV timing |
| `node dist/test/video-trace.js prog.bin dir 2` | Record what the graphics card receives |
| `npm run typecheck` | TypeScript check |

## Source

| File (`emulator/src/emu/`) | Emulates |
| --- | --- |
| `cpu65c02.ts` | W65C02 |
| `machine.ts` | Memory map, bus, clock |
| `via6522.ts` | W65C22 |
| `acia6551.ts` | W65C51 |
| `ps2keyboard.ts` | Keyboard and adapter |
| `sdcard.ts` | SD card, SPI mode |
| `picovga.ts`, `picoFonts.ts` | Text console |
| `videochip.ts` | Graphics card video chip |
| `config.ts` | `machine.json` |
| `disasm.ts` | Disassembler |
