# 13. The emulator

`emulator/` is an Electron + TypeScript emulator of this exact machine: the
W65C02, the memory map from the schematic, the VIA with the keyboard adapter
and SD card on its pins, the ACIA, the two-half ROM with its switch, and the
Pico VGA console (and the planned [graphics card](../graphics-card/README.md)).
It runs `rom.bin` and your programs unchanged.

Its own README, with every option, is [`emulator/README.md`](../../emulator/README.md).
This chapter is the short version.

## Running it

From the project root:

```bash
make emu
```

builds `rom.bin`, installs the emulator's packages the first time, and starts
it. Or install it as an app:

```bash
make emu.deb
```

```bash
sudo apt install ./emulator/release/6502-emulator_0.1.0_amd64.deb
```

then start "6502 Emulator" from the app launcher and open
`emulator/machine.json` (File › Open Machine Config…).

## The window

| Part | Does |
| --- | --- |
| VGA screen | the Pico console (or the graphics card in mode 1). Click it and type: keys go through the emulated PS/2 adapter to the VIA, as on the board |
| Toolbar: Run / Pause / Step / Reset | control the CPU (F9 run/pause, F10 step) |
| Toolbar: ROM | the SW2 switch: BASIC (low) or the monitor (high); flipping it resets |
| Toolbar: Insert… / Eject | the SD card image |
| **Serial** tab | a terminal on the ACIA |
| **Debugger** tab | registers, disassembly, breakpoints, memory, VIA/ACIA/SD state |
| **Config** tab | the machine description; "Reload ROM when rebuilt" |
| Load binary… | put a file into memory (e.g. a program at `0400`), set PC, run |
| Type file… | type a text file on the keyboard |
| Send to serial… | send a file over the ACIA, with a gap between characters |

Ctrl+Shift+V types the clipboard on the keyboard.

## `machine.json`

The machine is described in `emulator/machine.json`:

```json
{
  "clockHz": 1843200,
  "regions": [
    { "type": "ram",  "name": "ram",     "start": "$0000", "end": "$7FFF", "init": "random" },
    { "type": "via",  "name": "via",     "start": "$8000", "end": "$83FF" },
    { "type": "acia", "name": "acia",    "start": "$8400", "end": "$87FF" },
    { "type": "pico", "name": "display", "start": "$8800", "end": "$8BFF" },
    { "type": "null", "name": "irqctl",  "start": "$8C00", "end": "$8FFF", "fill": "$00" },
    { "type": "rom",  "name": "rom",     "start": "$C000", "end": "$FFFF",
      "file": "../rom.bin", "banks": { "low": "$0000", "high": "$4000" }, "bank": "low" }
  ],
  "vga":      { "region": "display", "videoChip": true, "output": "vga", "rgb333": true,
                "font": 0, "bootScreen": true },
  "keyboard": { "via": "via", "mode": "ascii", "upperCase": true, "dataPort": "B", "interrupt": "CB1" },
  "sdcard":   { "via": "via", "port": "A", "cs": "%00001000", "clk": "%00000100",
                "mosi": "%00100000", "miso": "%00010000", "image": "sd.img" },
  "serial":   { "acia": "acia", "charGapMicros": 600 }
}
```

(shortened; see the file for every field). Things worth knowing:

- **`clockHz`** is 1,843,200, the board's oscillator (see
  [The clock](03-cpu-clock-reset.md#the-clock)), so timing loops, baud
  delays and the video frame budget match the real machine.
- **`"init": "random"`** fills RAM with garbage at power-on, like real static
  RAM, so a program that forgets to initialise a variable fails here too.
- **`videoChip`** turns the [graphics card](../graphics-card/README.md) on;
  without it `$8800–$8803` are all the plain console. With it, **`output`**
  (`"vga"` or `"tv50"`) sets the card's picture timing, and
  **`rgb333`** shows its 3-3-3 colours
  ([Emulator and tools](../graphics-card/12-emulator-and-tools.md#turning-the-chip-on-in-the-emulator)).
- Regions can be added or moved to try a different memory map.

## What it gets right, and what it can't

It follows the real chips and the firmware closely: the VIA's flags and
timers, the ACIA's single receive buffer, the keyboard adapter's lack of
handshake (fast typing drops keys, as on the board), the Pico console's
fonts and escape codes, the SD card's command set.

It can't show electrical problems: a loose wire, a missing pull-up, a slow
level shifter, marginal timing, a noisy power supply. A program that works in
the emulator and not on the board usually has one of those.

## SD card

`sdcard` puts an SD card on VIA port A (CLK PA2, CS PA3, MISO PA4, MOSI PA5)
backed by an image file. To make one:

```bash
truncate -s 32M emulator/sd.img
```

```bash
mkfs.fat -F 32 emulator/sd.img
```

Blocks the 6502 writes are saved into the file. **Insert…** and **Eject** swap
cards while running.

## Without the window

| Command (in `emulator/`) | Does |
| --- | --- |
| `npm test` | console tests, graphics chip tests, SD card tests, a headless boot of `rom.bin` |
| `npm run shot -- prog.bin out.png 1 5` | run a program at `$0400`, save screenshots at 1 and 5 seconds |
| `node dist/test/video-trace.js prog.bin dir 2` | record what the graphics chip receives, for the firmware check |
| `npm run typecheck` | TypeScript check |

## Inside

| File (`emulator/src/emu/`) | Emulates |
| --- | --- |
| `cpu65c02.ts` | the W65C02 (all instructions, cycle counts, `WAI`/`STP`) |
| `machine.ts` | the memory map, the bus, the clock, wiring devices together |
| `via6522.ts` | the W65C22 |
| `acia6551.ts` | the W65C51 |
| `ps2keyboard.ts` | the keyboard and the ATmega328P adapter |
| `sdcard.ts` | an SD card in SPI mode |
| `picovga.ts`, `picoFonts.ts` | the JJ6502 Pico VGA console |
| `videochip.ts` | the planned graphics chip |
| `config.ts` | reading `machine.json` |
| `disasm.ts` | the debugger's disassembler |
