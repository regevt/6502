# G. The emulator

`emulator/` emulates this machine: the W65C02, the memory map, the VIA with
the keyboard and SD card, the ACIA, the two-image ROM and its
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
| Screen | The graphics card. Click it and type: keys go to the ROM as from a real PS/2 keyboard |
| Run, Pause, Step, Step over, Reset | CPU control. F5 run/pause, F10 step, F11 step over (a `JSR` runs its whole subroutine). The keys work when the screen isn't focused |
| ROM | What a reset starts: BASIC (low) or shell and monitor (high); changing it resets. Kept between runs. Follows the `basic` command |
| Insert…, Eject | SD card image |
| **Serial** tab | Terminal on the ACIA, with 5,000 lines of scrollback. **Copy** (Ctrl+Shift+C) copies the selection, or everything |
| **Debugger** tab | Registers, disassembly, breakpoints, memory, VIA, ACIA and SD state, with symbols ([Debugging with symbols](#debugging-with-symbols)). Click a section heading to fold it: folded ones move to the bottom and the open ones share the height, the listings showing as many lines as fit |
| Side panel | Drag its left edge to resize it; double-click the edge for the default width |
| **SD card** tab | Files on the card: add, save, delete, new folder ([SD card](#sd-card)) |
| **Config** tab | Machine description; **Reload ROM when rebuilt** |
| Load binary… | Load a file at an address (programs: `0400`), and its `.dbg` symbols. Optionally set PC: it runs if running, stays paused if paused. Opens in the folder used last |
| Reload | Reset the machine, then load the last binary again: same file and address, fresh symbols. With **Set PC** ticked it runs the program, as `0400 R` would. For rebuild-and-try |
| Type file… | Type a text file on the keyboard |
| Send to serial… | Send a file over the ACIA with a gap between characters. Opens in the folder used last |
| Ctrl+Shift+V | Type the clipboard on the keyboard |

The side panel width and the folded Debugger sections are kept between runs.
Full screen is Shift+F11 (F11 is step over).

**Reset** also resets the graphics card to its power-on state. While
paused, the screen shows the picture drawn from the current video memory;
while running, it is drawn line by line in step with the CPU.

### Debugging with symbols

ld65 writes a debug file next to each program (`sd_test.dbg` beside
`sd_test.bin`) and the ROM (`boot/boot.dbg`). The Debugger tab reads them:

- **Load binary…** and **Reload** read the program's `.dbg`; `machine.json`
  names the ROM's (`"symbols"`, by bank). **Load .dbg…** adds another;
  **Clear** drops all but the ROM's.
- The disassembly shows labels (`main:`), names in operands
  (`STZ io_block_id+1`, `JSR sd_read_single_block`) and the source line of
  each instruction (`sd_test.s:39`). Under the registers: where PC is.
- Breakpoints and the memory address take a name as well as an address:
  `sd_read_single_block`, `io_buffer`, `@loop` (a cheap local, when only one
  has that name).

To step a program from its first instruction: **Pause**, **Load binary…** at
`0400` with **Set PC** ticked, then **Step** (F10), or **Step over** (F11)
to run a `JSR` without going into the subroutine. The machine stays paused at
`$0400` until **Run**. After a rebuild, **Reload** puts the new version in the
same way.

### Debugging in VS Code

The emulator is also a debugger for VS Code: breakpoints in the `.s` file,
stepping by source line, and the program's registers and memory, while it
runs in the emulator. It uses the same `.dbg` files.

Install the extension once, from the top of the repository:

```bash
make vscode-debug
```

Then run **Developer: Reload Window** in VS Code.

`.vscode/launch.json` has two configurations:

| Configuration | Does |
| --- | --- |
| Debug asm program (this file) | Builds the programs (task **build program**), loads the `.bin` of the `.s` file edited last at `$0400`, and starts it: its `RTS` returns to the shell. Stops at the first instruction. Starts the emulator if it isn't running |
| Attach to the emulator | Debugs what the emulator runs now: the ROM, or a program started from the monitor |

Open the program's `.s` file, click in the margin for a breakpoint, and press
F5. The focus can be anywhere (the terminal, `launch.json`): F5 runs the
program of the `.s` file edited last.

| VS Code | In the emulator |
| --- | --- |
| Breakpoints | On a line of a `.s` file (a line without code moves to the next one with code), on a name (**Function Breakpoint**: `sd_reset`), or on an instruction in the Disassembly view |
| Continue, Pause (F5, F6) | Run, Pause |
| Step Over (F10) | To the next source line; a `JSR` runs to its end |
| Step Into (F11) | To the next source line, into a `JSR`'s subroutine |
| Step Out (Shift+F11) | To the instruction after the `JSR` that called the current routine |
| Call stack | The routines that led here. The bottom one, **shell** or **monitor**, is where the program returns |
| Variables › Registers | A, X and Y (hex, decimal and the ASCII character), SP, PC, P and the cycle count; double-click one to change it |
| Watch, hover, Debug Console | A register (`a`, `x`, `sp`), a name or an address. See below |
| **Memory** panel, below Variables and Watch | Memory as hex and text. See below |
| Memory view (the binary icon on a watch or register) | The same memory in an editor tab, editable |
| Disassembly view | With names and source lines; steps by instruction there |
| Debug Console | Also shows what the program sends to the serial port |

A name or address in Watch shows the byte there: `io_buffer` is its first
byte only. A format after a comma shows more:

| Watch | Shows |
| --- | --- |
| `io_buffer` | The byte at `io_buffer` |
| `io_buffer,16` | 16 bytes (up to 256) |
| `io_buffer+$16,w` | A 16-bit value, low byte first |
| `io_buffer+$1C,l` | A 32-bit value |
| `io_buffer,s` | Text, up to a 0 byte |
| `$0400`, `1024`, `%1010` | Addresses: hex, decimal, binary |

#### The Memory panel

Type where to look in the box at the top and press Enter:

| Type | Shows |
| --- | --- |
| `shell_buffer`, `io_buffer+$20` | Memory from that name on |
| `$0400` | Memory from that address on |
| `sp` | The stack: its next free byte, then what is on it |

- Bytes that changed since the last stop are in bold red.
- To change a byte, double-click it, type two hex digits and press Enter.
  Esc leaves it as it was.
- **◀** and **▶** go a page back and forward; the mouse wheel goes two lines.
- While the program runs, the panel is updated twice a second.
- Each line has 16 bytes. Drag the side bar wider to see whole lines, or
  scroll sideways with Shift and the mouse wheel.

The emulator's own Run, Pause and Step keep working while VS Code is
connected, and VS Code follows them.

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
      "file": "../6502/rom.bin", "banks": { "low": "$0000", "high": "$4000" }, "bank": "high",
      "bankSelect": { "high": ["$9800", "$9BFF"], "low": ["$9C00", "$9FFF"] },
      "symbols": { "high": "../6502/boot/boot.dbg" } }
  ],
  "vga":      { "region": "display", "videoChip": true, "output": "vga", "rgb333": true },
  "keyboard": { "via": "via", "mode": "ps2", "dataPort": "A", "dataPin": "%10000000", "interrupt": "CA1" },
  "sdcard":   { "via": "via", "port": "A", "cs": "%00001000", "clk": "%00000100",
                "mosi": "%00100000", "miso": "%00010000", "image": "sd.img" },
  "sound":    { "via": "via", "dataPort": "B", "controlPort": "A",
                "bdir": "%00000010", "bc1": "%01000000" },
  "serial":   { "acia": "acia", "charGapMicros": 600 }
}
```

(Shortened.)

| Setting | Function |
| --- | --- |
| `clockHz` | CPU clock: 1,843,200 |
| `"init": "random"` | RAM starts with random contents, as real static RAM does |
| `mode` | `"ps2"`: the keyboard's two wires, the clock on `interrupt` and the data on `dataPin`. `"ascii"`: the older ATmega328P adapter, for an older ROM |
| `upperCase` | `"ascii"` only. Letters sent as capitals: `true` always, `false` never, `"low"` only with the `low` ROM bank (BASIC) |
| `videoChip` | `true`: the full graphics card. `false`: console only; writes to `$8801–$8803` become console text |
| `output` | `"vga"`, `"tv50"` (the TV jumper), `"tv60"` (firmware built with `TV_60HZ`) |
| `rgb333` | `true`: colours rounded to the card's 3-bit output. `false`: full 12-bit colours |
| `bankSelect` | The ROM switch: writes to these addresses select the bank |
| `symbols` | ROM debug file(s) for the debugger: a path, or bank name to path |
| `sound` | The AY-3-8910 sound chip: `dataPort` has its data pins, `bdir` and `bc1` are its control pins on `controlPort`. Leave it out for a computer without one |
| `charGapMicros` | Gap between characters for **Send to serial…** |
| `typeGapMicros` | Gap between keys for **Type file…** (30 ms) |
| Unmapped reads | Return `$FF` (`unmappedValue`) |

## Accuracy

The emulator follows the VIA's flags and timers, the ACIA's single receive
byte, the keyboard's clock and data, the console's fonts and
escape codes, the SD card's commands and the graphics card's line-by-line
drawing. It does not model electrical faults: wiring, pull-ups, level
shifter speed, marginal timing or supply noise.

| Difference | Emulator | Card |
| --- | --- | --- |
| CPU writes in the middle of a frame | Land on the current line | Land up to 2 lines later (VGA), 1 (TV) |
| Copper | Exact | Exact |

## Sound chip

The emulator has an AY-3-8910 sound chip, connected like this:

| Sound chip | Connected to |
| --- | --- |
| DA0–DA7 | VIA PB0–PB7 |
| BDIR | VIA PA1, with 10 kΩ to ground |
| BC1 | VIA PA6, with 10 kΩ to ground |
| BC2 | +5 V |
| Clock | CLK, 1.8432 MHz |
| /RESET | /RES |
| Analog A, B and C | Joined: mono |

You hear it on your computer's speakers. Set the loudness with **Volume** in
the toolbar.

- With **Speed** at 2× the notes are an octave higher. At **Max** there is no sound.
- **Pause** stops the sound. **Reset** silences the chip.
- The **Debugger** tab shows the registers under **Devices**, with the note,
  volume and noise of each channel.
- A line that starts with `!` there means your program would go wrong on the
  real chip: a write pulse longer than 10 µs, or a read while port B was still
  set to output.

## SD card

The [shell](../computer/05-monitor.md#the-shell) makes, saves and deletes files on this card.

`sdcard` puts an SD card on VIA port A, backed by an image file. Blocks
written by the CPU are saved to the file. To create an image:

```bash
truncate -s 32M emulator/sd.img
```

```bash
mkfs.fat -F 32 emulator/sd.img
```

### The SD card tab

The **SD card** tab lists the files on the card's FAT16 or FAT32 file system, as a PC
would see them with the card in its reader. Click a folder to open it, and
the path above the list to go back.

| Control | Function |
| --- | --- |
| Add files…, or drop files on the list | Copy files onto the card, into the folder shown. A file with the same name is replaced |
| New folder… | Make a folder |
| Save… | Copy a file from the card to the computer |
| Delete | Delete a file, or a folder and everything in it |
| Refresh | Read the card again, after the 6502 has written to it |

New names are stored as 8.3 names only, in capitals: `hello.txt` becomes
`HELLO.TXT`, and a longer name gets a `~1` name (`ALONGF~1.DAT`). Long
names already on the card are shown; hover over one for its 8.3 name.

Changes go to the image file at once. A 6502 program that has the card
open does not know about them: start it again after changing files.

The card must be FAT16 or FAT32 with 512-byte sectors: either the whole
image (as `mkfs.fat` makes it) or the first FAT16 or FAT32 partition of an
MBR. A FAT16 root folder holds a fixed number of entries (512 as `mkfs.fat`
makes it); put more files in a folder.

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
| `ps2keyboard.ts` | Keyboard |
| `sdcard.ts` | SD card, SPI mode |
| `fat.ts` | FAT16 and FAT32 files on the card image (the SD card tab) |
| `symbols.ts` | Reads ld65 `.dbg` files: names and source lines for the debugger |
| `../renderer/dap.ts` | The VS Code debugger (Debug Adapter Protocol); `emulator/vscode-extension` connects VS Code to it |
| `picovga.ts`, `picoFonts.ts` | Text console |
| `videochip.ts` | Graphics card video chip |
| `config.ts` | `machine.json` |
| `disasm.ts` | Disassembler |
