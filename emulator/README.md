# 6502 emulator

An Electron + TypeScript emulator for this computer: a WDC 65C02 with a
configurable memory map, a W65C22 VIA, a W65C51 ACIA, the Pico VGA console
on the data bus at $8800, and a PS/2 keyboard on two VIA pins (or behind an
ATmega328P PS/2-to-ASCII adapter, if configured).

## Install as an app

```bash
make emu.deb             # from the top of the repository
sudo apt install ./emulator/release/6502-emulator_0.1.0_amd64.deb
```

This installs it like Discord or VS Code: into `/opt/6502 Emulator`, with a
"6502 Emulator" entry and icon in the app launcher and a `6502-emulator`
command. The installer adds an AppArmor profile, so Electron's sandbox works on
Ubuntu 24.04 and later without root-owned helpers or `--no-sandbox`. Remove it
with `sudo apt remove 6502-emulator`.

On first launch, choose your `machine.json` (File › Open Machine Config…). The
app remembers the last config it opened. You can also pass one:
`6502-emulator --config ~/path/to/machine.json`, or just the `.json` path.

## Run from source

```bash
make emu                 # from the top of the repository: builds 6502/rom.bin, then starts the app
```

The sub-Makefiles name the Mac tools (`/opt/homebrew/bin/ca65`). On Linux, pass
the system ones: `make CA65=ca65 LD65=ld65 emu` (or `rom.bin`).

or, from `emulator/`:

```bash
npm install              # first time only
npm start                # build and launch, without Chromium's sandbox (see below)
npm run dist             # build release/*.deb
npm run icon             # re-render build/icon.png from build/icon.svg
npm run desktop          # applications-menu shortcut (launch.sh) and dock icon; run it again if this folder moves
npm test                 # VGA console tests, then a headless boot of ../6502/rom.bin
npm run typecheck
```

`npm start` passes `--no-sandbox`: on Ubuntu 24.04 and later Electron's
sandbox needs an AppArmor profile that only the installed package provides, so
a plain `electron .` aborts with a chrome-sandbox error. The installed app
keeps the sandbox.

Pass another machine description with `npm start -- --config path/to/other.json`.
When "Reload ROM when rebuilt" is ticked (Config tab), running `make` in the
project root reloads the ROM and resets the machine.

## Using it

- **VGA screen** (the Pico console): click it, then type. Keys become PS/2
  scancodes, sent bit by bit on the keyboard's clock and data wires to your
  ROM's keyboard IRQ handler. Ctrl+Shift+V types the clipboard as key presses.
- **Serial tab**: everything the ACIA transmits, with 5,000 lines of
  scrollback. Click the console to type into the ACIA receiver; pasting works
  too. **Copy** (or Ctrl+Shift+C) copies the selection, or everything when
  nothing is selected; Ctrl+C goes to the 6502 as `$03`.
- **SD card tab**: the files on the card's FAT16 or FAT32 file system. Add files (or
  drop them on the list), save them out, delete them, make folders. See
  [SD card](#sd-card).
- **Debugger tab**: registers, disassembly at PC, breakpoints, a memory view
  and VIA/ACIA register state. F5 run/pause, F10 step and F11 step over (runs
  a `JSR`'s whole subroutine, stopping after it or at a breakpoint inside) work
  when the screen isn't focused. Click a section heading to fold it; as in VS Code, folded
  sections move to the bottom and the open ones share the height. Full screen
  is Shift+F11. With ld65 debug files (`src/emu/symbols.ts`) it shows
  labels, names in operands (`STZ io_block_id+1`) and source lines
  (`sd_test.s:39`), and breakpoints and the memory address take names
  (`sd_read_single_block`). The ROM's come from `"symbols"` in `machine.json`;
  **Load .dbg…** adds more.
- **Load binary…**: copies a file (such as `6502/programs/sd_test.bin`) into memory
  at an address and reads the `.dbg` file next to it. Optionally sets PC: a
  running machine keeps running, a paused one stays paused at the load address
  until **Run** (to step from the first instruction).
- **Reload**: resets the machine, then loads the last binary again, at the same
  address with the same PC choice, and its fresh symbols. With Set PC it lets
  the ROM boot to the shell's prompt first, then starts the program. Rebuild, then Reload.
- **Type file…** types a text file (such as a BASIC program saved as text) on the keyboard,
  and **Send to serial…** sends it over the ACIA (for example, `waz.txt` into Wozmon: type `mon` in the shell first).
- Drag the side panel's left edge to resize it (double-click it for the default).
- **VS Code**: the emulator is a debugger for VS Code (breakpoints in `.s`
  files, stepping by source line, registers, watch, memory). Install the
  extension with `make vscode-debug` from the top of the repository, then
  press F5 on a program's `.s` file. See [VS Code debugging](#vs-code-debugging).
- The app remembers the ROM bank switch, the folders last used by
  **Load binary…** and **Send to serial…**, the side panel width and the folded
  Debugger sections (in its `settings.json`).

## VS Code debugging

The adapter (`src/renderer/dap.ts`) runs in the renderer, next to the machine,
and speaks the Debug Adapter Protocol. The main process listens on TCP port
6502 (127.0.0.1; `--dap-port N` for another, `0` for none) and passes the
messages through. One debugger at a time: a new connection replaces the old.

`vscode-extension/` is the VS Code side, plain JavaScript with no build step:
it registers the debug type `6502emu`, connects VS Code to the port, and can
start the emulator (`"emulator"` in `launch.json`). `${command:6502emu.program}`
is the `.bin` of the `.s` file edited last. `memory.js` and `memory.html` are the
Memory panel in the Run and Debug side bar. `make vscode-debug` links the folder
into `~/.vscode/extensions`; reload the VS Code window after changing it.

| Launch option | Meaning |
| --- | --- |
| `program` | The binary; its `.dbg` is read from beside it |
| `address` | Where to load and start it (`$0400`) |
| `stopOnEntry` | Pause at the first instruction |
| `start` | `false`: load only, run it from the monitor yourself |
| `port`, `host` | Where the emulator listens |
| `emulator` | Shell command that starts the emulator when nothing listens on the port |

`launch` starts the program on a fresh stack with `shell_return` as the return
address, so its `RTS` goes back to the shell.

## machine.json

Numbers can be `49152`, `"0xC000"`, `"$C000"` or `"%11000000"`. Regions are
decoded in order and later regions win where they overlap.

| Region type | Fields |
| --- | --- |
| `ram`  | `init`: `"random"` (power-up garbage, like real SRAM) or a fill byte |
| `rom`  | `file` (relative to the config), `offset` into the file, or `banks` + `bank` for a bank switch, with `bankSelect` for addresses that switch it |
| `via`  | `registerMask` (default `$0F`): partial decoding mirrors the registers |
| `acia` | `registerMask` (default `$03`) |
| `pico` | the Pico console's bus port: every write goes to the console; reads return `fill` (default `$FF`) |
| `null` | `fill`: value every read returns; writes are ignored |

`vga` is the JJ6502 Pico console (https://github.com/jimjag/JJ6502,
`Software/pico-code`), the VGA board this computer uses. On this PCB it sits
on the data bus: `"region": "display"` names the `pico` region at $8800, and
every byte the ROM stores there (`STA VDP_BASE` in `ACIAout` and `ECHO`) goes
to the console. For the older wiring through VIA pins, give `via`, `dataPort`,
`strobePort`, `strobeMask` and `edge` instead of `region`.

`"videoChip": true` adds the graphics card's video chip (see `../docs/graphics-card/`):
A0/A1 pick one of four registers, with the console on $8800 as before, plus
tile layers, sprites, a 4096-colour palette, a copper list and a vertical-blank
interrupt. `6502/programs/video_test.s` shows it off. `npm run shot -- <program.bin>
<out.png> [seconds ...]` runs a program at $0400 without the app and saves
screenshots. `node dist/test/video-trace.js <program.bin> <dir> [seconds ...]`
records what the chip receives, so the Pico firmware (`pico-video-chip/host`)
can check it draws the same frames.

The emulation follows the firmware source rather than a generic terminal:

- a 640×480 bitmap in its 16-colour palette, with 80×30 text in the
  firmware's 8×16 fonts (`font`: 0 Sweet16, the default; 1 ACM; 2 Toshiba;
  3 Sperry; 4 Verite)
- its power-on screen (`bootScreen`): blue, with white text
- its control characters: CR (column 0 only, unless `lf2crlf` also moves
  down; the boot monitor ends lines with CR alone), LF (column kept unless
  `cr2crlf`), BS erases
  and wraps to the previous row, TAB moves 4 columns, 0x11–0x14 move the
  cursor, BEL, autowrap after column 80
- the ANSI subset it supports, and the `ESC[Z…Z` extensions: VRAM copy/set,
  pixel/line/rect/circle/rounded-rect primitives, scrolling, double buffering,
  and 32 sprites and 32 tiles with the firmware's z-order and odd-x behaviour
- the blinking `_` cursor on its own 500 ms timer

**Reset** (and flipping the ROM switch) resets the CPU and also clears the
VGA screen back to its power-on state and empties the serial terminal. Sound (`ESC[Z1`) isn't emulated.
`npm test` includes ports of the firmware's own escape and sprite tests.

The fonts come from the firmware (CC BY-SA 4.0: The Ultimate Oldschool PC Font
Pack by int10h.org, and Sweet16); see `src/emu/picoFonts.ts`.

`keyboard` drives `dataPort` and pulses `interrupt` (`CA1`/`CB1`). On this
PCB that's port A and CA1. If `enablePort`/`enableMask`
are set, the port is only driven while that pin is asserted (this PCB has
none). `mode` picks what arrives:

- `"ps2"` (machine.json): the keyboard's own two wires. The clock goes to
  `interrupt` and the data to the `dataPin` bit of `dataPort` (default bit 0).
  Each scancode byte is 11 bits (start, 8 data, odd parity, stop) at 12.5 kHz,
  one byte every `byteGapMicros`; a bit is valid while the clock is low. The ROM
  does the decoding (`6502/boot/hardware/ps2.s`).
- `"ascii"`: an ATmega328P adapter, for a ROM made for one (rising CB1 edge). It decodes the scancodes
  with its own tables and puts 7-bit ASCII on bits 0–6 (bit 7 low), then
  pulses the strobe once per character. There is no handshake: the byte stays on the pins
  until the next key. Shift, Caps Lock (letters only) and Ctrl (letters become
  $01–$1A, so Ctrl+C is $03) are handled in the adapter. Arrows send $0B up,
  $0A down, $1C left, $0C right. Enter is $0D, Backspace $08, Esc $1B, Tab $09.
  Keys with no table entry (F-keys, keypad, Home…) send nothing. Scancode bytes
  reach the adapter every `byteGapMicros`, like a real PS/2 keyboard.
  `"upperCase": true` makes the adapter send capital letters only, whatever
  Shift and Caps Lock say; a bank name does so only for that ROM (`"low"`: capitals for BASIC, small letters for the shell); Ctrl+letter still sends $01–$1A.
- `"scancode"` (the default when `mode` is left out): raw set-2 bytes (make,
  F0 break, E0 extended). The next byte waits until the CPU clears the
  interrupt flag, then `byteGapMicros`.

Typed and pasted text (Type file…, Ctrl+Shift+V) waits `typeGapMicros`
(default 30 ms) between characters. There is no handshake and
`min_mon.s` keeps a single key, and each key costs the ROM about 6 ms in
`ACIAdelay` (input and echo), so faster typing drops characters, on the real
board too. Keys you press yourself aren't delayed.

`serial` names the ACIA wired to the serial console. In the Serial tab,
**Capitals** (on by default) sends letters typed or pasted there as capitals.

### SD card

`sdcard` puts an SD card on VIA port pins, bit-banged in SPI mode 0, the way
`6502/programs/sd_test` drives it: CLK = PA2, CS = PA3 (active low), MISO/DO = PA4,
MOSI/DI = PA5. `cs`, `clk`, `mosi`, `miso` are the pin masks on `port`.

- `image` is a disk image file (relative to the config). If it doesn't exist,
  the socket is empty. Blocks the 6502 writes are saved back into the file.
- `sdhc: true` (default) uses block addresses and reports CCS=1 in CMD58, as
  `sd_test` expects; `false` makes an SDSC card with byte addresses.
- `initPolls` is how many ACMD41 calls answer "busy" before the card is
  ready (default 1).

The card answers CMD0, CMD8, CMD9 (CSD with the image's size), CMD10, CMD12,
CMD13, CMD16, CMD17, CMD18, CMD24, CMD25, CMD55, CMD58, CMD59 and ACMD41.
R1 comes one byte after the command. CMD0 and CMD8 have their CRC checked (a
wrong one gets the CRC-error bit), and reads or writes before initialisation
are refused. It isn't on the reset line, so **Reset** leaves it initialised.

The toolbar's **Insert…** puts another image in the socket and **Eject**
takes it out (both power-cycle the card). The Debugger tab shows the card's
state and its last commands. To make an image:

```bash
truncate -s 32M emulator/sd.img          # blank card
mkfs.fat -F 32 emulator/sd.img           # or give it a FAT file system
mcopy -i emulator/sd.img myprog.bas ::   # copy files in (mtools)
```

The **SD card** tab (`src/emu/fat.ts`) does the same from inside the
emulator: it reads FAT16 or FAT32 on the whole image or on the first FAT16
or FAT32 partition of an MBR, writes new names as 8.3 names only (no
long-name entries), and saves the changed blocks to the image file at once. A 6502 program that has
the card open isn't told: start it again after changing files.

`npm test` assembles `6502/programs/sd_test` (with stand-ins for the boot-shell
routines it imports, in `src/test/fixtures/sd-stubs.s`) and runs it against
an emulated card. What the emulator can't show: electrical problems such as
pull-ups, level shifting or marginal clock timing.

### Sound chip

`sound` puts an AY-3-8910 on VIA port pins: DA0–DA7 on `dataPort`, BDIR and
BC1 on the `bdir` and `bc1` pins of `controlPort`, BC2 at +5 V. In machine.json
that's PB0–PB7, PA1 and PA6. BDIR and BC1 have pull-down resistors, so the chip
does nothing until the VIA drives them. The chip's clock is `clockHz` and it is
on the reset line. A, B and C are mixed to mono; its own I/O ports have nothing
connected and read `$FF` as inputs. Leave `sound` out for a machine without one.

The sound plays on the computer's speakers, about 0.1 s late; **Volume** is in the
toolbar. The pitch follows the Speed setting, and **Max** is silent. The Debugger
tab lists the registers and what each channel plays. It also counts two things that
fail on the real chip: write pulses longer than 10 µs, and reads while the VIA's data
pins are still outputs.

### High/low ROM switch

The board (based on https://github.com/mike42/6502-computer) has a 32 KB
AT28C256 in a 16 KB window at $C000-$FFFF. Switch SW2 drives the EEPROM's A14
(`ROMSEL`), choosing the low half (`basic.bin`, EhBASIC) or the high half
(`boot.bin`, the shell and the Wozmon-style monitor). `rom.bin` is the two concatenated, so `machine.json` has:

```json
"file": "../6502/rom.bin", "banks": { "low": "$0000", "high": "$4000" }, "bank": "low",
"symbols": { "high": "../6502/boot/boot.dbg" }
```

`banks` maps a name to an offset into the file and `bank` is the power-on
position. `symbols` gives the debugger each bank's ld65 debug file (a single
path works for an unbanked ROM); BASIC has none.

`bankSelect` is the GAL of `6502/gal/romswitch.pld`: when the 6502 writes to one
of these addresses the bank changes at once, without a reset. A reset goes back
to the bank chosen in the toolbar:

```json
"bankSelect": { "high": ["$9800", "$9BFF"], "low": ["$9C00", "$9FFF"] }
```

In the app, the **ROM** selector in the toolbar flips the switch and
resets the CPU, as you would on the board. It stays where you put it when the
ROM is rebuilt or the config reloaded.
