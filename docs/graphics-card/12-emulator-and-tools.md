# 12. Emulator and tools

[← Recipes](11-recipes.md) · [Contents](README.md) · [Next: Reference card →](13-reference.md)

Everything in this manual can be tried in the emulator before the card
exists. The emulator draws the picture line by line as the 6502 runs, so
timing effects (the copper, mid-frame changes, raster interrupts) look as they
will on the card.

## Assembling a program

Programs load at `$0400` and use [`6502/programs/program.cfg`](../../6502/programs/program.cfg).

### In the `programs` folder

`make` in `6502/programs/` assembles every `.s` file there into a `.bin` (linked
with the ROM's symbols, so you can call ROM routines):

```bash
make -C 6502/programs
```

To use [`video.inc`](examples/video.inc) from there, either copy it into
`6502/programs/` or include it by path:

```asm
.include "../docs/graphics-card/examples/video.inc"
```

(`video_test.s` defines its own names and doesn't use `video.inc`. Don't
include both in one file: the names clash.)

### Anywhere else

```bash
ca65 --cpu 65C02 -I docs/graphics-card/examples myprog.s -o myprog.o
```

```bash
ld65 -C programs/program.cfg -o myprog.bin myprog.o
```

ld65's warning that the `VECTORS` segment doesn't exist is normal for
programs: only the ROM has vectors.

## Turning the chip on in the emulator

The video chip is on when `emulator/machine.json` has `"videoChip": true` in
its `vga` section (it is, at the moment). Without it, the emulator has only
the plain console, and writes to `$8801–$8803` go to the console as text.

Two more settings there match the card's jumpers and colour pins:

| Setting | Values | Does |
| --- | --- | --- |
| `"output"` | `"vga"` (default), `"tv50"` | the picture's timing: VGA 60 Hz, or a TV at 50 Hz, the card's jumper ([TV timing](09-interrupts-and-timing.md#tv-timing)). Changes how many cycles a frame has, so try a game in the mode you'll use. (`"tv60"` matches firmware built with `TV_60HZ`.) |
| `"rgb333"` | `true` (default), `false` | show colours rounded to the card's 3-3-3 output, as the screen will show them; `false` shows the full 4096-colour palette values |

```json
"vga": { "region": "display", "videoChip": true, "output": "tv50", ... }
```

## Running a program in the app

```bash
make emu
```

builds the ROM and starts the app (or `cd emulator && npm start`). Then:

1. **Load binary…**, pick the `.bin`, address `0400`, tick "set PC" and
   "run".
2. The screen shows mode 1 as soon as the program sets `MODE` to 1.
3. **Reset** puts the card back to its power-on state (console mode, default
   palette, video memory cleared), like the real card's reset.

While paused, the screen shows the whole picture drawn from the current state
of video memory, so you can single-step a program and watch each write take
effect. (While running, the picture is drawn line by line in time with the
6502.)

### Debugging tips

- The **Debugger tab** shows the 6502's memory, not video memory. Keep
  copies of important values (scroll, sprite positions) in 6502 RAM: you
  can see them there, and you'll need them anyway because the card is
  write-only.
- Set a breakpoint on `wait_frame` and step through one frame's writes.
- A wrong `VADDR` is the most common bug: the data lands somewhere else and
  nothing seems to happen. See [Limits and troubleshooting](14-limits-and-troubleshooting.md).

## Screenshots without the app

```bash
cd emulator && npm run shot -- ../myprog.bin /tmp/myprog.png 1 5 10
```

runs the program from `$0400` with no window and saves a screenshot after 1,
5 and 10 seconds of 6502 time (`VIDEO_OUTPUT=tv50 npm run shot -- …` for the
TV timing), as `/tmp/myprog-1s.png`, `/tmp/myprog-5s.png`
and `/tmp/myprog-10s.png`. It's much faster than real time, and handy for
checking a change or making pictures for documentation (the pictures in this
manual were made this way).

## `video_steps`: one feature at a time

[`6502/programs/video_steps.s`](../../6502/programs/video_steps.s) tests a real card one
feature at a time. Load it at `$0400` and run it like any program. It starts
with a list of the steps in console mode; each key press (keyboard or serial)
moves to the next one, and each screen stays still until then:

| Step | What you should see | Bytes the card receives (address / data) |
| --- | --- | --- |
| 1. Bitmap | 20 straight vertical colour bands, top to bottom | 21 / 76,856 |
| 2. Text | every character, then three sentences in yellow, cyan and white | 48 / 7,563 |
| 3. Tiles | dark blue sky, five grey pillars, grass, a red brick wall | 24 / 4,409 |
| 4. Copper | blue at the top through purple and pink, orange from the middle down | 21 / 1,271 |
| 5. Sprites | 16 balls in a 4×4 grid: red, green, blue and yellow columns | 21 / 270 |
| 6. Everything | all of it together, the balls moving; the next key goes back to the list | |

Every screen is built so that a single byte in the wrong place shows. In
step 1 every row is the same, so a lost or extra byte makes every band edge
below it step sideways (and many of them slant the bands). A broken font
byte marks a letter in step 2, one wrong byte in the copper list leaves step
4 plain blue, and a wrong palette byte in step 3 turns the bricks another
colour.

The byte counts come from running it in the emulator. They are what to
compare against if you add a counter to the firmware's bus input while
chasing a wiring problem (see
[When the card samples the bus](01-hardware.md#when-the-card-samples-the-bus)).

When it goes back to the list it writes the console's 16 colours back, which
step 1 changed.

## `irq_test`: the card's interrupts

[`6502/programs/irq_test.s`](../../6502/programs/irq_test.s) checks that the card's
interrupts reach the 6502 and that a real handler (interrupts on, through the
boot monitor's `irq_vector`) works alongside the keyboard. Load it at
`$0400` and run it in the boot monitor:

- the bottom half of the screen turns green: a raster interrupt at logical
  line 120 changes palette entry 4 (the console's blue), and the vertical
  blank changes it back. The line should be steady, with no flicker;
- every second (60 vertical blanks) it prints the count, which should keep
  time with a clock;
- keys from the keyboard (through the ROM's handler) and from the serial
  port are echoed in brackets;
- Escape goes back to the monitor through the reset vector, which turns the
  card's interrupts off and restores the colours and the vector.

If the count never starts, the card's interrupt isn't reaching the CPU: see
[The program hangs at `WAI`](14-limits-and-troubleshooting.md#the-program-hangs-at-wai),
which lists the same causes. In the emulator the line lands two VGA lines
below the middle (240), the time the handler takes to write the colour.

## The firmware check

The Pico firmware's chip code (`graphics-card/videochip.c`) is plain C. A check on the PC runs a program in the emulator, records every
write the chip receives, replays them through the C code and compares the
frames pixel by pixel:

```bash
make -C ~/Documents/projects/pico-video-chip/host check EMU=$PWD/emulator PROGRAM=$PWD/6502/programs/video_test.bin FW=$PWD/graphics-card
```

(Run it from the top of this repository; the three settings point the check
at its emulator, test program and firmware.)

It needs node (the emulator side). Today it runs `6502/programs/video_test.bin`
and compares 8 frames; all are identical. It compares VGA frames in full
12-bit colour; the 3-3-3 rounding is checked separately (the emulator's and
the firmware's agree on all 4096 colours). The check lives in the older
`pico-video-chip` folder, outside this repository, and builds the firmware
that `FW=` names. It doesn't cover everything: 8bpp
tiles, 4bpp bitmaps, vertical flips, 8bpp sprites and the raster interrupt
are not in the test program yet.

To check your own program, give it to the same check (with the times, in
seconds, of the frames to compare). `clean` first throws away the old trace:

```bash
make -C ~/Documents/projects/pico-video-chip/host clean check EMU=$PWD/emulator FW=$PWD/graphics-card PROGRAM=$PWD/myprog.bin TIMES="2 5"
```

node must be on your `PATH` (with nvm: `nvm use` first).

## Building and flashing the firmware

The firmware is in `graphics-card/`. It needs the Pico SDK
(in `~/pico-sdk`), CMake and the ARM compiler (`arm-none-eabi-gcc`), or the
Raspberry Pi Pico extension for VS Code, which the folder is set up for:

```bash
cd graphics-card
```

```bash
cmake -S . -B build -G "Unix Makefiles" -DPICO_SDK_PATH=$HOME/pico-sdk -DPICO_BOARD=pico2
```

```bash
cmake --build build -j8
```

The result is `build/pico6502.uf2`. To flash it:

1. Unplug the Pico 2 (and power the 6502 board off, or take the Pico off it).
2. Hold the **BOOTSEL** button and plug the Pico into the computer by USB.
3. A drive called `RP2350` appears. Copy the `.uf2` file onto it.
4. The Pico restarts with the new firmware by itself.

> As of this writing the firmware has only been built, never run on a Pico.
> The first time, test it on its own with just a screen (no 6502): it should
> show the JJ6502 start screen, on VGA with no jumpers, or on a TV with the
> TV jumper. Then connect the bus.

## The documents behind this manual

| File | What |
| --- | --- |
| [`docs/video-chip.md`](../video-chip.md) | The short specification |
| `emulator/src/emu/videochip.ts` | The emulator's chip: the reference for how it behaves |
| `graphics-card/videochip.c` | The firmware's chip: same behaviour, in C |
| `graphics-card/vga_core.c` | Wiring, line timing for VGA and TV, the bus input |
| `graphics-card/tvsync.pio` | The TV sync signal |
| `pico-video-chip/FIRMWARE_PLAN.md` | How the firmware was put together (from JJ6502) |
