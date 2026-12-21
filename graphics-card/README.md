# graphics-card: the 6502 computer's graphics card

Firmware for a full-size Raspberry Pi Pico 2 on the 6502's data bus at
`$8800–$8803`: the JJ6502 text console on `$8800`, plus tile layers, 64
sprites, a 4096-colour palette and a copper on `$8801–$8803`.

- **Output:** VGA 640×480 at 60 Hz (the default, no jumper), or a TV through
  SCART RGB (240 lines at 50 Hz) with a jumper from GPIO 22 to ground, read
  at power-on.
- **Colour:** 9 pins, 3-3-3 (512 colours), through a Waveshare VGA PS2 Board
  (its resistor ladders; remove its three 75 Ω resistors to ground, or the
  picture is half as bright).
- **Manual:** `../docs/site/index.html` (build it with `make docs` at the top
  of the repository), part II "The graphics card". Wiring: appendix E,
  Graphics card hardware.

Running on the real card over VGA (SCART not tried yet). The emulator in
`../emulator` shows what it should look like (`"output"` and `"rgb333"` in
`machine.json`). The built firmware is still called `pico6502.uf2`.

## Wiring

| GPIO | Signal |
| --- | --- |
| 0–7 | D0–D7 in (level shifted) |
| 8 | write strobe / data ready in (level shifted) |
| 9, 10 | A0, A1 in (level shifted) |
| 11–13 | blue B0–B2, to the board's header pins 20, 18, 16 (`VGA_B0–2`) |
| 14–16 | green G0–G2, to header pins 13, 14, 11 (`VGA_G0–2`) |
| 17–19 | red R0–R2, to header pins 19, 17, 15 (`VGA_R0–2`) |
| 20 | VGA HSYNC (header pin 7), or composite sync to SCART pin 20 (through 470 Ω) |
| 21 | VGA VSYNC (header pin 8) |
| 22 | jumper: open = VGA, to GND = 50 Hz TV |
| 26 | IRQ out, low = interrupt, through the 12th BSS138 level-shifter channel to the 6502's /IRQ (the pin is released, not driven high, when idle) |
| 27, 28 | free |

Bit 0 of each colour is the board's smallest step (2 kΩ; bit 2 is 500 Ω),
checked against its schematic. Board ground: header pin 3 or 4. A 60 Hz TV picture is in the code but has no jumper: set
`TV_60HZ` to 1 in `vga_core.h`.

## Building

With the Raspberry Pi Pico extension for VS Code, open the folder and build.
Or by hand:

```bash
cmake -S . -B build -G "Unix Makefiles" -DPICO_SDK_PATH=$HOME/pico-sdk -DPICO_BOARD=pico2
cmake --build build -j8
```

Then hold BOOTSEL, plug the Pico in by USB and copy `build/pico6502.uf2` to
the `RP2350` drive.

## Files

| File | What |
| --- | --- |
| `main.c` | start-up: reads the jumpers, starts the video on core 1, runs the console on core 0 |
| `vga_core.c`, `vga_core.h` | wiring, line timing for VGA and TV, the 6502 bus input, the console framebuffer |
| `videochip.c`, `videochip.h` | the graphics: layers, sprites, palette, copper (plain C, also built on the PC for checking) |
| `vga_graphics.c`, `escape_seq.c`, `vga_fonts.c` | the JJ6502 console: drawing, escape codes, fonts |
| `hsync.pio`, `vsync.pio` | VGA sync |
| `tvsync.pio` | TV composite sync |
| `scanline.pio` | pixels out (16 bits each, 9 pins driven) |
| `memin.pio` | 6502 writes in |

The previous version of this firmware (the 16-colour RGBI console) is kept
outside the repository, in `pico6502-backup-2026-12-20`.

The firmware comes from Jim Jagielski's JJ6502 console (MIT licence, see
`LICENSE` and `NOTICE`).
