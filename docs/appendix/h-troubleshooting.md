# H. Troubleshooting

## Test programs

Both load at `$0400` and run under the monitor.

### video_steps

[`6502/programs/video_steps.s`](../../6502/programs/video_steps.s) tests
the graphics card one feature at a time. It starts with a list of steps;
each key (keyboard or serial) moves to the next.

| Step | Correct picture | Bytes to `ADDR` / `DATA` |
| --- | --- | --- |
| 1. Bitmap | 20 straight vertical colour bands | 21 / 76,856 |
| 2. Text | The character set, then three lines in yellow, cyan and white | 48 / 7,563 |
| 3. Tiles | Dark blue sky, five grey pillars, grass, a red brick wall | 24 / 4,409 |
| 4. Copper | Blue at the top through purple and pink, orange from the middle down | 21 / 1,271 |
| 5. Sprites | 16 balls in a 4×4 grid: red, green, blue and yellow columns | 21 / 270 |
| 6. All | Everything together, the balls moving; the next key returns to the list | |

| Fault | Means |
| --- | --- |
| Band edges step sideways or slant (step 1) | Bytes lost or added |
| Marks on letters (step 2) | Font bytes misplaced |
| Bricks the wrong colour (step 3) | Palette bytes misplaced |
| Plain blue (step 4) | Copper list damaged |

Returning to the list restores the console colours.

### irq_test

[`6502/programs/irq_test.s`](../../6502/programs/irq_test.s) tests the
card's interrupts with a handler in `irq_vector`, alongside the keyboard:

| Correct behaviour | Tests |
| --- | --- |
| The lower half of the screen is green, with a steady edge | Raster interrupt at line 120, vblank interrupt |
| A count printed every second | 60 vertical blanks a second |
| Keys echoed in brackets | Keyboard through the ROM handler, serial input |
| Esc returns to the monitor | Reset restores the vector and the colours |

If the count never starts, see [The program hangs at WAI](#the-program-hangs-at-wai).

## Computer

### No beep, no prompt

- ROM pin 1 is not connected to the ROM switch (GAL pin 18) or SW2, or the
  EEPROM is not programmed.
- No 5 V: check the supply (7–12 V) and SW1.

### `basic` starts the shell again

- Check GAL pin 2 (/IO7) and pin 4 (/RAMWE, printed /RW2), and that pin 18 goes to ROM pin 1.
- SW2 must be disconnected from ROM pin 1.

### Serial: nothing, or junk

- Line settings: 19,200 baud, 8N1, no flow control.
- TX and RX crossed, ground connected, adapter at 5 V TTL (not RS-232).
- Junk with the board off is noise on an unconnected wire.

### Characters lost when sending a file

- No delay between characters: set 2 ms.
- LF line ends: the monitor needs CR.

### The keyboard does nothing, or types wrong characters

- Use the serial terminal, and test the keyboard with `kbtest`
  ([Testing it](../computer/09-keyboard.md#testing-it)).
- The clock must be on J4 pin 3 (CA1) and the data on pin 12 (PA7), each with
  a 4.7 kΩ resistor to +5 V.
- An older ROM needs the older keyboard adapter: program the new one.

### A program hangs as soon as it enables an interrupt

- The ROM's handler only knows the keyboard, and never clears the other
  source. Install a handler
  ([Your own interrupt handler](../computer/05-monitor.md#your-own-interrupt-handler)),
  or use `SEI` and poll.

## Graphics card

### Nothing changes when writing

- The address: all three bytes, bank, high, low, in that order ([`VADDR`](l-macros.md#vaddr)).
- `MODE` is 0: layer and sprite changes do not show in console mode.
- The layer is off (`CONFIG` bit 0), or sprites are off (`SPRITE_CTRL`
  bit 0, or depth 0).
- Emulator: `"videoChip": true` is missing; the writes appear as console
  text.

### One solid colour

- Both layers off or transparent: only the backdrop shows.
- The palette entries used are all the same colour. For 4bpp tiles, check
  the bank in the map entries.

### Garbled or shifted picture

| Picture | Cause |
| --- | --- |
| Pixel pairs swapped | Nibble order: the low nibble is the left pixel |
| Sheared | Map width in `CONFIG` differs from the width the map was written for |
| Stripes | 8bpp tiles are 64 bytes; type or size mismatch |
| Sprite in four pieces | Pattern stored as 8×8 blocks instead of rows |
| Values wrong | Byte order: video memory is low byte first; only `ADDR` is high first |

### Wrong colours

- Palette byte order: first `G<<4 | B`, then `R`. `$0F00` is `$00, $0F`.
- Console colours changed after a program: it wrote entries 0–15. Reset
  restores them.
- Entry 0 of a bank never shows in 4bpp graphics.

### A sprite does not show

- Depth is 0.
- It is behind a layer that is not transparent there.
- It is off screen: high byte of `X` or `Y` not written.
- More than 32 sprites share its lines and its number is high.
- `PATTERN` holds the address, not the address ÷ 32.

### Sprites flicker or tear

- They are moved while the screen is drawn: write them right after the
  vertical blank.
- More than 32 on a line.

### The program hangs at WAI

No interrupt arrives:

- `IRQ_ENABLE` is 0, or the `VADDR` before it is wrong.
- Emulator: `"videoChip": true` is missing.
- The IRQ wire (GPIO 26 → level shifter channel 12 → J1 pin 38) is not
  connected.
- The J3 3–4 link is a jumper, not a diode.

### The program runs without waiting

- The interrupt is not acknowledged: write its bit to `$8803` after each
  `WAI`.
- The VIA or ACIA is interrupting: disable VIA interrupts.

### The computer hangs when the graphics card is not connected

- Nothing keeps /IRQ high. Connect a resistor of 3.3 kΩ or 4.7 kΩ from J1
  pin 38 to +5 V ([The IRQ line](../computer/04-cpu.md#the-irq-line)).

### The computer hangs when the card's interrupt is enabled

- Interrupts are enabled and `irq_vector` still points at the ROM's
  keyboard handler. Install a handler, or use `SEI` + `WAI`.
- The handler does not clear the card's bit, or clears the wrong one.

### Copper effects missing or misplaced

- `COPPER_CTRL` is 0 or `COPPER_ADDR` is wrong.
- The list is not sorted, or has no 255 at the end.
- The offset must be relative to `$1F000`: palette entry 5 is `$00A`,
  layer 0's `HSCROLL` is `$417`.
- Changes persist into the next frame: reset them at line 0.
- The CPU writes the same register.

### No picture

- Power the card alone, with a screen: it shows a blue screen.
- VGA: HSYNC on GPIO 20, VSYNC on GPIO 21, ground to the VGA socket.
- The output jumper (GPIO 22) must be off for VGA; with it on, a VGA
  monitor reports the signal out of range.
- Shapes right but colours wrong: two colour wires swapped.
- Picture dim: the VGA board's 75 Ω resistors are fitted.

### TV: no picture, rolling, or black and white

- The jumper must be on, and the card switched off and on after setting it.
- Rolling: check GPIO 20 → 470 Ω → SCART pin 20 and the grounds (17, 18,
  21); try 330 Ω.
- Black and white: SCART pin 16 needs 1–3 V; some TVs need RGB selected in
  a menu.
- TV stays on its tuner: select AV, or drive SCART pin 8.

### Console text works, video chip writes do not

- A0 and A1 do not reach GPIO 9 and 10: every write goes to the console,
  and junk characters appear.
- A0 and A1 swapped (J1 pins 3 and 5).

### Random wrong bytes

Run [video_steps](#video_steps). Causes: one ground wire for the whole
bundle, no decoupling capacitors, A0 and A1 next to the data lines, long
strobe wire near PHI2 ([Bus quality](e-graphics-card-hardware.md#bus-quality)).
