# 14. Limits and troubleshooting

[← Reference card](13-reference.md) · [Contents](README.md)

## Limits

| Thing | Limit |
| --- | --- |
| Resolution | 320×240 (mode 1), 640×480 (console) |
| Colours | 256 palette entries at a time, each one of 4,096, shown as one of the 512 colours the 3-3-3 output can make; more with the copper (up to 256 per line) |
| Layers | 2, plus the backdrop |
| Tiles per map | 1,024 different tiles |
| Map size | 32 to 256 tiles each way |
| Sprites | 64; at most 32 on one line |
| Sprite size | 8 to 64 pixels each way |
| Video memory | 128 KB, of which 120 KB is free for graphics |
| Copper | one change per entry, on line boundaries only |
| Interrupts | vertical blank, one raster line |
| 6502 → card | write only: about 140 KB a second with a copy loop |

### Things the card can't do

- **Read back.** No reading of video memory, the palette, the beam position,
  sprite collisions or which interrupt fired. Keep what you need in 6502 RAM.
- **Rotate or scale** sprites or layers (the GBA's affine modes, the SNES's
  mode 7).
- **Transparency blending**: a pixel is either fully shown or fully
  transparent.
- **Sound.** There is no sound pin on this design; the console's sound
  command does nothing.
- **Composite or S-Video output**: VGA or SCART RGB only. A TV whose SCART
  socket doesn't take RGB needs a VGA-to-composite converter box.
- **All 4,096 colours on screen**: the card outputs 3-3-3 (512 colours),
  so palette entries that round to the same level look the same ([The palette](04-palette.md#what-the-screen-shows)).

## Measured on the real card

- **Drawing speed.** On VGA a logical line has to be drawn, on average, in
  63.6 µs (two VGA lines). The Pico runs at 250 MHz. Measured with
  `video_test`: the tile scene (two tile layers, 16 sprites, copper) takes
  about 55 µs a line on average and 63 µs at most, the bitmap scene about
  51 µs. The card draws two lines ahead (three line buffers), so a slow line
  can borrow time from the fast ones around it. A screen that is slower on
  average than 63.6 µs a line will glitch on its busiest lines (they show
  an older line); fewer or smaller sprites there fix it.
- **Mid-frame 6502 writes** land up to two lines later on VGA than in the
  emulator (one on a TV), because the card draws ahead. The copper is exact
  on both.
- **Bus timing**: see [Hardware](01-hardware.md#when-the-card-samples-the-bus).

## Troubleshooting

### Nothing changes when I write

- **The address is wrong.** Did you write all three bytes of the address
  (bank, high, low) in that order? Two bytes leave a stale bank bit. Did you
  use `^`, `>`, `<` for bank, high and low? (`VADDR` does this for you.)
- **`MODE` is still 0.** Layer and sprite changes don't show in console mode.
- **The layer or sprites are off.** `CONFIG` bit 0 for a layer,
  `SPRITE_CTRL` bit 0 *and* a non-zero depth for a sprite.
- In the emulator: is `"videoChip": true` in `machine.json`? Without it, the
  writes go to the console as characters (look for junk text in mode 0).

### The screen is one solid colour

- Both layers off or all transparent: you're seeing the backdrop. Check
  `CONFIG` and that tiles aren't all pixel value 0.
- The palette entries your graphics use are all the same colour (or black).
  With 4bpp tiles, check the bank in the map entries matches the entries you
  loaded.

### The picture is garbled or shifted

- **Nibble order.** In 4bpp data the low nibble is the left pixel. Pixels in
  pairs swapped left and right is this. Use the `ROW8` macro.
- **Wrong map width.** If `CONFIG` says 64 wide but you wrote the map as 32
  wide, every row starts in the wrong place: the picture looks sheared.
- **Wrong tile size.** 8bpp tiles are 64 bytes; using 32-byte steps (or the
  4bpp type) gives stripes.
- **Sprite patterns as 8×8 blocks.** A 16×16 pattern is 16 rows of 16 pixels,
  not four 8×8 tiles. Data converted for the GBA needs rearranging.
- **Endianness.** Multi-byte values in video memory are low byte first; only
  the `ADDR` register is high byte first.

### Colours are wrong

- **The palette byte order**: the first byte is `G<<4 | B`, the second `R`.
  `$0F00` (red) is written as `$00, $0F`.
- **Bank 0 is the console's colours.** If text in mode 0 changes colour
  after a game, the game changed entries 0–15.
- **Entry 0 of a bank** (16 × bank) never shows in 4bpp graphics: pixel
  value 0 is transparent, so a colour loaded there is wasted. Start each
  bank's colours at its second entry.

### A sprite doesn't show

- Depth bits (`ATTR` bits 6–7) are 0: the sprite is off.
- It's behind a layer: depth 1 or 2 and the layer above isn't transparent
  there.
- It's off screen: X or Y high byte not written (stale), or Y ≥ 240.
- More than 32 sprites on its lines and it has a high number.
- `PATTERN` is the address **÷ 32**, not the address.

### Sprites flicker or tear

- They're being moved while the screen is drawn. Move them right after
  `wait_frame`.
- Too many sprites on one line (the 33rd and later vanish on that line).

### The program hangs at `WAI`

`WAI` waits for /IRQ to go low, so a hang means no interrupt ever comes:

- `IRQ_ENABLE` (`$1F402`) is 0. Check the write really reached it (the
  `VADDR` before it).
- In the emulator, `"videoChip": true` isn't set.
- On real hardware, the interrupt wire isn't connected: GPIO 26 through the
  level shifter's 12th channel to J1 pin 38 (see
  [Hardware](01-hardware.md#the-interrupt-line)).
- On real hardware, the VIA holds /IRQ high. The W65C22S's IRQB is not
  open-drain: replace the J3 jumper on pins 3–4 with a diode (same section).

(A missing acknowledge does the opposite: `WAI` returns at once.)

### The program runs too fast (no frame wait)

- The interrupt wasn't acknowledged: /IRQ stays low and every `WAI` returns
  at once. Write the bit to `$8803` after each `WAI`.
- The VIA or ACIA is interrupting too. Disable VIA interrupts
  (`lda #$7f`, `sta $800E`).

### The 6502 hangs as soon as the card's interrupt is enabled

- Interrupts are on (`CLI`) and the ROM's own IRQ handler is still the one
  in `irq_vector`: it doesn't know the card, so the card's request is never
  cleared. Put your own handler first
  ([Using a real interrupt handler](09-interrupts-and-timing.md#using-a-real-interrupt-handler)),
  or use `SEI` + `WAI`.
- Your handler doesn't clear the card's bit (`IRQ_ACK`), or clears the wrong
  one.
- A boot ROM from before `irq_vector` (`$02FE`) existed: writing the vector
  then changes nothing. Burn the current `rom.bin`.

### Copper effects are in the wrong place or don't happen

- `COPPER_CTRL` is 0, or `COPPER_ADDR` points somewhere else.
- The list isn't sorted by line, or has no 255 at the end (the chip reads
  whatever follows as more entries).
- The offset is from `$1F000`, not the full address: palette entry 5 is
  offset `$00A`, layer 0's `HSCROLL` is `$417`.
- The copper's changes stay for the rest of the frame and into the top of
  the next one: set things back at line 0.
- The 6502 is also writing the same register and overwriting the copper.

### Real hardware: no picture at all

- Check the firmware runs: with only USB power and a monitor, it should show
  the JJ6502 start screen.
- HSYNC on GPIO 20, VSYNC on GPIO 21, ground connected to VGA pins 5–8 and 10.
- The TV jumper (GPIO 22) must be **off** for VGA: with it on, the card sends
  a TV signal, which a VGA monitor reports as out of range.
- Colours wrong (dark where bright, or noisy-looking) but shapes right: two
  colour wires are swapped; check them against the header table in
  [Hardware](01-hardware.md#wiring-the-board).
- Picture right but dim: the board's 75 Ω resistors are still fitted; see
  [Hardware](01-hardware.md#remove-the-75-ohm-resistors).
- The monitor might not like the signal through some converters; try a
  different monitor.

### Real hardware: TV shows nothing, rolls or is black and white

- The TV jumper (GPIO 22 to ground) must be on, and the Pico switched off and
  on after setting it.
- Picture rolls or tears sideways: the TV isn't locking to the sync. Check
  GPIO 20 → 470 Ω → SCART pin 20, and the grounds (pins 17, 18, 21). Try
  330 Ω for a stronger sync signal.
- Black and white, or no colour: the TV isn't in RGB mode. Pin 16 needs 1–3
  V (Pico 3V3 through 100 Ω); some TVs also need RGB chosen in a menu. If
  the TV has no RGB on SCART, it can't show the card.
- Nothing at all and the TV stays on the antenna: it isn't switching to
  SCART. Select AV by hand, or see pin 8 in
  [Hardware](01-hardware.md#scart-tv).

### Real hardware: console text works, but video chip writes don't

- A0 and A1 aren't reaching GPIO 9 and 10. The firmware pulls both pins
  down, so unconnected, every write looks like register 0: junk characters
  on the console when the program runs is the sign.
- The console receives text (the cursor moves) but nothing is drawn: a
  changed firmware that never calls `setTextSize`. The text size starts at
  0, which draws nothing; `main.c` sets it to 1.
- A0 and A1 swapped: register 1 and 2 trade places, so nothing sensible
  happens. They come from J1 pins 3 and 5.

### Real hardware: random wrong bytes

Run [`video_steps`](12-emulator-and-tools.md#video_steps-one-feature-at-a-time)
first: slanted bands in step 1, marks on letters in step 2 or a plain blue
step 4 all mean bytes are going astray on the bus.

- Noise on the bus: one ground wire for the whole bundle, no decoupling
  capacitors, A0/A1 running beside the data lines. See
  [Keeping the bus quiet](01-hardware.md#keeping-the-bus-quiet).
- Old firmware that reads A0/A1 only once: the current firmware reads them
  three times and takes the majority
  ([When the card samples the bus](01-hardware.md#when-the-card-samples-the-bus)).
- Long wires on the breadboard: keep the strobe wire short and away from
  PHI2.

### Real hardware: odd colours in the console after a program

- The program changed palette entries 0–15 and didn't put them back. Press
  reset: both ROMs restore them
  ([The palette](04-palette.md#the-power-on-palette)).
