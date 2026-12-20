# 2. Registers and video memory

[← Hardware](01-hardware.md) · [Contents](README.md) · [Next: Display modes and layers →](03-modes-and-layers.md)

## The four 6502 registers

| Address | Name | What a write does |
| --- | --- | --- |
| `$8800` | `CONSOLE` | Sends one byte to the text console (ASCII and escape codes), exactly as the JJ6502 card always did |
| `$8801` | `ADDR` | Shifts one byte into the 17-bit **video address** |
| `$8802` | `DATA` | Stores the byte at the video address, then adds 1 to the address |
| `$8803` | `IRQ_ACK` | Clears the pending interrupt bits that are 1 in the byte |

The registers repeat through `$8BFF` (only A0 and A1 are decoded), and they
are **write-only**: reading `$8800–$8BFF` gives `$FF` in the emulator and
whatever is floating on the bus on real hardware. Don't rely on it.

### Setting the video address

The video address is 17 bits (0–`$1FFFF`, 128 KB). Each write to `ADDR`
shifts the old address left by 8 bits and adds the new byte at the bottom,
keeping only 17 bits:

```
addr = (addr << 8 | value) AND $1FFFF
```

So you always write **three bytes: bank (0 or 1), high, low**:

```asm
        lda #$01        ; bank
        sta $8801
        lda #$F2        ; high
        sta $8801
        lda #$08        ; low
        sta $8801       ; address is now $1F208
```

In ca65 the three parts of a constant are `^addr`, `>addr` and `<addr`; the
`VADDR` macro in [`video.inc`](examples/video.inc) writes them for you.

Because the address is a shift register, writing only two bytes (high, low)
doesn't leave the bank alone: the new bank becomes bit 0 of the **old low
byte**. That kind of bug only shows when the old address happened to be odd.
**Always write all three bytes.**

### Writing data

Every write to `DATA` stores one byte and moves on to the next address, so
a block copy is a simple loop:

```asm
        VADDR $04000            ; where to copy to
        ldx #0
@copy:  lda mydata,x
        sta VID_DATA
        inx
        bne @copy               ; 256 bytes
```

At 1.8432 MHz, `lda abs,x / sta abs / inx / bne` is 13 cycles a byte, so the
6502 can write about 140,000 bytes a second, or about 2,360 bytes in one frame
(see [Interrupts and timing](09-interrupts-and-timing.md) for the frame
budget). The address wraps from `$1FFFF` to `$00000`.

There is no way to read video memory back. Keep a copy in 6502 RAM of
anything you need to know (sprite positions, scroll values, palette colours
you're fading).

## The video address space

```
$00000 ┌───────────────────────────────┐
       │                               │
       │  Video RAM (120 KB)           │  tiles, maps, bitmaps, sprite
       │  free for your own layout     │  patterns, copper lists
       │                               │
$1F000 ├───────────────────────────────┤
       │  Palette   256 × 2 bytes      │
$1F200 ├───────────────────────────────┤
       │  Sprites    64 × 8 bytes      │
$1F400 ├───────────────────────────────┤
       │  Control registers (64 bytes) │
$1F440 ├───────────────────────────────┤
       │  (unused)                     │
$1FFFF └───────────────────────────────┘
```

Everything here is plain memory. The palette, the sprite table and the
control registers are not special latches: the chip reads them while it
draws each line. So:

- a write takes effect on the **next line drawn**, not at the next frame;
- the copper can change any of them part-way down the screen
  ([The copper](08-copper.md));
- if you change things while the screen is being drawn, the top and bottom
  of the picture can disagree for one frame ("tearing"). Make changes in
  vertical blank to avoid it ([Interrupts and timing](09-interrupts-and-timing.md)).

### Planning video RAM

There is no fixed layout below `$1F000`; you decide where things go. Some
sizes to plan with:

| Thing | Size |
| --- | --- |
| One 4bpp 8×8 tile | 32 bytes |
| One 8bpp 8×8 tile | 64 bytes |
| 256 4bpp tiles | 8 KB |
| 1024 4bpp tiles (the most a map can use) | 32 KB |
| 32×32 tile map | 2 KB |
| 64×32 or 32×64 tile map | 4 KB |
| 64×64 tile map | 8 KB |
| 128×64 tile map | 16 KB |
| 8bpp bitmap, 320×240 | 75 KB (76,800 bytes) |
| 4bpp bitmap, 320×240 | 37.5 KB (38,400 bytes) |
| 16×16 4bpp sprite pattern | 128 bytes |
| 32×32 4bpp sprite pattern | 512 bytes |
| Copper list | 4 bytes an entry |

Sprite patterns must start on a 32-byte boundary (their address is stored
÷ 32). Everything else can start anywhere, but keeping tiles and maps on
round addresses makes them easier to compute.

The layout that [`6502/programs/video_test.s`](../../6502/programs/video_test.s) uses:

| Address | Contents |
| --- | --- |
| `$00000` | Background tiles (4bpp) |
| `$02000` | Font tiles (4bpp, from the TMS9918 font) |
| `$04000` | Layer 0 map, 64×32 |
| `$05000` | Layer 1 map, 32×32 |
| `$06000` | Ball sprite pattern |
| `$07000` | Copper list |
| `$08000` | 8bpp bitmap (second scene; overlaps nothing the first scene needs at the same time) |

## Control registers

All at `$1F400` + offset. All are 0 at power-on, which means console mode,
everything off.

| Offset | Name | Bits |
| --- | --- | --- |
| `$00` | `MODE` | 0 = console (640×480 text and graphics); 1 = layers and sprites (320×240). Other values act like 0. |
| `$01` | `BACKDROP` | Palette index drawn where nothing else is |
| `$02` | `IRQ_ENABLE` | bit 0 = vertical blank; bit 1 = raster line |
| `$03` | `RASTER_LINE` | Line 0–239 that raises the raster interrupt |
| `$04` | `COPPER_CTRL` | bit 0 = run the copper list each frame |
| `$05–$07` | `COPPER_ADDR` | Copper list address: low, middle, high |
| `$08` | `SPRITE_CTRL` | bit 0 = draw sprites |
| `$09–$0F` | | unused |
| `$10–$1B` | Layer 0 | the back layer |
| `$1C–$1F` | | unused |
| `$20–$2B` | Layer 1 | the front layer |

Note that multi-byte registers here are **little-endian** (low byte first),
unlike the `ADDR` register on the 6502 side, which takes the high byte first.

### Layer registers

Offsets from `$1F410` (layer 0) or `$1F420` (layer 1):

| Offset | Name | Meaning |
| --- | --- | --- |
| +0 | `CONFIG` | bit 0 on; bits 1–2 type; bits 4–5 map width; bits 6–7 map height |
| +1..+3 | `MAP_ADDR` | Tile map address (low, middle, high) |
| +4..+6 | `TILE_ADDR` | Tile graphics address, or the bitmap's address |
| +7..+8 | `HSCROLL` | Horizontal scroll, pixels, 16-bit |
| +9..+10 | `VSCROLL` | Vertical scroll, pixels, 16-bit |
| +11 | `BITMAP_BANK` | 4bpp bitmap palette bank, 0–15 |

`CONFIG` in detail:

| Bits | Values |
| --- | --- |
| 0 | 1 = layer on |
| 1–2 | 0 = 4bpp tiles, 1 = 8bpp tiles, 2 = 8bpp bitmap, 3 = 4bpp bitmap |
| 3 | unused, write 0 |
| 4–5 | map width: 0 = 32, 1 = 64, 2 = 128, 3 = 256 tiles |
| 6–7 | map height: 0 = 32, 1 = 64, 2 = 128, 3 = 256 tiles |

Example: a 4bpp tile layer, 64 tiles wide, 32 high:
`LAYER_ON | LAYER_TILE4 | MAP_W64 | MAP_H32` = `$11`.

The layers are explained in [Display modes and layers](03-modes-and-layers.md),
[Tiles and tile maps](05-tiles-and-maps.md) and [Bitmaps](06-bitmaps.md).

### Writing a group of registers

Because `DATA` auto-increments, consecutive registers can be set in one go.
Setting up all of layer 0:

```asm
        VADDR LAYER0
        VPUT LAYER_ON | LAYER_TILE4 | MAP_W64 | MAP_H32   ; CONFIG
        VPUT $00                ; MAP_ADDR   = $04000
        VPUT $40
        VPUT $00
        VPUT $00                ; TILE_ADDR  = $00000
        VPUT $00
        VPUT $00
        VPUT16 0                ; HSCROLL
        VPUT16 0                ; VSCROLL
```

This writes `CONFIG` first, which is fine while the screen is off or in
console mode. When changing a layer that is already on screen, do it in
vertical blank, or write `CONFIG` with bit 0 clear first and set it again
at the end, so no line is drawn from half-set registers.
