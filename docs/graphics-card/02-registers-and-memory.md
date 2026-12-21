# 2. Registers and video memory

The CPU reaches the graphics card through four write-only ports at `$8800`.
Everything else (palette, sprites, control registers, graphics) lives in a
separate 128 KB **video address space**, written one byte at a time through
the ports.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`VPUT16`](../appendix/l-macros.md#vput16) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Port registers

| Address | Name | Access | Function |
| --- | --- | --- | --- |
| `$8800` | `CONSOLE` | W | Text console: ASCII and escape codes |
| `$8801` | `ADDR` | W | Video address, shifted in a byte at a time |
| `$8802` | `DATA` | W | Store a byte at the video address, then increment it |
| `$8803` | `IRQ_ACK` | W | Clear pending interrupt bits |

Only A0 and A1 are decoded: the four ports repeat through `$8BFF`.

> **Note:** the ports cannot be read. A read from `$8800–$8BFF` returns `$FF`
> in the emulator and an undefined value on the real machine.

### `$8800` CONSOLE (W)

Each byte goes to the text console: printable ASCII, control codes and escape
sequences. See [The text console](10-console.md). The console is visible only
in mode 0.

### `$8801` ADDR (W)

The video address is 17 bits, `$00000–$1FFFF`. Each write shifts it left by 8
bits and puts the byte in the low 8 bits:

```
ADDR = ((ADDR << 8) OR byte) AND $1FFFF
```

Write three bytes, **bank, high, low**:

```asm
        lda #$01                ; bank
        sta $8801
        lda #$F2                ; high
        sta $8801
        lda #$08                ; low
        sta $8801               ; ADDR = $1F208
```

In ca65 the three bytes of a constant are `^addr`, `>addr` and `<addr`. The
`VADDR` macro in [`video.inc`](examples/video.inc) writes them.

> **Note:** always write all three bytes. After only two writes (high, low)
> the bank is bit 0 of the previous low byte, which goes unnoticed until the
> previous address happens to be odd.

### `$8802` DATA (W)

Stores the byte at `ADDR`, then increments `ADDR`. `ADDR` wraps from
`$1FFFF` to `$00000`.

```asm
        VADDR $04000            ; destination
        ldx #0
@copy:  lda mydata,x
        sta $8802
        inx
        bne @copy               ; 256 bytes
```

The loop above takes 13 cycles a byte: about 140,000 bytes a second, or
2,360 bytes a frame at 60 Hz.

> **Note:** video memory cannot be read back. Keep a copy in 6502 RAM of any
> value you need again (sprite positions, scroll values, colours being faded).

### `$8803` IRQ_ACK (W)

Clears each pending interrupt bit that is 1 in the byte written. Writing
`$FF` clears both; writing 0 has no effect.

| Bit | Interrupt |
| --- | --- |
| 0 | vertical blank |
| 1 | raster line |

See [Interrupts and timing](09-interrupts-and-timing.md).

## Video memory map

| Address | Size | Contents |
| --- | --- | --- |
| `$00000–$1EFFF` | 124 KB | Video RAM: tiles, maps, bitmaps, sprite patterns, copper lists |
| `$1F000–$1F1FF` | 512 bytes | Palette: 256 entries of 2 bytes ([The palette](04-palette.md)) |
| `$1F200–$1F3FF` | 512 bytes | Sprite table: 64 entries of 8 bytes ([Sprites](07-sprites.md)) |
| `$1F400–$1F43F` | 64 bytes | Control registers (below) |
| `$1F440–$1FFFF` | 3 KB | Unused |

Video RAM has no fixed layout: programs place their data anywhere below
`$1F000`, with one rule: sprite patterns start on a 32-byte boundary.

The palette, sprite table and control registers are ordinary memory that the
card reads while it draws each line. A write takes effect on the next line
drawn. Changes made while the picture is being drawn can show on the lower
part of the screen only, for one frame; make them during vertical blank to
avoid this. The [copper](08-copper.md) uses the same property on purpose.

## Control registers

At `$1F400` + offset. All are 0 at power-on: console mode, everything off.
Multi-byte values are little-endian (low byte first), the opposite of `ADDR`.

| Offset | Name | Function |
| --- | --- | --- |
| `$00` | `MODE` | Display mode |
| `$01` | `BACKDROP` | Backdrop colour |
| `$02` | `IRQ_ENABLE` | Interrupt enable |
| `$03` | `RASTER_LINE` | Raster interrupt line |
| `$04` | `COPPER_CTRL` | Copper on/off |
| `$05–$07` | `COPPER_ADDR` | Copper list address |
| `$08` | `SPRITE_CTRL` | Sprites on/off |
| `$09–$0F` | | Unused |
| `$10–$1B` | `LAYER0` | Layer 0 (back) registers |
| `$1C–$1F` | | Unused |
| `$20–$2B` | `LAYER1` | Layer 1 (front) registers |

### `$1F400` MODE

| Value | Mode |
| --- | --- |
| 0 | Console: 640×480 text and graphics |
| 1 | Layers and sprites: 320×240 |
| other | Same as 0 |

See [Display modes and layers](03-modes-and-layers.md).

### `$1F401` BACKDROP

Palette entry (0–255) drawn wherever no layer or sprite has a pixel.

### `$1F402` IRQ_ENABLE

| Bit | Function |
| --- | --- |
| 0 | Vertical blank interrupt: 1 = enabled |
| 1 | Raster interrupt: 1 = enabled |
| 2–7 | Unused, write 0 |

/IRQ is held low while any enabled interrupt is pending. Both events set
their pending bit even when not enabled.

### `$1F403` RASTER_LINE

Logical line (0–239) at whose start the raster interrupt is raised.

### `$1F404` COPPER_CTRL

| Bit | Function |
| --- | --- |
| 0 | 1 = run the copper list every frame |
| 1–7 | Unused, write 0 |

### `$1F405–$1F407` COPPER_ADDR

Address of the copper list: low, middle, high. See [The copper](08-copper.md).

### `$1F408` SPRITE_CTRL

| Bit | Function |
| --- | --- |
| 0 | 1 = draw sprites |
| 1–7 | Unused, write 0 |

## Layer registers

Layer 0 at `$1F410`, layer 1 at `$1F420`, both with this layout:

| Offset | Name | Function |
| --- | --- | --- |
| +0 | `CONFIG` | On/off, layer type, map size |
| +1..+3 | `MAP_ADDR` | Tile map address: low, middle, high |
| +4..+6 | `TILE_ADDR` | Tile graphics address, or bitmap address |
| +7..+8 | `HSCROLL` | Horizontal scroll in pixels, 16-bit |
| +9..+10 | `VSCROLL` | Vertical scroll in pixels, 16-bit |
| +11 | `BITMAP_BANK` | Palette bank of a 4bpp bitmap, 0–15 |

### +0 CONFIG

| Bits | Function |
| --- | --- |
| 0 | 1 = layer on |
| 1–2 | Type: 0 = 4bpp tiles, 1 = 8bpp tiles, 2 = 8bpp bitmap, 3 = 4bpp bitmap |
| 3 | Unused, write 0 |
| 4–5 | Map width: 0 = 32, 1 = 64, 2 = 128, 3 = 256 tiles |
| 6–7 | Map height: 0 = 32, 1 = 64, 2 = 128, 3 = 256 tiles |

Example: a 4bpp tile layer, 64×32 tiles: `LAYER_ON | LAYER_TILE4 | MAP_W64 |
MAP_H32` = `$11`. Bitmap layers ignore the map size and `MAP_ADDR`.

See [Tiles and tile maps](05-tiles-and-maps.md) and [Bitmaps](06-bitmaps.md).

### Setting all of a layer's registers

`DATA` increments, so one `VADDR` sets a whole block of registers:

```asm
        VADDR LAYER0
        VPUT LAYER_ON | LAYER_TILE4 | MAP_W64 | MAP_H32   ; CONFIG
        VPUT $00                ; MAP_ADDR  = $04000
        VPUT $40
        VPUT $00
        VPUT $00                ; TILE_ADDR = $00000
        VPUT $00
        VPUT $00
        VPUT16 0                ; HSCROLL
        VPUT16 0                ; VSCROLL
```

> **Note:** a layer that is on can be drawn from half-written registers. To
> change a visible layer, write during vertical blank, or clear bit 0 of
> `CONFIG` first and set it again last.

## Sizes

| Item | Bytes |
| --- | --- |
| 4bpp tile, 8×8 | 32 |
| 8bpp tile, 8×8 | 64 |
| 256 4bpp tiles | 8,192 |
| 1,024 4bpp tiles (the most a map can address) | 32,768 |
| Tile map, 32×32 | 2,048 |
| Tile map, 64×32 or 32×64 | 4,096 |
| Tile map, 64×64 | 8,192 |
| Tile map, 128×64 | 16,384 |
| 8bpp bitmap, 320×240 | 76,800 |
| 4bpp bitmap, 320×240 | 38,400 |
| Sprite pattern, 16×16 4bpp | 128 |
| Sprite pattern, 32×32 4bpp | 512 |
| Copper entry | 4 |

Example layout, from [`6502/programs/video_test.s`](../../6502/programs/video_test.s):

| Address | Contents |
| --- | --- |
| `$00000` | Background tiles, 4bpp |
| `$02000` | Font tiles, 4bpp |
| `$04000` | Layer 0 map, 64×32 |
| `$05000` | Layer 1 map, 32×32 |
| `$06000` | Ball sprite pattern |
| `$07000` | Copper list |
| `$08000` | 8bpp bitmap (second scene only) |
