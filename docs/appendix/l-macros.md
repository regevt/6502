# L. Macros and symbols

The graphics examples in this manual use the macros and names defined in
[`docs/graphics-card/examples/video.inc`](../graphics-card/examples/video.inc).
They are ca65 assembler definitions, not 6502 instructions: a macro is
replaced by the code or data shown below when the program is assembled.

```asm
.setcpu "65C02"
.include "video.inc"
```

Assemble with `-I docs/graphics-card/examples`, or copy `video.inc` next to
the program.

## Code macros

These macros expand to instructions. All of them change A and the N and Z
flags; X and Y are kept. Arguments are constants.

### VADDR

```asm
        VADDR addr
```

Sets the video address to the 17-bit constant *addr*: writes its bank,
high and low bytes to `VID_ADDR` (`$8801`).

```asm
        lda #^(addr)            ; bank
        sta VID_ADDR
        lda #>(addr)            ; high
        sta VID_ADDR
        lda #<(addr)            ; low
        sta VID_ADDR
```

15 bytes, 18 cycles. Example: `VADDR PAL + 5 * 2` (palette entry 5).

### VPUT

```asm
        VPUT value
```

Writes the constant byte *value* to `VID_DATA` (`$8802`), which stores it
at the video address and moves the address on by 1.

```asm
        lda #(value)
        sta VID_DATA
```

5 bytes, 6 cycles. Example: `VPUT LAYER_ON | LAYER_TILE4 | MAP_W64`.

### VPUT16

```asm
        VPUT16 value
```

Writes the 16-bit constant *value*, low byte first: two `VPUT`s.

```asm
        lda #<(value)
        sta VID_DATA
        lda #>(value)
        sta VID_DATA
```

10 bytes, 12 cycles. Example: `VPUT16 300` (a sprite X position).

### SETPAL

```asm
        SETPAL index, rgb
```

Sets palette entry *index* (0–255) to the colour *rgb* (`$0RGB`): a
`VADDR` to `PAL + index × 2`, then a `VPUT16`.

25 bytes, 30 cycles. Example: `SETPAL 1, $0F80` (entry 1 = orange).

## Data macros

These macros expand to `.byte` data. Use them in tables, not in code.

### RGB

```asm
        RGB rgb
```

Two bytes of palette data for the colour *rgb* (`$0RGB`), low byte first:
`.byte <(rgb), >(rgb)`. Example: `RGB $0FFF` gives `$FF, $0F`.

### COPPER

```asm
        COPPER line, offset, value
```

One 4-byte [copper](../graphics-card/08-copper.md) entry:
`.byte line, <(offset), >(offset), value`. The card writes *value* to
`$1F000 + offset` before drawing *line*. Use the `COP_` names below for
the offset. Example: `COPPER 120, COP_PAL + 0 * 2, $0F`.

### ROW8

```asm
        ROW8 p0, p1, p2, p3, p4, p5, p6, p7
```

One 8-pixel row of a 4bpp tile or sprite pattern: the pixel values 0–15,
left first, packed into 4 bytes with the left pixel in the low nibble:
`.byte (p1 << 4) | p0, (p3 << 4) | p2, (p5 << 4) | p4, (p7 << 4) | p6`.
Example: `ROW8 1,2,0,0,3,3,0,15` gives `$21, $00, $33, $F0`.

## Symbols

### Ports

| Name | Value | Register |
| --- | --- | --- |
| `VID_CONSOLE` | `$8800` | Text console |
| `VID_ADDR` | `$8801` | Video address |
| `VID_DATA` | `$8802` | Video data |
| `VID_ACK` | `$8803` | Interrupt acknowledge |

### Video memory

| Name | Value | Area |
| --- | --- | --- |
| `VRAM` | `$00000` | Video RAM, 124 KB |
| `PAL` | `$1F000` | Palette |
| `SPR` | `$1F200` | Sprite table |
| `CTRL` | `$1F400` | Control registers |

### Control registers

| Name | Value |
| --- | --- |
| `REG_MODE` | `$1F400` |
| `REG_BACKDROP` | `$1F401` |
| `REG_IRQ_ENABLE` | `$1F402` |
| `REG_RASTER_LINE` | `$1F403` |
| `REG_COPPER_CTRL` | `$1F404` |
| `REG_COPPER_ADDR` | `$1F405` |
| `REG_SPRITE_CTRL` | `$1F408` |
| `LAYER0` | `$1F410` |
| `LAYER1` | `$1F420` |

### Layer registers

Offsets from `LAYER0` or `LAYER1`:

| Name | Value | | Name | Value |
| --- | --- | --- | --- | --- |
| `L_CONFIG` | 0 | | `L_HSCROLL` | 7 |
| `L_MAP_ADDR` | 1 | | `L_VSCROLL` | 9 |
| `L_TILE_ADDR` | 4 | | `L_BITMAP_BANK` | 11 |

`CONFIG` values, combined with `|`:

| Name | Value | | Name | Value | | Name | Value |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `LAYER_ON` | `$01` | | `MAP_W32` | `$00` | | `MAP_H32` | `$00` |
| `LAYER_TILE4` | `$00` | | `MAP_W64` | `$10` | | `MAP_H64` | `$40` |
| `LAYER_TILE8` | `$02` | | `MAP_W128` | `$20` | | `MAP_H128` | `$80` |
| `LAYER_BITMAP8` | `$04` | | `MAP_W256` | `$30` | | `MAP_H256` | `$C0` |
| `LAYER_BITMAP4` | `$06` | | | | | | |

### Sprites

Offsets in a sprite's 8-byte entry (sprite *n* at `SPR + n × 8`):

| Name | Value | | Name | Value |
| --- | --- | --- | --- | --- |
| `S_X` | 0 | | `S_ATTR` | 6 |
| `S_Y` | 2 | | `S_OPTS` | 7 |
| `S_PATTERN` | 4 | | | |

`ATTR` values, combined with `|`: one width, one height, any flips, one
depth.

| Name | Value | | Name | Value | | Name | Value |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `SPR_W8` | `$00` | | `SPR_H8` | `$00` | | `SPR_OFF` | `$00` |
| `SPR_W16` | `$01` | | `SPR_H16` | `$04` | | `SPR_BEHIND` | `$40` |
| `SPR_W32` | `$02` | | `SPR_H32` | `$08` | | `SPR_MIDDLE` | `$80` |
| `SPR_W64` | `$03` | | `SPR_H64` | `$0C` | | `SPR_FRONT` | `$C0` |
| `SPR_HFLIP` | `$10` | | `SPR_VFLIP` | `$20` | | | |

### Interrupts

| Name | Value |
| --- | --- |
| `IRQ_VBLANK` | `$01` |
| `IRQ_RASTER` | `$02` |

### Copper

Offsets for `COPPER`, from `$1F000`:

| Name | Value | Target |
| --- | --- | --- |
| `COP_PAL` | `$000` | Palette: add entry × 2 |
| `COP_SPR` | `$200` | Sprite table: add sprite × 8 |
| `COP_CTRL` | `$400` | Control registers: add the register offset (`$10` + `L_HSCROLL` is layer 0's `HSCROLL`) |
| `COP_END` | 255 | Line number that ends the list |

## Macros in the programs

The programs in `6502/programs/` do not include `video.inc`; they define
their own copies, and the two must not be included in one file.

| Program | Macros |
| --- | --- |
| `video_test.s`, `video_steps.s` | `VADDR`, `VPUT`, `ROW8`, `RGB` (as above); `SRC table, length`: loads `ptr` and `cnt` with a table's address and length, for the `vcopy` routine |
| `irq_test.s` | `VADDR`, `VPUT` |
