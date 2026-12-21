# 1. Overview

The graphics card's specifications, a first program, its state at power-on
and its limits.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`VPUT16`](../appendix/l-macros.md#vput16), [`SETPAL`](../appendix/l-macros.md#setpal) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Specifications

| | |
| --- | --- |
| CPU interface | 4 write-only ports at `$8800–$8803` (I/O slot 2) |
| Video memory | 128 KB, separate from the CPU's; 124 KB free for graphics |
| Mode 0 | Text console: 640×480, 16 colours, 80×30 characters |
| Mode 1 | 320×240: backdrop, 2 layers, 64 sprites |
| Layer types | 4bpp tiles, 8bpp tiles, 8bpp bitmap, 4bpp bitmap |
| Tiles | 8×8 pixels, up to 1,024 per map |
| Tile maps | 32, 64, 128 or 256 tiles in each direction |
| Sprites | 64, 8 to 64 pixels in each direction, 4bpp or 8bpp; 32 per line |
| Palette | 256 entries of 4,096 colours (`$0RGB`) |
| Colour output | 3 bits per channel: 512 colours |
| Copper | Display list: single-byte register writes, each carried out at a chosen line ([The copper](08-copper.md)) |
| Interrupts | Vertical blank, raster line |
| Output | VGA 640×480 at 60 Hz, or SCART RGB 240 lines at 50 Hz (jumper) |
| Controller | Raspberry Pi Pico 2 (RP2350), 250 MHz |

```
          ┌──────────────── graphics card ────────────────┐
 $8800 ──▶│ console ──▶ 640×480 text picture ──┐          │
 $8801 ──▶│ ADDR    ─┐                         ├─ MODE ──▶│──▶ VGA / SCART
 $8802 ──▶│ DATA    ─┴▶ 128 KB video memory ──▶ layers,   │
 $8803 ──▶│ IRQ_ACK      (palette, sprites,     sprites,  │
          │              registers, graphics)   copper ───│──▶ /IRQ
          └───────────────────────────────────────────────┘
```

## Programming model

The CPU cannot address video memory directly. It writes a 17-bit address
to `ADDR` (`$8801`) as three bytes, then data bytes to `DATA` (`$8802`);
each byte is stored at the address, which then moves on by one. The
palette, the sprite table and the control registers are part of video
memory and are written the same way. Nothing can be read back.

## A first program

A dark blue screen with a yellow square moving to the right.
Source: [`examples/quickstart.s`](examples/quickstart.s), with
[`examples/video.inc`](examples/video.inc).

![The quick start program](images/quickstart.png)

```asm
.setcpu "65C02"
.include "video.inc"

xpos = $80

start:
        sei                     ; no interrupt handler: wait with WAI
        ldx #$ff
        txs
        lda #$7f
        sta $800E               ; VIA: no interrupts (they would wake WAI)

        ; 1. Colours: entry 1 = dark blue, entry 17 = yellow
        SETPAL 1, $0013
        SETPAL 17, $0FF0

        ; 2. An 8x8 sprite pattern at $00000: every pixel colour 1
        VADDR $00000
        ldx #32                 ; 8x8 pixels at 4 bits = 32 bytes
@fill:  VPUT $11                ; two pixels of colour 1
        dex
        bne @fill

        ; 3. Sprite 0: at (0, 116), pattern $00000, 8x8, in front, palette bank 1
        VADDR SPR
        VPUT16 0                ; X
        VPUT16 116              ; Y
        VPUT16 $00000 / 32      ; pattern address / 32
        VPUT SPR_W8 | SPR_H8 | SPR_FRONT
        VPUT $10                ; bank 1: colour 1 shows palette entry 17

        ; 4. Layer mode, backdrop colour 1, vblank interrupt, sprites on
        VADDR REG_MODE
        VPUT 1                  ; MODE
        VPUT 1                  ; BACKDROP
        VPUT IRQ_VBLANK         ; IRQ_ENABLE
        VADDR REG_SPRITE_CTRL
        VPUT 1
        lda #$ff
        sta VID_ACK             ; clear pending interrupts

        stz xpos
loop:   wai                     ; wait for vertical blank
        lda #IRQ_VBLANK
        sta VID_ACK             ; release /IRQ
        inc xpos
        VADDR SPR + S_X         ; move sprite 0
        lda xpos
        sta VID_DATA
        VPUT 0                  ; X high byte
        bra loop
```

| Step | Writes | See |
| --- | --- | --- |
| 1 | Palette entries 1 and 17 | [The palette](04-palette.md) |
| 2 | 32 bytes of 4bpp sprite pattern | [Sprites](07-sprites.md#patterns) |
| 3 | Sprite 0's 8-byte table entry | [Sprites](07-sprites.md#the-sprite-table) |
| 4 | `MODE`, `BACKDROP`, `IRQ_ENABLE`, `SPRITE_CTRL` | [Registers](02-registers-and-memory.md#control-registers) |
| Loop | Wait for vertical blank, acknowledge, write sprite X | [Interrupts and timing](09-interrupts-and-timing.md) |

Build it from the top of the repository:

```bash
ca65 --cpu 65C02 -I docs/graphics-card/examples docs/graphics-card/examples/quickstart.s -o quickstart.o
```

```bash
ld65 -C 6502/programs/program.cfg -o quickstart.bin quickstart.o
```

Load it at `$0400` and run it.

## Power-on state

| | |
| --- | --- |
| `MODE` | 0: console |
| Other control and layer registers | 0: layers, sprites, copper and interrupts off |
| Sprite table | All 0: every sprite off |
| Palette | Console colours, colour cube and greys ([The power-on palette](04-palette.md#the-power-on-palette)) |
| Video RAM | 0 |
| Console | Blue screen, white text, cursor on |

The card is not reset by the computer's reset button. Both ROMs reset its
control registers and palette entries 0–15 at every reset
([The monitor](../computer/05-monitor.md#reset)).

## Limits

| | Limit |
| --- | --- |
| Colours on screen | 256 per line; more per frame with the copper |
| Sprites | 64; 32 on one line |
| Different tiles in a map | 1,024 |
| Copper | One byte per entry; changes between lines only |
| CPU to card | About 140,000 bytes a second |
| Drawing time | One logical line in 63.6 µs on average (VGA) |

The card cannot:

- read anything back: video memory, the palette, the beam position,
  collisions or the interrupt source;
- rotate, scale or blend;
- make sound;
- output composite video or S-Video.
