# 0. Quick start

[← Contents](README.md) · [Next: Hardware →](01-hardware.md)

This chapter gets a picture on the screen: a dark blue background and a
yellow square that glides to the right. It takes four steps, and every
program you write for the card follows the same pattern.

![The quick start program](images/quickstart.png)

## The idea in one paragraph

The card has its own 128 KB of memory, separate from the 6502's. Everything
it shows comes from there: colours, pictures, positions, settings. The 6502
can't see that memory directly. Instead it writes an address to `$8801`
(three bytes), then writes data bytes to `$8802`, which land at that address
and move it on by one. That's the whole interface, apart from the console on
`$8800` and an interrupt acknowledge on `$8803`.

## The program

The full file is [`examples/quickstart.s`](examples/quickstart.s). It uses
[`examples/video.inc`](examples/video.inc), which names every register and
adds a few macros (see [Reference card](13-reference.md)).

```asm
.setcpu "65C02"
.include "video.inc"

xpos = $80

start:
        sei                     ; interrupts off: we wait with WAI instead
        ldx #$ff
        txs
        lda #$7f
        sta $800E               ; VIA: no interrupts (the keyboard would wake WAI)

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

        ; 4. Switch on: layer mode, backdrop colour 1, vblank interrupt, sprites
        VADDR REG_MODE
        VPUT 1                  ; MODE
        VPUT 1                  ; BACKDROP
        VPUT IRQ_VBLANK         ; IRQ_ENABLE
        VADDR REG_SPRITE_CTRL
        VPUT 1
        lda #$ff
        sta VID_ACK             ; forget anything pending

        stz xpos
loop:   wai                     ; sleep until the next vertical blank
        lda #IRQ_VBLANK
        sta VID_ACK             ; let /IRQ go again
        inc xpos
        VADDR SPR + S_X         ; move sprite 0
        lda xpos
        sta VID_DATA
        VPUT 0                  ; X high byte
        bra loop
```

## What each step does

1. **Colours.** The card shows colours through a palette of 256 entries, each
   one of 4096 colours (`$0RGB`, 4 bits each). `SETPAL 1, $0013` makes entry
   1 a dark blue. See [The palette](04-palette.md).
2. **A picture for the sprite.** Sprite pictures ("patterns") are plain
   bytes in video memory: here 8×8 pixels at 4 bits a pixel, so 32 bytes.
   Each byte holds two pixels; `$11` is two pixels of colour 1.
3. **The sprite itself.** Sprite 0's 8 bytes in the sprite table say where it
   is, where its pattern is, its size and depth, and which group of 16
   palette entries ("bank") its colours come from. Bank 1 turns colour 1
   into palette entry 17. See [Sprites](07-sprites.md).
4. **Switch on.** At power-on the card is in console mode. Writing 1 to
   `MODE` switches to the 320×240 layer mode; `BACKDROP` picks the colour
   behind everything; `IRQ_ENABLE` turns on the once-a-frame interrupt we use
   for timing; `SPRITE_CTRL` turns sprites on.

The loop then waits for each new frame (`WAI` wakes on the card's interrupt,
even with interrupts disabled), acknowledges it, and moves the sprite by
writing its new X position. See
[Interrupts and timing](09-interrupts-and-timing.md) for why this is the
recommended way to wait.

## Building and running it

From the project root:

```bash
ca65 --cpu 65C02 -I docs/graphics-card/examples docs/graphics-card/examples/quickstart.s -o quickstart.o
```

```bash
ld65 -C programs/program.cfg -o quickstart.bin quickstart.o
```

(ld65 warns that there is no `VECTORS` segment; that's normal for programs.)

Then, in the emulator ([Emulator and tools](12-emulator-and-tools.md)):
**Load binary…**, address `0400`, set the PC there, and run. Or save a
screenshot without the app:

```bash
cd emulator && npm run shot -- ../quickstart.bin /tmp/quickstart.png 2
```

## Things to try

- Change `SETPAL 1, $0013` to `SETPAL 1, $0F00` for a red screen.
- Make the square 16×16: write 128 bytes in step 2 and use
  `SPR_W16 | SPR_H16`.
- Add `SPR_HFLIP` and a pattern that isn't symmetric to see it mirrored.
- Change `inc xpos` to a loop over `VPUT` of the Y position for vertical
  movement.

Next: [Hardware](01-hardware.md), or skip straight to
[Registers and video memory](02-registers-and-memory.md) if the card is
already wired up (or you're using the emulator).
