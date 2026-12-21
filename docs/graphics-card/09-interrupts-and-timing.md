# 9. Interrupts and timing

The card can interrupt the CPU at the start of the vertical blank and on a
chosen line. Programs use these interrupts to change video memory between
frames and to time effects to the picture.

The examples use the assembler macros [`VADDR`](../appendix/l-macros.md#vaddr), [`VPUT`](../appendix/l-macros.md#vput), [`SETPAL`](../appendix/l-macros.md#setpal) from `video.inc`
([Appendix L](../appendix/l-macros.md)).

## Frame timing

| | VGA | TV (SCART) |
| --- | --- | --- |
| Frames a second | 59.94 | 50.08 |
| Lines a frame | 525 | 312 |
| Visible logical lines | 240 | 240 |
| Logical line | 2 VGA lines: about 117 cycles | 1 TV line: 118 cycles |
| Frame | about 30,750 cycles | about 36,800 cycles |
| Vertical blank | VGA lines 480–524: about 2,640 cycles | TV lines 240–311: about 8,490 cycles |
| Vertical blank interrupt | Start of VGA line 480 | Start of TV line 240 |

Cycles are at 1.8432 MHz. Logical line *l* is VGA lines 2*l* and 2*l* + 1,
or TV line *l*. The output is selected by a jumper on the card
([Graphics card hardware](../appendix/e-graphics-card-hardware.md#scart-tv));
the CPU cannot read which one is in use.

```
VGA line   0 ┌──────────────────────────┐  ◄ copper restarts
             │  240 logical lines       │  about 28,110 cycles
       480   ├──────────────────────────┤  ◄ vertical blank interrupt
             │  vertical blank          │  about 2,640 cycles
       524   └──────────────────────────┘
```

> **Note:** the card reads video memory while it draws. A change made
> during the visible part of the frame shows on the lines below the beam
> only, for that frame. Make visible changes during vertical blank.

## Interrupt sources

| Bit | Name | Raised at |
| --- | --- | --- |
| 0 | `IRQ_VBLANK` | Start of vertical blank, after logical line 239 |
| 1 | `IRQ_RASTER` | Start of logical line `RASTER_LINE` (0–239) |

Both are raised in every mode, enabled or not. `IRQ_ENABLE` (`$1F402`)
selects which ones pull /IRQ low:

```
/IRQ low  while  (pending AND IRQ_ENABLE) ≠ 0
```

A pending bit stays set until cleared through `IRQ_ACK` (`$8803`):

```asm
        lda #IRQ_VBLANK
        sta VID_ACK             ; clear the vblank bit
```

> **Note:** pending bits accumulate while disabled. Clear them
> (`$FF` to `IRQ_ACK`) before enabling an interrupt, or /IRQ goes low at
> once.

```asm
        lda #$ff
        sta VID_ACK             ; clear old events
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_VBLANK         ; then enable
```

### Telling the interrupts apart

The pending bits cannot be read. With both interrupts in use, enable one
at a time: the raster handler enables vblank, the vblank handler enables
raster.

> **Note:** clear **both** bits (`IRQ_RASTER | IRQ_VBLANK`) at each
> switch. The vblank bit is set every frame even while only the raster is
> enabled; left set, it interrupts as soon as vblank is enabled.

## Waiting for a frame: SEI + WAI

`WAI` stops the CPU until /IRQ goes low. With interrupts disabled (`SEI`)
the CPU then continues with the next instruction. No handler is needed:

```asm
        sei                     ; once, at the start
        lda #$7f
        sta $800E               ; VIA interrupts off: they would end WAI early
        ...
wait_frame:
        wai                     ; until /IRQ goes low
        lda #IRQ_VBLANK
        sta VID_ACK             ; or the next WAI returns at once
        rts
```

The CPU resumes within a few cycles of the start of vertical blank.

> **Note:** /IRQ is shared with the VIA and ACIA. Disable their interrupts
> while using `WAI`. With VIA interrupts disabled the ROM's keyboard
> handler does not run; poll the keyboard
> ([Reading the keyboard](../computer/09-keyboard.md#reading-the-keyboard)) or use
> an interrupt handler.

## Interrupt handler

Install a handler in the monitor's `irq_vector` (`$02FE`) and pass VIA
interrupts on to the ROM's `irq`, so the keyboard keeps working:

```asm
        .import irq_vector, irq
vblank_count = $90

        sei
        lda #$ff
        sta VID_ACK             ; clear old events
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_VBLANK
        lda #<handler
        sta irq_vector
        lda #>handler
        sta irq_vector+1
        cli
        ...

handler:
        pha
        lda $800D               ; VIA IFR
        bpl @card               ; bit 7 clear: not the VIA
        pla
        jmp irq                 ; keyboard: the ROM's handler ends with RTI
@card:  lda #IRQ_VBLANK         ; only vblank is enabled
        sta VID_ACK
        inc vblank_count
        pla
        rti

wait_frame:
        lda vblank_count
@w:     cmp vblank_count
        beq @w
        rts
```

Reset restores the vector and disables the card's interrupts. A handler
for ACIA interrupts must also check the ACIA. A complete example, with
raster and vblank interrupts and keyboard input:
[`6502/programs/irq_test.s`](../../6502/programs/irq_test.s).

## Raster interrupts

```asm
        VADDR REG_RASTER_LINE
        VPUT 200                ; logical line 200
        lda #IRQ_RASTER
        sta VID_ACK
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_RASTER
        ...
        wai                     ; returns at the start of line 200
        lda #IRQ_RASTER
        sta VID_ACK
```

The interrupt is raised when the line starts to be shown. The card draws
ahead (two lines on VGA, one on a TV), so a register written after the
interrupt takes effect that many lines further down.

> **Note:** for changes that must land on an exact line, use the
> [copper](08-copper.md).

### Measuring with the backdrop

```asm
        jsr wait_frame
        SETPAL 0, $0F00         ; backdrop red
        jsr update_game
        SETPAL 0, $0000         ; backdrop black
```

With `BACKDROP` = 0 the height of the red band shows how many lines
`update_game` takes.

## Frame budget

| Operation | Cycles | Share of a VGA frame |
| --- | --- | --- |
| `VADDR` (constant address) | 18 | |
| Constant byte (`lda #`, `sta`) | 6 | |
| Copy a byte from RAM in a loop | 13 | 2,360 bytes a frame |
| Move one sprite | 50 | |
| Move 64 sprites | 3,200 | 10% |
| One palette entry | 30 | |
| Rotate 112 palette entries | 2,000 | 7% |
| Scroll one layer | 30 | |
| One 30-tile map column | 2,000 | 7% |
| Fill an 8bpp bitmap | 700,000 | 23 frames |

In vertical blank, write what is visible (scroll, sprite positions,
palette) first; compute the next frame's values afterwards. Changes to
objects low on the screen can be written while the beam is still above
them.

A loop that waits for one vertical blank runs 60 times a second on VGA,
50 on a TV. A loop that takes longer than a frame can wait for every
second vertical blank and move objects twice as far.

> **Note:** at 50 Hz, motion timed in frames runs a sixth slower than at
> 60 Hz, with 20% more cycles per frame and three times as much vertical
> blank.
