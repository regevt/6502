# 9. Interrupts and timing

[← The copper](08-copper.md) · [Contents](README.md) · [Next: The text console →](10-console.md)

## The frame

On a VGA monitor the card sends a standard 640×480 picture at 60 Hz (on a TV
the numbers differ: see [TV timing](#tv-timing)):

| | Value |
| --- | --- |
| Frames a second | 59.94 |
| VGA lines a frame | 525 (480 shown, 45 blank) |
| One VGA line | 31.78 µs = about **58.6 cycles** of the 1.8432 MHz 6502 |
| One logical line (mode 1, 2 VGA lines) | about **117 cycles** |
| One frame | about **30,750 cycles** |
| Vertical blank (VGA lines 480–524) | about **2,640 cycles** |

Mode 1 line *l* (0–239) is shown on VGA lines 2*l* and 2*l* + 1.

Cycle counts in this manual are for the computer's **1.8432 MHz** clock,
which the emulator also uses (see
[The clock](../computer/03-cpu-clock-reset.md#the-clock)), and for VGA
output unless they say otherwise. The video timing is fixed by the screen,
not by the 6502.

```
VGA line   0 ┌──────────────────────────┐  ◄ copper restarts, line 0 drawn
             │                          │
             │  240 logical lines       │  28,110 cycles
             │  (480 VGA lines)         │
             │                          │
       480   ├──────────────────────────┤  ◄ VBLANK interrupt
             │  vertical blank          │  2,640 cycles
       524   └──────────────────────────┘
```

## TV timing

With the TV jumper (see [Hardware](01-hardware.md#scart-tv)) the card draws
each logical line once, on a 64 µs TV line, and the frame has more blank
lines:

| | VGA | TV |
| --- | --- | --- |
| Frames a second | 59.94 | 50.08 |
| Lines a frame | 525 | 312 |
| One logical line | ~117 cycles | 118 cycles |
| One frame | ~30,750 cycles | ~36,800 cycles |
| Vertical blank | ~2,640 cycles | **~8,490 cycles** (72 lines) |
| VBLANK interrupt | VGA line 480 | TV line 240 |

(The firmware can also be built for a 60 Hz TV picture, `TV_60HZ` in
`vga_core.h`: 262 lines, ~30,900 cycles a frame, ~2,600 of vertical blank.
There's no jumper for it.)

Logical line *l* is TV line *l*, so raster interrupts and the copper work
the same way, at the same place on the screen.

At 50 Hz a game gets **50 frames a second**, not 60: something that moves
one pixel a frame moves a sixth slower, and music timed in frames plays
slower, as on European consoles. But each frame has 20% more cycles, and
vertical blank is three times as long, so much more can be changed while
nothing is drawn.

To run the same speed on both, count time in frames and set the step from
the output: the 6502 can't read which one the card uses, so let the program
ask, or build two versions.

## Why timing matters

The chip reads video memory **while it draws** each line. If the 6502
changes something while the picture is being drawn, the lines above the
beam show the old state and the lines below show the new one, for one frame.
Moving a sprite mid-frame can show it torn in two; changing a scroll register
shifts only the bottom of the screen.

The safe time for changes is **vertical blank**, when nothing is drawn.
2,640 cycles is not long, though: enough for about 50 sprite moves, or a
scroll update, a map column and a few palette writes. Two ways to get more:

- **Do the visible-only changes first.** In vertical blank, write what
  shows (scroll, sprite positions). Then spend the rest of the frame on game
  logic and preparing the next frame's values in 6502 RAM.
- **Start early.** Changes to things that are only drawn low on the screen
  (a sprite at Y = 200) can be made while the beam is still near the top.

## The two interrupts

| Bit | Source | Raised when |
| --- | --- | --- |
| 0 (`IRQ_VBLANK`) | Vertical blank | VGA line 480 starts (right after the last visible line) |
| 1 (`IRQ_RASTER`) | Raster line | logical line `RASTER_LINE` (0–239) starts |

They are raised in all modes (the vertical blank also in console mode),
whether enabled or not; `IRQ_ENABLE` (`$1F402`) only decides whether they
pull the 6502's /IRQ low.

**/IRQ is held low while `pending AND IRQ_ENABLE` is not 0.** It stays low
until you clear the bit by writing it to `IRQ_ACK` (`$8803`):

```asm
        lda #IRQ_VBLANK
        sta VID_ACK             ; clear the vblank bit; /IRQ goes high again
```

Writing `$FF` clears both. Writing 0 does nothing.

Pending bits that are not enabled pile up quietly. Before enabling an
interrupt, clear it, or /IRQ goes low at once for an event that happened
long ago:

```asm
        lda #$ff
        sta VID_ACK             ; forget old events
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_VBLANK         ; now enable
```

### Which one fired?

The 6502 can't read the card, so it can't ask which interrupt happened. With
both enabled:

- keep track yourself: after the raster interrupt, the next one from the card
  is the vertical blank, and the other way round;
- or enable only one at a time: in the raster handler, enable vblank; in the
  vblank handler, enable raster. That's one `VADDR` + `VPUT` each time.
  **Clear both bits each time** (`IRQ_RASTER | IRQ_VBLANK` to `IRQ_ACK`):
  the card raises the vblank bit at every vblank even while only the raster
  is enabled, so switching to vblank with that old bit still set interrupts
  again at once.

## Waiting for a frame: `SEI` + `WAI`

The simplest way to use the card's interrupts needs no interrupt handler at
all. The 65C02's `WAI` instruction stops the CPU until /IRQ goes low, **even
when interrupts are disabled** with `SEI`. In that case it just carries on
with the next instruction instead of jumping to the handler:

```asm
        sei                     ; once, at the start
        ...
wait_frame:
        wai                     ; sleeps until /IRQ goes low
        lda #IRQ_VBLANK
        sta VID_ACK             ; clear it, or the next WAI returns at once
        rts
```

This is what [`video_test.s`](../../6502/programs/video_test.s) does. It's simple
and exact (the 6502 wakes within a cycle or two of the start of vertical
blank), and the 6502 uses no power while waiting.

**But** /IRQ is shared with the VIA and the ACIA. If either of those has an
interrupt pending, `WAI` returns early. Turn their interrupts off:

```asm
        lda #$7f
        sta $800E               ; VIA IER: disable all VIA interrupts
```

The boot ROM's keyboard handling uses VIA interrupts, so with them off the
keyboard doesn't work in your program. If you need the keyboard as well,
use the next method.

## Using a real interrupt handler

The boot monitor's IRQ vector jumps through two bytes of RAM, `irq_vector`
(`$02FE`), which it sets to its keyboard handler `irq` at every reset. Put
your handler there with interrupts off, and pass the VIA's interrupts on so
the keyboard keeps working:

```asm
        .import irq_vector, irq
vblank_count = $90             ; incremented once a frame

        sei
        lda #$ff
        sta VID_ACK             ; forget old events
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_VBLANK
        lda #<handler
        sta irq_vector
        lda #>handler
        sta irq_vector+1
        cli

handler:
        pha
        lda $800D               ; VIA IFR
        bpl @card               ; bit 7 clear: not the VIA
        pla
        jmp irq                 ; the ROM's keyboard handler (ends with RTI)
@card:  lda #IRQ_VBLANK         ; the card (only vblank enabled)
        sta VID_ACK
        inc vblank_count
        pla
        rti
```

and wait for a frame with:

```asm
wait_frame:
        lda vblank_count
@w:     cmp vblank_count
        beq @w
        rts
```

A reset puts the vector back (and turns the card's interrupts off), so a
program that leaves through the reset vector needn't restore it. The ACIA
can also interrupt; if you enable its interrupts, the handler needs to check
it too.

[`6502/programs/irq_test.s`](../../6502/programs/irq_test.s) is a complete example: a
raster interrupt halfway down turns the console's blue green, the vertical
blank turns it back and counts seconds, and keys typed meanwhile are echoed
(see [Emulator and tools](12-emulator-and-tools.md#irq_test-the-cards-interrupts)).

(In the BASIC ROM the vector already points into RAM, at the interrupt code
copied to `$0208`; nothing there uses the card yet.)

## Raster interrupts

A raster interrupt lets the 6502 do something at a given line: switch a
register for the bottom of the screen, start game logic after the score is
drawn, or measure how long code takes.

```asm
        VADDR REG_RASTER_LINE
        VPUT 200                ; at logical line 200
        lda #IRQ_RASTER
        sta VID_ACK
        VADDR REG_IRQ_ENABLE
        VPUT IRQ_RASTER
        ...
        wai                     ; returns when line 200 starts
        lda #IRQ_RASTER
        sta VID_ACK
```

The interrupt is raised when the line **starts** being shown. On the real
chip, lines are drawn ahead of time (two lines ahead on VGA, one on a TV),
so a change written right after the raster interrupt lands that many lines
later than you might expect. For
changes that must land exactly on a line, use [the copper](08-copper.md),
which doesn't have this problem.

### Measuring time with a raster colour bar

An old trick for seeing how much of a frame your code takes:

```asm
        jsr wait_frame
        SETPAL 0, $0F00         ; backdrop red: code starts
        jsr update_game
        SETPAL 0, $0000         ; backdrop black: code done
```

With `BACKDROP` = 0, the red band on the left of the screen (where the
backdrop shows) shows how many lines your code took. Code that runs past
the bottom of the screen misses the next frame.

## The frame budget

| Job | Cycles (approx.) | Per frame |
| --- | --- | --- |
| Set the video address (`VADDR`) | 18 | — |
| Write a byte (`lda #` + `sta`) | 6 | — |
| Copy a byte from RAM (`lda abs,x` + `sta` + loop) | 13 | 2,360 bytes |
| Move one sprite (address + X, Y) | 50 | — |
| Move all 64 sprites | 3,200 | 10% |
| One palette entry | 30 | — |
| Rotate 112 palette entries (`cycle_palette`) | 2,000 | 7% |
| Scroll a layer (`HSCROLL`, 2 bytes) | 30 | — |
| Write one 30-tile map column | 2,000 | 7% |
| Fill an 8bpp bitmap | 700,000 | 23 frames |

A whole frame is about 30,750 cycles. A game that scrolls one layer, moves 16
sprites and writes one map column uses about a tenth of it, leaving the rest
for game logic.

## Frame rate

Wait for one vertical blank per loop for 60 updates a second (50 on a
50 Hz TV). If a loop
takes longer than a frame, wait for every second blank and move things twice
as far: 30 updates a second looks smooth enough for many games.
