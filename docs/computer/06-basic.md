# 6. BASIC

With SW2 set to the **low** ROM half, the computer starts Lee Davison's
**Enhanced BASIC 2.22p5** (EhBASIC). It's a full Microsoft-style BASIC with
floating point, strings, arrays and a few extras, and it talks to both the
keyboard/VGA screen and the serial port. Every command and function is in
the [EhBASIC manual](../datasheets/EhBASIC-manual.pdf); this chapter covers
what is particular to this machine.

## Starting

At reset, `6502/basic/min_mon.s`:

1. sets up the VIA for the keyboard (CB1 interrupt on a rising edge, port B
   as input, port A as outputs),
2. loads the stack pointer, clears decimal mode,
3. sets the ACIA to 19,200 baud, 8N1, no interrupts,
4. puts the graphics card back in console mode with its standard colours
   (`video_reset`, as in [the monitor](05-monitor.md#the-graphics-card-at-reset)),
5. turns interrupts on,
6. copies EhBASIC's I/O vectors and its interrupt code into page 2,
7. starts BASIC (`LAB_COLD`).

The usual "Memory size?" question is skipped: BASIC finds the end of RAM by
itself and prints the free bytes and its name, then `Ready`.

## Typing

- Keys from the PS/2 keyboard and characters from the serial port both work.
- Everything is turned into **capitals** (BASIC keywords must be capitals,
  and so must variable names), and LF becomes CR.
- **Ctrl+C** stops a running program.
- Output goes to the serial port **and** the VGA screen.

The keyboard path keeps only **one** key at a time (unlike the monitor's
256-key buffer), and each key costs a few milliseconds of echo and delay. If
you type very fast, or paste through the keyboard, characters get lost. Paste
programs through the serial port instead, slowly (the emulator's **Send to
serial…** spaces them out).

## A first program

```basic
10 FOR I = 1 TO 10
20 PRINT I, I * I
30 NEXT I
RUN
```

`LIST`, `NEW`, `RUN`, `CONT`, `CLEAR` work as in other Microsoft BASICs.

## Memory

| Range | Use |
| --- | --- |
| `$0000–$00FF` | BASIC's zero page (most of it) |
| `$0100–$01FF` | stack (BASIC leaves 16 bytes free for interrupts) |
| `$0200–$0202` | Ctrl+C flag and state |
| `$0203–$020C` | vectors: Ctrl+C check, input, output, load, save |
| `$020D–$024C` | IRQ and NMI code (copied from ROM at start-up) |
| `$024D–$0294` | the input line |
| `$0295–$0296` | the keyboard flag and the one waiting key |
| `$0300–$7FFF` | your program, variables, arrays and strings |

`LOAD` and `SAVE` do nothing: there's no storage yet. Keep programs as text
on the PC and send them over the serial port.

## Talking to the hardware

`PEEK(address)` and `POKE address, value` reach any address, including the I/O
chips. Addresses are decimal (EhBASIC also takes `$` hex numbers):

| Device | Address | Decimal |
| --- | --- | --- |
| VIA port B (keyboard) | `$8000` | 32768 |
| VIA port A | `$8001` | 32769 |
| ACIA data | `$8400` | 33792 |
| VGA console | `$8800` | 34816 |
| VGA chip address | `$8801` | 34817 |
| VGA chip data | `$8802` | 34818 |

Some useful EhBASIC extras:

| Statement / function | Does |
| --- | --- |
| `DOKE a, v` / `DEEK(a)` | write / read a 16-bit word |
| `CALL a` | run machine code at `a` (it should end with `RTS`) |
| `USR(x)` | call machine code with a number |
| `HEX$(n)`, `BIN$(n)` | number to hex / binary text |
| `BITSET a, b` / `BITCLR a, b` / `BITTST(a, b)` | set, clear, test bit *b* of address *a* |
| `WAIT a, mask` | wait until `PEEK(a) AND mask` isn't 0 |
| `ON IRQ line` / `ON NMI line`, `IRQ ON/OFF`, `RETIRQ` | BASIC interrupt handlers |

### Example: the VGA screen

Printing already goes to the screen; escape codes work too:

```basic
10 PRINT CHR$(27);"[2J";       : REM clear the screen
20 PRINT CHR$(27);"[31m";"RED"  : REM red text
```

With the [graphics card](../graphics-card/README.md) firmware, the palette is
reachable with `POKE`s. Turning the console's blue background (palette entry
4, at video address `$1F008`) red:

```basic
10 POKE 34817,1 : POKE 34817,240 : POKE 34817,8 : REM address $1F008
20 POKE 34818,0 : POKE 34818,15                 : REM colour $0F00 = red
```

### Example: the speaker

The speaker is on VIA port A bit 0 (port A is all outputs under BASIC):

```basic
10 FOR I = 1 TO 200
20 POKE 32769,1 : POKE 32769,0
30 NEXT I
```

BASIC is slow, so this gives a low buzz rather than a tone.

### Machine code from BASIC

Put a routine in RAM that BASIC doesn't use (lower `Ram_top`, or put it in a
place your program reserves), `POKE` it in (or load it over serial with the
monitor first, then switch ROMs: RAM survives a reset), and `CALL` it.

## Interrupts under BASIC

The IRQ vector points to code in page 2 that:

1. tells EhBASIC an interrupt happened (for `ON IRQ`),
2. reads the keyboard byte from VIA port B and stores it as the one waiting
   key,
3. clears the VIA's CB1 flag and returns.

Like the monitor's handler, it assumes every interrupt is the keyboard. Since
the code is in RAM (`IRQ_vec`, `$020D` onwards), a machine-code program can
patch it to check other devices first.

## Changing BASIC

The machine-specific code is all in `6502/basic/min_mon.s`: reset, `ACIAin`
(input from keyboard or serial), `ACIAout` (output to serial and VGA), the
interrupt code and the vectors. `6502/basic/basic.s` is EhBASIC itself, with the
memory size prompt commented out and `Ram_base` at `$0300`.
