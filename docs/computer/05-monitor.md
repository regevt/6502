# 5. The monitor

With SW2 set to the **high** ROM half, the computer starts the monitor in
`6502/boot/boot.s`: Steve Wozniak's 1976 Apple-1 monitor ("Wozmon"), adapted for
this board. It lets you look at and change memory, and run code. It's tiny
(about 250 bytes of logic) and has no commands beyond that, but with it you
can load and run any program. The original listing, with Wozniak's own
description, is in [WOZMON.pdf](../datasheets/WOZMON.pdf).

## Starting

At reset the monitor:

1. sets up the VIA for the keyboard (CA1 and CB1 interrupts on a rising
   edge, port B as input, PA0 as an output for the speaker),
2. sets the ACIA to 19,200 baud, 8 bits, no parity, no interrupts,
3. puts the graphics card back in console mode with its standard colours
   (see [below](#the-graphics-card-at-reset)),
4. turns interrupts on (`CLI`), so typed keys are buffered (only now, so an
   interrupt the card was left with can't be taken for a key),
5. beeps the speaker,
6. prints `\` and waits for a line.

It reads from **both** the keyboard and the serial port, and prints on
**both** the serial port and the VGA screen, so it works with either a
keyboard and monitor or a terminal on a PC.


### The graphics card at reset

The graphics card isn't on the 6502's reset line: pressing reset doesn't
reset it. So that a program that left it in graphics mode, or changed the
console's colours, doesn't leave a strange screen behind, the monitor's
`video_reset` writes its control registers (console mode, copper, sprites
and interrupts off) and palette entries 0–15 at every reset. The rest of the
palette and the card's memory are left alone. BASIC does the same.

## Commands

You type a line and press Enter (or Return). Hex numbers are 1 to 4 digits,
**capital letters only** (`A`–`F`; the keyboard adapter sends capitals, and
the emulator's serial tab does too by default).

| You type | It does | Example output |
| --- | --- | --- |
| `C000` | show the byte at `$C000` | `C000: 4C` |
| `C000.C00F` | show `$C000` to `$C00F`, 8 bytes a line | `C000: 4C 00 C0 ...` |
| `.C01F` | carry on showing from the last address up to `$C01F` | |
| `0400: A9 41 8D 00 88` | store bytes from `$0400` onwards | |
| `: 60` | store more bytes after the last ones stored | |
| `0400 R` | run the program at `$0400` | |

Several items can go on one line, separated by spaces:

```
0400: A9 41 8D 00 88 4C 00 04
0400.0407
0400 R
```

The first line stores a tiny program (print `A` on the VGA card, forever);
the second shows it back; the third runs it.

| Key | Effect |
| --- | --- |
| Backspace | delete the last character typed |
| Esc | throw the line away (prints `\` and starts a new line) |
| (more than 127 characters) | treated as Esc |

How it works: `R` does `JMP` to the last address you opened, so a program
started this way isn't a subroutine. It must end by restarting the monitor
(see [below](#returning-to-the-monitor)).

## Loading a program over the serial port

`6502/waz.py` (run it in `6502/`, or with `make run.python` from the top) turns a program binary into monitor input: one line per 16 bytes
(`0400: XX XX ...`), then `0400 R` to run it. It writes `waz.txt`, and copies
the text to the clipboard too if `pyperclip` is installed.

```bash
python3 waz.py                          # programs/program.bin at $0400
python3 waz.py programs/greet.bin       # another program
python3 waz.py my.bin -a 1000 --no-run  # load at $1000, don't start it
```

(`make` in the root runs it after building, in a virtual environment for
`pyperclip`.) Then send `waz.txt` from the serial terminal while the monitor
is waiting; in CuteCom that's **Send file**.

Two things the terminal has to get right:

- **Line ends are CR** (`$0D`, the Enter key). That is the only line end the
  monitor accepts: a LF (`$0A`, the Linux newline) is a character it doesn't
  know, and it drops the rest of the line. `waz.py` writes CR, and terminals
  send a file's bytes unchanged, so don't open and re-save `waz.txt` in an
  editor that converts the line ends.
- **A delay between characters**, about **2 ms** ("Char delay" in CuteCom,
  "Character tx delay" in minicom). The monitor echoes every character and
  waits after each one it prints, so it is slower than the serial line;
  without a delay some characters are lost. The emulator's **Send to
  serial…** does this for you.

Terminal settings for the board: 19,200 baud, 8 data bits, no parity, 1 stop
bit, no flow control (see [The serial port](08-serial.md#connecting-a-pc)).

## Returning to the monitor

The simplest way back is to restart it through the reset vector:

```asm
        jmp ($FFFC)             ; restart the monitor (beeps, clears its state)
```

or press the reset button: RAM is kept, so the program is still at `$0400`
and `0400 R` runs it again.

To return without the beep and set-up, jump to the monitor's line input,
`GETLINE` (exported by `rom_defs.s`, see
[Writing programs](12-writing-programs.md#calling-the-rom)). Its address
changes whenever the ROM changes, so link against `rom_defs.s` rather than
writing it in.

## Memory the monitor uses

| Address | Name | Use |
| --- | --- | --- |
| `$02` | `HAS_KEY_DATA` | bit 7 set when `keyboard` returned a key |
| `$24–$25` | `XAML`, `XAMH` | last address examined (and `R`'s target) |
| `$26–$27` | `STL`, `STH` | next address to store at |
| `$28–$29` | `L`, `H` | the hex number being read |
| `$2A` | `YSAV` | |
| `$2B` | `MODE` | examine / store / block examine |
| `$2C` | `ATSOL` | bit 7 set when the cursor is at the start of a line |
| `$2D–$2F` | `kb_wptr`, `kb_rptr`, `kb_flags` | keyboard buffer pointers |
| `$0200–$027F` | `IN` | the line being typed |
| `$02FE–$02FF` | `irq_vector` | where the IRQ goes: set to `irq` at reset (see below) |
| `$0300–$03FF` | `kb_buffer` | keys from the keyboard interrupt (256-byte ring) |

Everything from `$0400` up is free, as is most of zero page.

## The monitor's routines

These are useful from your own programs (call them with `JSR`; names from
`rom_defs.s`):

| Routine | Does | Uses |
| --- | --- | --- |
| `ECHO` | print the character in A on the serial port and the VGA screen; CR becomes CR LF (and is skipped at the start of a line) | A kept |
| `OUTCH` | print A on both, as is, then wait about 1,300 cycles | A destroyed |
| `PRBYTE` | print A as two hex digits | A destroyed |
| `PRHEX` | print the low 4 bits of A as one hex digit | A destroyed |
| `keyboard` | take a key from the keyboard buffer: if bit 7 of `$02` is set afterwards, A holds it | A, X |

There's no routine that waits for a key from either source; copy the
`NEXTCHAR` loop in `boot.s` for that.

## Your own interrupt handler

The IRQ vector at `$FFFE` jumps through `irq_vector` (`$02FE`), which the
monitor sets to its keyboard handler, `irq`, at every reset. A program can
put its own handler there and pass the VIA's interrupts on, so the keyboard
keeps working:

```asm
        .import irq_vector, irq
        sei
        lda #<handler
        sta irq_vector
        lda #>handler
        sta irq_vector+1
        cli
        ...
handler:
        pha
        lda $800D               ; VIA IFR: bit 7 set if the VIA is interrupting
        bpl @mine
        pla
        jmp irq                 ; the keyboard: the ROM's handler, ends with RTI
@mine:  ...                     ; clear your device's request
        pla
        rti
```

Change the vector with interrupts off (`SEI`), as above. A reset puts it
back, so a program doesn't have to restore it if it leaves through the reset
vector. [`6502/programs/irq_test.s`](../../6502/programs/irq_test.s) does all this with
the graphics card's interrupts. BASIC has its own arrangement (its interrupt
code is copied to RAM at `$0208`).

## The other shell

`6502/programs/program.s` is a different, larger shell (from the mike42 project)
with commands `echo`, `hello`, `rx` (receive a file by XMODEM), `irqtest`,
`run` and `dump`. It runs as a program at `$0400`; it's what `waz.py` loads
by default (`6502/programs/program.bin`).
