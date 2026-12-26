# 5. The monitor

The monitor ROM (SW2 high) is Steve Wozniak's Apple-1 monitor ("Wozmon"),
adapted to this board. It examines and changes memory and runs programs.
The original listing is in [WOZMON.pdf](../datasheets/WOZMON.pdf); the
source is `6502/boot/boot.s`.

Input comes from the keyboard and the serial port; output goes to the
serial port and the screen.

## Reset

At reset the monitor:

1. sets the VIA: CA1 and CB1 interrupts on rising edges, port B input, PA0
   output (speaker);
2. sets the ACIA to 19,200 baud, 8N1, no interrupts;
3. resets the graphics card's display (below);
4. sets `irq_vector` to the keyboard handler `irq`, then enables interrupts;
5. beeps;
6. prints `\` and waits for a line.

The graphics card is not on the reset line. The monitor's `video_reset`
writes its control registers (console mode; copper, sprites and interrupts
off) and palette entries 0–15 (the console colours). The rest of the
palette and video memory are unchanged.

## Commands

Type a line and press Enter. Addresses and data are 1–4 hex digits, in
**capitals**. Several commands can share a line, separated by spaces.

| Input | Action | Example output |
| --- | --- | --- |
| `C000` | Show the byte at `$C000` | `C000: 4C` |
| `C000.C00F` | Show `$C000–$C00F`, 8 bytes a line | `C000: 4C 00 C0 …` |
| `.C01F` | Continue showing up to `$C01F` | |
| `0400: A9 41` | Store bytes from `$0400` | |
| `: 8D 00 88` | Store more bytes after the last ones stored | |
| `0400 R` | Run from `$0400` | |

| Key | Action |
| --- | --- |
| Backspace | Delete the last character |
| Esc | Cancel the line (prints `\`) |
| More than 127 characters | Same as Esc |

Example: store a program that prints `A` forever, show it, run it:

```
0400: A9 41 8D 00 88 4C 00 04
0400.0407
0400 R
```

> **Note:** `R` calls the address as a subroutine (`JSR`). A program that
> ends with `RTS` comes back to the prompt
> ([Returning to the monitor](#returning-to-the-monitor)).

## Loading a program over the serial port

`6502/tools/waz.py` turns a binary into monitor input: one `AAAA: DD DD …`
line per 16 bytes, then `AAAA R`. It writes `waz.txt` in the current folder,
and copies the text to the clipboard if `pyperclip` is installed. Without a
file name it converts `6502/programs/program.bin`. In `6502/`:

```bash
python3 tools/waz.py programs/video_test.bin        # load at $0400 and run
python3 tools/waz.py my.bin -a 1000 --no-run        # load at $1000, don't run
```

Send `waz.txt` from the terminal while the monitor waits for a line.

| Terminal setting | Value |
| --- | --- |
| Line | 19,200 baud, 8 data bits, no parity, 1 stop bit, no flow control |
| Line end | CR (`$0D`) |
| Delay between characters | about 2 ms |

> **Note:** the monitor accepts only CR as a line end. A LF (`$0A`) ends
> the parsing of the line. Do not re-save `waz.txt` in an editor that
> converts line ends.

> **Note:** without the delay, characters are lost: the monitor echoes each
> one and waits after it.

## Returning to the monitor

| Code | Effect |
| --- | --- |
| `rts` | Back to the prompt. The stack must be as it was at the start: every `PHA` pulled, no `JSR` left open |
| `jmp GETLINE` | Back to the prompt, from anywhere (the stack is left as it is) |
| `jmp ($FFFC)` | Restart the monitor: full reset sequence, beep |

`GETLINE`'s address changes when the ROM changes; import it from
`rom_defs` ([Calling the ROM](12-programming.md#calling-the-rom)). Pressing
reset also returns to the monitor, with RAM intact.

## Memory the monitor uses

| Address | Name | Use |
| --- | --- | --- |
| `$02` | `HAS_KEY_DATA` | Bit 7 set when `keyboard` returned a key |
| `$24–$25` | `XAML`, `XAMH` | Last address examined; `R` target |
| `$26–$27` | `STL`, `STH` | Next address to store at |
| `$28–$29` | `L`, `H` | Hex number being parsed |
| `$2A` | `YSAV` | |
| `$2B` | `MODE` | Examine, store or block examine |
| `$2C` | `ATSOL` | Bit 7 set when the cursor is at the start of a line |
| `$2D` | `kb_wptr` | Keyboard buffer write index |
| `$2E` | `kb_rptr` | Keyboard buffer read index |
| `$2F` | `kb_flags` | Keyboard flags |
| `$0200–$027F` | `IN` | Input line |
| `$02FE–$02FF` | `irq_vector` | IRQ handler address |
| `$0300–$03FF` | `kb_buffer` | Keyboard ring buffer, 256 bytes |

`$0030–$00FF` and `$0400–$7FFF` are free.

## The monitor's routines

Call with `JSR`. Import the names from `rom_defs`.

| Routine | Function | Registers |
| --- | --- | --- |
| `ECHO` | Print A on the serial port and screen. CR is sent as CR LF, and skipped at the start of a line | A kept |
| `OUTCH` | Print A on both, unchanged, then wait about 1,300 cycles | A changed |
| `PRBYTE` | Print A as two hex digits | A changed |
| `PRHEX` | Print the low 4 bits of A as one hex digit | A changed |
| `keyboard` | Take a key from the keyboard buffer. If `HAS_KEY_DATA` bit 7 is set afterwards, A holds the key | A, X changed |
| `acia_delay` | Wait one serial byte time (about 3,100 cycles) | All kept |
| `speaker_beep` | Beep | A changed; ends with `CLI` |
| `GETLINE` | Restart the prompt (jump, don't call) | |

There is no routine that waits for a key from both sources; the
`NEXTCHAR` loop in `boot.s` shows how.

## Your own interrupt handler

`$FFFE` points at `irq_entry`, which does `JMP (irq_vector)`. Reset sets
`irq_vector` (`$02FE`) to `irq`, the keyboard handler. To add a handler,
point the vector at it with interrupts disabled, and pass VIA interrupts on
to `irq`:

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
        jmp irq                 ; keyboard: the ROM's handler ends with RTI
@mine:  ...                     ; clear your device's request
        pla
        rti
```

Reset restores the vector. A complete example is
[`6502/programs/irq_test.s`](../../6502/programs/irq_test.s).
