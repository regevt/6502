# 6. BASIC

Type `basic` in the shell to start it. BASIC is Lee Davison's **Enhanced BASIC 2.22p5**
(EhBASIC): a Microsoft-style BASIC with floating point, strings and arrays.
The language is described in the
[EhBASIC manual](../datasheets/EhBASIC-manual.pdf). This chapter covers
this machine. The machine-specific code is `6502/basic/min_mon.s`.

## Saving your programs

Your programs are kept on the SD card. Type in this one:

```basic
10 PRINT "HELLO"
20 GOTO 10
```

To save it, give it a name of up to 8 letters:

```basic
SAVE "HELLO"
```

`Ready` means it is on the card, as `HELLO.BAS`. Now clear the memory, and get
the program back:

```basic
NEW
LOAD "HELLO"
LIST
```

| Type | To |
| --- | --- |
| `SAVE "HELLO"` | Save the program. If there is a `HELLO.BAS` already, it is replaced |
| `LOAD "HELLO"` | Load it. The program in memory is replaced |
| `LOAD "$"` | See the names of the files. The program in memory stays |

The files go in the folder you were in when you typed `basic`. In the shell,
`basic hello` starts BASIC with the program loaded: type `RUN` to run it.

`LOAD "$"` shows all the files in the folder, also those that aren't BASIC
programs. A name that ends in `/` is a folder:

```
LOAD "$"
HELLO.BAS       GAME.BAS        NOTES.TXT       BIN/

Ready
```

To delete or rename a file, go to the shell.

> **Note:** `cat` and `edit` can't show these files: use `LIST` in BASIC.

| BASIC says | Do this |
| --- | --- |
| `No SD card` | Insert the card, then type the command again. Your program is still there |
| `No such file or folder` | Check the name with `LOAD "$"` |
| `There's no program to save` | Type a program in, or load one, first |
| `Names are up to 8 letters, a dot and 3 more` | Use a shorter name |
| `That's not a BASIC program` | `LOAD` only takes files that `SAVE` made |
| `That program is damaged` | The file is broken. Memory is now empty |
| `The file's folder isn't on this card…` | Put the first card back, or go back to the shell and start BASIC again |

## Going back to the shell

```basic
CALL 752
```

Or press reset. Either way the program in memory is gone, so save it first.

## Reset

At reset BASIC:

1. sets the VIA: the keyboard's interrupt (CA1), port B input, port A
   output, except PA4 (the SD card's data) and PA7 (the keyboard's);
2. sets the stack pointer and clears decimal mode;
3. sets the ACIA to 19,200 baud, 8N1, no interrupts;
4. resets the graphics card's display, as the monitor does
   ([The monitor](05-monitor.md#reset));
5. enables interrupts;
6. copies its I/O vectors and interrupt code to page 2;
7. starts BASIC, which sizes RAM itself and prints the free bytes.

> **Note:** BASIC says `31999 Bytes free`, but `SAVE` and `LOAD` need 1.5 KB of
> that. `PRINT FRE(0)` shows what is left: about 30,400 bytes.

## Input and output

| | |
| --- | --- |
| Input | PS/2 keyboard and serial port |
| Output | Serial port and screen |
| Case | Input is converted to capitals. Keywords and variable names are capitals |
| Line end | LF is converted to CR |
| Break | Ctrl+C stops a running program |
| `LOAD`, `SAVE` | Files on the SD card ([Saving your programs](#saving-your-programs)) |

> **Note:** the keyboard holds one key. A key typed before BASIC reads the
> previous one replaces it. Send long text through the serial port, with a
> delay between characters.

## Memory

| Range | Use |
| --- | --- |
| `$0000–$00FF` | BASIC zero page (most of it) |
| `$0100–$01FF` | Stack |
| `$0200–$0202` | Ctrl+C flag and state |
| `$0203–$020C` | Vectors: Ctrl+C check, input, output, load, save |
| `$020D–$024C` | IRQ and NMI code |
| `$024D–$0294` | Input line |
| `$0295` | Key flag: bit 7 set when a key is waiting |
| `$0296` | Waiting key |
| `$0297–$029A` | Keyboard |
| `$02A0–$02D5` | `SAVE` and `LOAD` |
| `$02F0–$02FD` | `CALL 752` |
| `$0300–$79FF` | Program, variables, arrays, strings |
| `$7A00–$7FFF` | `SAVE` and `LOAD` |

## Hardware access

`PEEK(a)`, `POKE a, v`, `DEEK(a)` and `DOKE a, v` reach every address.
Numbers may be decimal or `$` hex.

| Device | Address | Decimal |
| --- | --- | --- |
| VIA port B (free) | `$8000` | 32768 |
| VIA port A | `$8001` | 32769 |
| ACIA data | `$8400` | 33792 |
| Graphics card console | `$8800` | 34816 |
| Graphics card address | `$8801` | 34817 |
| Graphics card data | `$8802` | 34818 |
| Graphics card IRQ_ACK | `$8803` | 34819 |

EhBASIC statements and functions that are useful with the hardware:

| Statement or function | Function |
| --- | --- |
| `DOKE a, v`, `DEEK(a)` | Write, read a 16-bit word |
| `CALL a` | Run machine code at *a*; it ends with `RTS` |
| `USR(x)` | Call machine code with a number |
| `HEX$(n)`, `BIN$(n)` | Number to hex, binary text |
| `BITSET a, b`, `BITCLR a, b`, `BITTST(a, b)` | Set, clear, test bit *b* of address *a* |
| `WAIT a, m` | Wait until `PEEK(a) AND m` is not 0 |
| `ON IRQ n`, `ON NMI n`, `IRQ ON`, `IRQ OFF`, `RETIRQ` | Interrupt handlers in BASIC |

### Examples

Escape codes on the screen ([The text console](../graphics-card/10-console.md)):

```basic
10 PRINT CHR$(27);"[2J";        : REM clear the screen
20 PRINT CHR$(27);"[31m";"RED"   : REM red text
```

Console background (palette entry 4, video address `$1F008`) to red
(`$0F00`):

```basic
10 POKE 34817,1 : POKE 34817,240 : POKE 34817,8 : REM address $1F008
20 POKE 34818,0 : POKE 34818,15                 : REM colour $0F00
```

A buzz on the speaker (PA0):

```basic
10 FOR I = 1 TO 200
20 POKE 32769,1 : POKE 32769,0
30 NEXT I
```

### Machine code

Place a routine where BASIC does not use it: lower the top of BASIC's
memory, or load it at a fixed address in the shell first, then type `basic`
(RAM is kept). Run it with `CALL`.

## Interrupts

`$FFFE` points at code in page 2 (`IRQ_vec`, `$020D`) that:

1. takes one bit from the keyboard. When a key is complete, it puts it in
   `$0296` and sets bit 7 of `$0295`;
2. sets EhBASIC's interrupt flag (for `ON IRQ`), for a key and for any
   interrupt that isn't the keyboard's.

The code is in RAM, so a machine-code
routine can patch it to check other sources first.
