# 2. Getting started

## Connections

| Connect | To |
| --- | --- |
| 7–12 V DC power supply | Barrel jack |
| VGA monitor, or a TV through SCART | Graphics card ([Connectors](../appendix/d-connectors.md)) |
| PS/2 keyboard | J4, with two resistors ([The keyboard](09-keyboard.md#connecting-a-keyboard)) |
| USB-to-serial adapter (optional) | J6 ([The serial port](08-serial.md#connecting-a-pc)) |

The keyboard and the screen, and a terminal on the serial port, work at the
same time: everything typed on either is read, and all output goes to both.

## The shell and BASIC

The computer starts in the **shell**, where you work with the files on an SD
card ([The shell and the monitor](05-monitor.md)). To go to BASIC, type:

```
basic
```

To come back to the shell, type `CALL 752` in BASIC, or press **reset** (SW3).
Save your program first ([Saving your programs](06-basic.md#saving-your-programs)).

> **Note:** `basic` needs the [ROM switch chip](11-expansion.md#the-rom-switch).
> On a board without it, use switch **SW2**: high for the shell, low for
> BASIC. Press reset after changing it.

## Switching on

Switch on with SW1. The screen turns blue with a white cursor.

**Shell:** the speaker beeps, the screen says whether an SD card is ready,
and the shell prints `#` and waits for a command.

**BASIC:** BASIC prints the free memory and its name, then `Ready`.

## First steps with the shell

With a FAT16 card in the socket, type each line and press Enter:

```
ls
mkdir games
cd games
ls
cd ..
```

`ls` lists the files. Type `help` to see all the commands, and `help save` to
read about one of them.

Write a text file: type `edit hello.txt`, then a few lines. Press Ctrl+S to
save and Ctrl+Q to quit, and print it with `cat hello.txt`.

`edit`, `asm` and `help save` need files in the card's folder `bin`:
[The bin folder](05-monitor.md#the-bin-folder).

More in [The shell](05-monitor.md#the-shell), [The editor](05-monitor.md#the-editor) and
[Writing a program on the computer](05-monitor.md#writing-a-program-on-the-computer).

## First steps with the monitor

Type `mon` in the shell. The monitor prints `\` and waits for a line.

Press Caps Lock: the monitor reads capitals only. Type each line and press
Enter.

```
C000
```

shows the byte at `$C000`. Store a short program at `$0400` and run it:

```
0400: A9 2A 8D 00 88 4C 00 04
0400 R
```

It writes `*` (`$2A`) to the screen (`$8800`) forever. Press reset to stop
it and return to the shell.

## First steps with BASIC

```basic
10 FOR I = 1 TO 10
20 PRINT I, I * I
30 NEXT I
RUN
```

Ctrl+C stops a running program.

## Loading a program from a PC

**With an SD card:** copy the program's `.prg` file to the card, put the card
in the computer, and type `run program.prg` in the shell.

**Over the serial port:**

1. Connect a terminal at 19,200 baud, 8 data bits, no parity, 1 stop bit,
   with a 2 ms delay between characters ([The serial port](08-serial.md#connecting-a-pc)).
2. Type `mon` in the shell to start the monitor.
3. Turn the program into monitor input: `python3 6502/tools/waz.py program.bin`.
4. Send the resulting `waz.txt` from the terminal. The program loads at
   `$0400` and starts.

See [Loading a program](05-monitor.md#loading-a-program-over-the-serial-port).
