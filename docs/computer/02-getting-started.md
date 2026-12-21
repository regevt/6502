# 2. Getting started

## Connections

| Connect | To |
| --- | --- |
| 7–12 V DC power supply | Barrel jack |
| VGA monitor, or a TV through SCART | Graphics card ([Connectors](../appendix/d-connectors.md)) |
| PS/2 keyboard | Keyboard adapter |
| USB-to-serial adapter (optional) | J6 ([The serial port](08-serial.md#connecting-a-pc)) |

The keyboard and the screen, and a terminal on the serial port, work at the
same time: everything typed on either is read, and all output goes to both.

## Choosing the ROM

Switch **SW2** selects which program the computer starts:

| SW2 | Starts |
| --- | --- |
| High | The monitor: examine and change memory, load and run programs ([The monitor](05-monitor.md)) |
| Low | Enhanced BASIC ([BASIC](06-basic.md)) |

Press **reset** (SW3) after changing SW2. RAM keeps its contents through a
reset, so a program loaded with the monitor is still there in BASIC.

## Switching on

Switch on with SW1. The screen turns blue with a white cursor.

**Monitor:** the speaker beeps and the monitor prints `\` and waits for a
line.

**BASIC:** BASIC prints the free memory and its name, then `Ready`.

## First steps with the monitor

Type each line and press Enter. Hex digits must be capitals.

```
C000
```

shows the byte at `$C000`. Store a short program at `$0400` and run it:

```
0400: A9 2A 8D 00 88 4C 00 04
0400 R
```

It writes `*` (`$2A`) to the screen (`$8800`) forever. Press reset to stop
it.

## First steps with BASIC

```basic
10 FOR I = 1 TO 10
20 PRINT I, I * I
30 NEXT I
RUN
```

Ctrl+C stops a running program.

## Loading a program from a PC

1. Connect a terminal at 19,200 baud, 8 data bits, no parity, 1 stop bit,
   with a 2 ms delay between characters ([The serial port](08-serial.md#connecting-a-pc)).
2. Start the monitor.
3. Turn the program into monitor input: `python3 6502/tools/waz.py program.bin`.
4. Send the resulting `waz.txt` from the terminal. The program loads at
   `$0400` and starts.

See [Loading a program](05-monitor.md#loading-a-program-over-the-serial-port).
