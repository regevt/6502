# I. The computer

A W65C02 computer with 32 KB of RAM, 16 KB of ROM, a W65C22 VIA and a
W65C51 ACIA, on Michael Billington's
[6502 computer](https://github.com/mike42/6502-computer) board. It has a
PS/2 keyboard, a serial port, a sound chip, an SD card socket and the
[graphics card](../graphics-card/README.md). The ROM holds a shell with a
Wozmon-style monitor, and Enhanced BASIC, selected with a switch.

| # | Chapter | Contents |
| --- | --- | --- |
| 1 | [Specifications](01-specifications.md) | Parts, block diagram, specifications |
| 2 | [Getting started](02-getting-started.md) | Switches, connecting a terminal, first commands |
| 3 | [Memory map](03-memory-map.md) | Address map, decoding, RAM use |
| 4 | [CPU, reset and interrupts](04-cpu.md) | The W65C02S, clock, reset, vectors, IRQ and NMI |
| 5 | [The shell and the monitor](05-monitor.md) | Files on the SD card, the text editor, monitor commands, loading programs, ROM routines, the IRQ vector |
| 6 | [BASIC](06-basic.md) | EhBASIC on this machine: memory, I/O, interrupts |
| 7 | [The VIA](07-via.md) | W65C22 registers, port pins, timers |
| 8 | [The serial port](08-serial.md) | W65C51 registers, line settings, connecting a PC |
| 9 | [The keyboard](09-keyboard.md) | Connecting and testing it, key codes, reading keys |
| 10 | [Sound and the SD card](10-sound-and-sd.md) | The sound chip, SD card wiring and SPI |
| 11 | [The expansion connector](11-expansion.md) | J1 pinout, free I/O slots, adding devices |
| 12 | [Programming in assembly](12-programming.md) | Tools, linker config, calling the ROM, memory rules |
