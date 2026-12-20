# The computer

This part describes the whole machine: what is on the board, where everything
sits in memory, how the chips are wired, what the ROM does, and how to get
your own programs onto it.

The board is Michael Billington's
[6502 computer](https://github.com/mike42/6502-computer) PCB, built with a
WDC W65C02 CPU, 32 KB of RAM, a 32 KB EEPROM, a W65C22 VIA and a W65C51
ACIA. On top of that this machine has:

- a PS/2 keyboard through an ATmega328P PS/2-to-ASCII adapter on the VIA,
- a Raspberry Pi Pico VGA card on the data bus (the
  [graphics card](../graphics-card/README.md)),
- an SD card socket on the VIA (work in progress),
- a speaker on a VIA pin,
- a Wozmon-style monitor and EhBASIC in ROM, chosen with a switch.

## Chapters

| # | Chapter | What's in it |
| --- | --- | --- |
| 1 | [Overview](01-overview.md) | The parts, a block diagram, the specifications |
| 2 | [Memory map and address decoding](02-memory-map.md) | Where RAM, ROM and I/O are, and the logic that decides |
| 3 | [CPU, clock, reset and interrupts](03-cpu-clock-reset.md) | The W65C02's pins, the oscillator, the reset circuit, the IRQ and NMI lines |
| 4 | [The ROM](04-rom.md) | The two ROM halves, the switch, building and flashing |
| 5 | [The monitor](05-monitor.md) | Using the Wozmon-style monitor: examine, change, run |
| 6 | [BASIC](06-basic.md) | EhBASIC: starting it, memory, keyboard and screen |
| 7 | [The VIA](07-via.md) | The W65C22: registers, what each port pin is used for, timers |
| 8 | [The serial port](08-serial.md) | The W65C51 ACIA, its transmit bug, connecting a terminal |
| 9 | [The keyboard](09-keyboard.md) | PS/2 → ATmega328P → VIA port B, the IRQ handlers, key codes |
| 10 | [Sound and the SD card](10-sound-and-sd.md) | The speaker pin, the SD card wiring and test program |
| 11 | [The expansion connector](11-expansion.md) | J1's pinout, the free I/O slots, adding your own devices |
| 12 | [Writing programs](12-writing-programs.md) | Tool chain, memory rules, calling the ROM, getting programs onto the machine |
| 13 | [The emulator](13-emulator.md) | Running the whole computer on a PC |
| 14 | [Known issues](14-known-issues.md) | Bugs and loose ends found while writing this book |
| A | [Reference](15-reference.md) | Every address on one page, datasheets |
| B | [65C02 instruction set](16-instruction-set.md) | The instructions, by group |
