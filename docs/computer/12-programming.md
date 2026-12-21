# 12. Programming in assembly

Programs are 65C02 assembly, assembled with **ca65** and linked with
**ld65** from [cc65](https://cc65.github.io/). They load at **`$0400`** and
start at their first byte. Installing the tools:
[Building and flashing](../appendix/f-building.md#tools).

## A first program

```asm
; greet.s: print a message, then return to the monitor
.setcpu "65C02"
.import ECHO

.segment "CODE"
start:  ldx #0
@next:  lda message,x
        beq @done
        jsr ECHO                ; monitor routine: serial port and screen
        inx
        bra @next
@done:  jmp ($FFFC)             ; restart the monitor

message: .byte $0D, "HELLO FROM $0400", $0D, 0
```

Save it as `6502/programs/greet.s` and build:

```bash
make programs
```

`6502/programs/Makefile` assembles every `.s` file in the folder and links
each with `program.cfg` and the ROM symbols (`6502/boot/generated/rom_defs.o`)
into a `.bin`. By hand, in `6502/`:

```bash
ca65 --cpu 65C02 programs/greet.s -o greet.o
```

```bash
ld65 -C programs/program.cfg -o greet.bin greet.o boot/generated/rom_defs.o
```

Load and run it with `waz.py` ([Loading a program](05-monitor.md#loading-a-program-over-the-serial-port))
or the emulator's **Load binary…**.

## Linker config

`6502/programs/program.cfg`:

| Segment | Address | In the file | Notes |
| --- | --- | --- | --- |
| `ZEROPAGE` | `$00–$FF` | No | Names only |
| `CODE` | `$0400` up | Yes | First: the program starts at its first byte |
| `RODATA`, `DATA` | After `CODE` | Yes | |
| `BSS` | After the program | No | Not cleared |
| `VECTORS` | `$FFFA` | No | Unused by programs |

> **Note:** put the entry point, or a `jmp` to it, first in `CODE`.

ld65 warns that `VECTORS` is missing. The warning is harmless.

## Calling the ROM

Building the monitor writes `6502/boot/generated/rom_defs.s`, with an
`.export` for every label and constant in the monitor ROM. Programs
`.import` what they use:

```asm
.import ECHO, PRBYTE, keyboard, GETLINE, irq_vector, irq
.importzp HAS_KEY_DATA
.import VIA_PORTA, VIA_DDRA, ACIA_DATA, ACIA_STATUS
```

| Symbols | Function |
| --- | --- |
| `ECHO`, `OUTCH`, `PRBYTE`, `PRHEX` | Output ([routines](05-monitor.md#the-monitors-routines)) |
| `keyboard`, `HAS_KEY_DATA`, `kb_buffer`, `kb_rptr`, `kb_wptr` | Keyboard buffer |
| `GETLINE` | Monitor prompt |
| `irq_vector`, `irq` | IRQ vector and the ROM's handler |
| `acia_delay`, `speaker_beep` | Serial delay, beep |
| `VIA_*`, `ACIA_*` | Register addresses |

> **Note:** these are monitor ROM addresses. They are invalid with the
> BASIC ROM selected, and they move when `boot.s` changes: rebuild programs
> after rebuilding the ROM.

## Memory rules

| Use | Range | Notes |
| --- | --- | --- |
| Program and data | `$0400–$7FFF` | 31 KB |
| Zero page | `$30–$FF` | `$00–$2F` belong to the monitor |
| Stack | `$0100–$01FF` | Shared with the monitor |
| Pages 2 and 3 | — | Monitor input line, `irq_vector`, keyboard buffer |

A program started with `R` is entered by `JMP`. End it with `jmp ($FFFC)`
or `jmp GETLINE`, not `RTS`.

## Interrupts

The monitor starts programs with interrupts enabled; its handler fills the
keyboard buffer. A program that enables another interrupt source either:

- installs its own handler in `irq_vector` and passes VIA interrupts on to
  `irq` ([Your own interrupt handler](05-monitor.md#your-own-interrupt-handler)); or
- disables interrupts (`SEI`) and polls, or waits with `WAI`. With `WAI`,
  disable VIA interrupts too (`LDA #$7F`, `STA VIA_IER`).

## Debugging

| Where | How |
| --- | --- |
| Emulator | Breakpoints, single step and memory view in the **Debugger** tab. Get addresses from a map file: `ld65 -m map.txt …` |
| Board | Print values with `PRBYTE`; examine memory with the monitor after a reset (RAM is kept) |

The beep at reset shows that the monitor started.
