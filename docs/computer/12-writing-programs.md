# 12. Writing programs

Programs are written in 65C02 assembly, assembled with **ca65** and linked
with **ld65** (both from the [cc65](https://cc65.github.io/) suite), and
loaded into RAM at **`$0400`**.

## The tools

| Tool | Install |
| --- | --- |
| ca65, ld65 | Ubuntu: `sudo apt install cc65`; Mac: `brew install cc65` |
| make | usually already there |
| python3 | for `waz.py` (`pyperclip` optional, for the clipboard) |
| node | for the [emulator](13-emulator.md) |
| minipro | for [flashing the EEPROM](04-rom.md#flashing-the-eeprom) |

## A first program

```asm
; greet.s: print a message on the VGA screen and the serial port, then
; return to the monitor.
.setcpu "65C02"
.import ECHO

.segment "CODE"
start:  ldx #0
@next:  lda message,x
        beq @done
        jsr ECHO                ; monitor routine: serial + VGA
        inx
        bra @next
@done:  jmp ($FFFC)             ; restart the monitor

message: .byte $0D, "HELLO FROM $0400", $0D, 0
```

Put it in `6502/programs/greet.s` and build everything there:

```bash
make -C programs
```

`6502/programs/Makefile` assembles every `.s` file in the folder and links each one
with `6502/programs/program.cfg` and the ROM's symbols, giving `greet.bin`. By hand:

```bash
ca65 --cpu 65C02 programs/greet.s -o greet.o
```

```bash
ld65 -C programs/program.cfg -o greet.bin greet.o boot/generated/rom_defs.o
```

`6502/programs/hello.s` in the project is a similar program that uses no ROM
routines at all, so it works with any ROM.

## The linker config

`6502/programs/program.cfg`:

| Segment | Goes to | Notes |
| --- | --- | --- |
| `ZEROPAGE` | `$00–$FF`, not in the file | names only; nothing is loaded |
| `CODE` | `$0400` onwards, in the file | **must come first**: the program starts with its first byte |
| `RODATA`, `DATA` | after `CODE`, in the file | |
| `BSS` | after the program, not in the file | uninitialised variables; not cleared |
| `VECTORS` | `$FFFA` (ROM) | not used by programs; ld65 warns that it's missing, which is fine |

The first byte of `CODE` is where `0400 R` jumps, so start the file with your
entry point (or a `jmp` to it, as `6502/programs/program.s` does).

## Calling the ROM

`make` in `6502/boot/` writes `6502/boot/generated/rom_defs.s`: an `.export` line for
every label and constant in the monitor ROM. Link your program with
`rom_defs.o` and `.import` what you need:

```asm
.import ECHO, PRBYTE, keyboard, HAS_KEY_DATA, GETLINE
.import VIA_PORTA, VIA_DDRA, ACIA_DATA, ACIA_STATUS
```

| Symbol | What |
| --- | --- |
| `ECHO`, `OUTCH`, `PRBYTE`, `PRHEX` | printing ([The monitor](05-monitor.md#the-monitors-routines)) |
| `keyboard`, `HAS_KEY_DATA`, `kb_buffer`, `kb_rptr`, `kb_wptr` | keyboard buffer |
| `GETLINE` | back to the monitor's prompt |
| `acia_delay`, `speaker_beep` | serial delay, beep |
| `VIA_*`, `ACIA_*` | register addresses |

These are **monitor ROM** addresses. They are wrong when the BASIC half is
selected, and they move whenever `boot.s` changes: rebuild programs after
rebuilding the ROM.

## Memory rules

| Use | Safe range | Notes |
| --- | --- | --- |
| Program and data | `$0400–$7FFF` | about 31 KB |
| Zero page | `$30–$FF` | `$00–$2F` belong to the monitor while it runs; the graphics manual uses `$80–$9F` |
| Stack | `$0100–$01FF` | shared with the monitor; set your own with `LDX #$FF`, `TXS` if you don't return with `RTS` |
| Page 2–3 | avoid | the monitor's input line and keyboard buffer |

Programs started with `R` are entered by `JMP`, not `JSR`: there's nothing to
`RTS` to. End with `jmp ($FFFC)` or `jmp GETLINE`.

## Interrupts in your program

The monitor leaves interrupts **on**, and its handler stores keys in the
buffer at `$0300`. That's fine as long as your program doesn't enable any
other interrupt source. If it does (a VIA timer, the graphics card), either:

- turn interrupts off (`SEI`) and poll, or wait with `WAI`; or
- turn all VIA interrupts off (`LDA #$7F`, `STA VIA_IER`) as well, if you use
  `WAI` for another source.

The monitor's handler can't be replaced: its vector is in ROM. See
[CPU, clock, reset and interrupts](03-cpu-clock-reset.md#interrupts).

## Getting the program onto the machine

| Way | How |
| --- | --- |
| Emulator | **Load binary…**, address `0400`, set PC, run ([The emulator](13-emulator.md)) |
| Serial, by hand | `python3 waz.py programs/greet.bin` makes monitor input (`waz.txt`); send it to the monitor ([The monitor](05-monitor.md#loading-a-program-over-the-serial-port)) |
| Typing | short programs: type the hex into the monitor (`0400: A9 41 ...`) |
| In ROM | add the code to `boot.s` and reflash (for routines you always want) |

## Debugging

- In the emulator: breakpoints, single-stepping and a memory view
  (**Debugger** tab). The debug files (`--debug-info`, `.dbg`) aren't loaded by
  the emulator, so use the addresses from `ld65 -m map.txt` (a map file).
- On the board: print values with `PRBYTE`, and look at memory with the monitor
  after a reset (RAM survives the reset button).
- The beep at reset is a quick sign that the monitor started.

## Bigger programs: C

cc65 also has a C compiler. It needs its own runtime set-up for this machine
(a linker config, start-up code, `putchar` that calls `ECHO`), which the
project doesn't have yet. For now, programs are assembly.
