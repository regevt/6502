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
@done:  rts                     ; back to the monitor prompt

message: .byte $0D, "HELLO FROM $0400", $0D, 0
```

Save it as `6502/programs/greet.s` and build:

```bash
make programs
```

`6502/programs/Makefile` assembles every `.s` file in the folder and links
each with `program.cfg`, the ROM symbols (`6502/boot/generated/rom_defs.o`)
and the hardware library ([The hardware library](#the-hardware-library))
into a `.bin`, and a `.prg` for the SD card. By hand, in `6502/`:

```bash
ca65 --cpu 65C02 programs/greet.s -o greet.o
```

```bash
ld65 -C programs/program.cfg -o greet.bin greet.o boot/generated/rom_defs.o
```

Copy `greet.prg` to an SD card and type `run greet.prg` in the shell
([Running a program from the card](05-monitor.md#running-a-program-from-the-card)),
load and run it with `waz.py` ([Loading a program](05-monitor.md#loading-a-program-over-the-serial-port))
or the emulator's **Load binary…**.

## The assembler on the computer

The shell's `asm` assembles a program without a PC: see
[Writing a program on the computer](05-monitor.md#writing-a-program-on-the-computer).
It understands a part of ca65's language, so the same file also works on the PC.

| Write | For |
| --- | --- |
| `start:` | A label |
| `@next:` | A label for use between two normal labels. You can use the name again after the next one |
| `SIZE = 20` | A name for a number. Define it above the lines that use it |
| `$2A`, `%101010`, `42`, `'*'` | Numbers: hex, binary, decimal, a character |
| `table + 2`, `end - start` | Adding and subtracting |
| `<table`, `>table` | The low byte, the high byte |
| `*` | The address of this instruction |
| `; text` | A comment |

| Directive | Does |
| --- | --- |
| `.org $2000`, `* = $2000` | Sets the program's address. Without it, `$0400` |
| `.byte 1, $2A, "text"` | Puts bytes and text in the program |
| `.asciiz "text"` | Text with a 0 at the end |
| `.word start, 1000` | 2-byte numbers, low byte first |
| `.res 20`, `.res 20, $FF` | 20 bytes of 0, or of `$FF` |

All the 65C02's instructions work, also `rmb0`, `bbs7`, `wai` and `stp`.
There are no macros, `.include`, `.if`, brackets in sums, or `:` labels
without a name.

These names are known already; you don't need `.import`:

| | |
| --- | --- |
| Printing | `OUTCH`, `ECHO`, `PRBYTE`, `PRHEX`, `print_str`, `print_inline`, `shell_newline` |
| Keyboard | `get_char`, `keyboard`, `HAS_KEY_DATA` |
| Back to the prompt | `shell_return` (shell), `GETLINE` (monitor) |
| Sound, time | `speaker_beep`, `acia_delay` |
| Interrupts | `irq`, `irq_vector` |
| Memory, chips | `IN`, `VDP_BASE`, the `VIA_` names in [The VIA](07-via.md), `ACIA_DATA`, `ACIA_STATUS`, `ACIA_COMMAND`, `ACIA_CONTROL` |

Your own zero-page variables can go at `$30–$FF`.

> **Note:** assemble your programs again after a new ROM: its routines may
> have moved.

## Linker config

`6502/programs/program.cfg`:

| Segment | Address | In the file | Notes |
| --- | --- | --- | --- |
| `ZEROPAGE` | `$00–$FF` | No | Names only |
| `CODE` | `$0400` up | Yes | First: the program starts at its first byte |
| `RODATA`, `DATA` | After `CODE` | Yes | |
| `BSS` | After the program | No | Not cleared |
| `VECTORS` | `$FFFA` | No | Unused by programs |

> **Note:** put the entry point, or a `jmp` to it, first in `CODE`. A
> file `.include`d before it puts its own code first.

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
| `shell_return` | Back to the shell |
| `irq_vector`, `irq` | IRQ vector and the ROM's handler |
| `acia_delay`, `speaker_beep` | Serial delay, beep |
| `VIA_*`, `ACIA_*` | Register addresses |

The routines listed in [Appendix A](../appendix/a-computer-reference.md#rom-routines)
have fixed addresses: a program that uses only those keeps working when the ROM
changes.

> **Note:** any other routine you import from `boot.s` moves when the ROM
> changes: rebuild the program then. None of them work with the BASIC ROM
> selected.


## The hardware library

Drivers for hardware the ROM does not handle are assembled on their own
into `6502/programs/hardware.lib`. A program `.import`s what it uses, and
ld65 takes a module from the library only when a program imports one of its
names; other programs do not grow.

| Module | Source | What it does |
| --- | --- | --- |
| SD card | `6502/boot/hardware/SD.s` | Reads and writes the files and folders of a FAT16 card, and single blocks |
| Console | `6502/boot/utils/console.s` | Prints strings, and numbers in decimal and hex |

### Printing a file from the SD card

```asm
.import sd_init, fat_mount, dir_open_root, fat_find, file_open, file_read
.import print_io_text

  jsr sd_init           ; wake the card
  bcs failed
  jsr fat_mount         ; find the files on it
  bcs failed
  jsr dir_open_root     ; look in the top folder
  lda #<name
  ldx #>name
  jsr fat_find          ; find the file
  bcs failed
  jsr file_open
  bcs failed
next:
  jsr file_read         ; the next 512 bytes of the file
  bcs done              ; no more
  jsr print_io_text     ; print them
  bra next
done:
failed:
  rts

name: .asciiz "waz.txt"
```

Every routine answers with the carry flag:

| Carry | Meaning |
| --- | --- |
| Clear | It worked |
| Set | It didn't. A says why: 0 = no more (end of the folder or file), 1 = no card, 2 = read failed, 3 = write failed, 4 = not FAT16, 5 = name not found, 6 = a folder, not a file, 7 = broken FAT, 8 = the name is already there, 9 = the card or the top folder is full, 10 = not a good name for a new file, 11 = read-only file, 12 and 13 = `fat_move`: the same file, a folder into itself, 14 and 15 = `dir_delete`: not empty, not a folder |

Names are 8.3 names (`README.MD`): for a file with a long name from a PC, its
short form (`MYFIRS~1.PRG`). Capitals and small letters count the same.

### Saving memory to a file

```asm
.import sd_init, fat_mount, dir_open_root, file_save, save_from, save_len

  jsr sd_init
  bcs failed
  jsr fat_mount
  bcs failed
  jsr dir_open_root     ; save in the top folder
  lda #<$5000           ; from $5000...
  sta save_from
  lda #>$5000
  sta save_from + 1
  lda #<256             ; ...256 bytes
  sta save_len
  lda #>256
  sta save_len + 1
  lda #<name
  ldx #>name
  jsr file_save
failed:
  rts

name: .asciiz "data.bin"
```

A file with the same name is replaced. A new name is 8.3 (`DATA.BIN`): up to
8 letters or digits, a dot and up to 3 more. It is stored in capitals.

### SD card routines

| Routine | Does |
| --- | --- |
| `sd_init` | Wakes the card |
| `fat_mount` | Finds the files on the card: call once, after `sd_init` |
| `dir_open_root` | Opens the top folder |
| `dir_next` | The next file or folder in the open folder: its name is in `fat_name`, its size in `file_size` (4 bytes), its attributes in `file_attr` ($10 = folder) |
| `fat_find` | Finds a name in the open folder: A/X = the name |
| `dir_open_entry` | Opens the folder `dir_next` or `fat_find` found (`..` goes back up) |
| `file_open` | Opens the file `dir_next` or `fat_find` found |
| `file_read` | Reads the file's next block into `io_buffer`; `file_bytes` = how many of its 512 bytes belong to the file |
| `dir_make` | Makes a folder in the open folder: A/X = the name |
| `file_create` | Makes an empty file: A/X = the name |
| `file_save` | Saves memory to a file: A/X = the name, `save_from` = the first address, `save_len` = how many bytes (2 bytes each) |
| `file_delete` | Deletes the file `dir_next` or `fat_find` just found |
| `fat_move` | Moves or renames the file or folder `fat_find` just found: `move_folder` = the first cluster of the folder it goes to (2 bytes, 0 = the top folder), A/X = its new name, or X = 0 to keep the name |
| `fat_copy` | Copies the file `fat_find` just found: `move_folder` and A/X as for `fat_move` |
| `dir_delete` | Deletes the empty folder `fat_find` just found |
| `sd_read_single_block`, `sd_write_single_block` | Read or write block `io_block_id` (4 bytes, low byte first) to or from `io_buffer` |
| `print_io_text` | Prints what `file_read` read, as text |
| `print_io_buffer` | Prints `io_buffer` as a hex dump |

The comments at the top of `SD.s` list everything it exports and how a
FAT16 card is laid out. `6502/programs/sd_test.s` tries every routine:
load it and run it to check a card. Set `WRITE_TEST = 1` in it to try the
routines that write as well.

### Console routines

```asm
.import print_inline, print_dec32, shell_newline

  jsr print_inline
  .byte "Size: ", 0
  lda #<size
  ldx #>size
  jsr print_dec32       ; the 4-byte number at size, in decimal
  jsr shell_newline
```

| Routine | Does |
| --- | --- |
| `print_inline` | Prints the string written after the `JSR` |
| `print_str` | Prints the string at A/X |
| `print_string` | Prints the string at `string_ptr` (zero page) |
| `print_dec32` | Prints the 4-byte number at A/X in decimal |
| `print_text` | Prints `text_len` bytes at A/X as text |
| `print_hex_dump` | Prints Y lines of 16 bytes at A/X as a hex dump |
| `hex_print_byte` | Prints A as two hex digits |
| `print_space` | Prints a space |
| `shell_newline` | Starts a new line |
| `get_char` | Waits for a key from the keyboard or the serial port: it comes back in A (Enter is $0D) |
| `check_char` | Checks for a key without waiting: carry set = a key, in A; carry clear = no key |

Strings end with a 0 byte (`.asciiz`, or `.byte "text", 0`).

### Reading keys

```asm
.import check_char, OUTCH

loop:
  jsr check_char
  bcc nothing           ; no key: carry on with other work
  jsr OUTCH             ; a key: show it
nothing:
  bra loop
```

`get_char` waits until a key is pressed. Neither routine shows the key:
print it with `OUTCH` if you want it on the screen.

To add a module, add its source to `LIB_SOURCES` in
`6502/programs/Makefile` and `.export` its routines.

## Memory rules

| Use | Range | Notes |
| --- | --- | --- |
| Program and data | `$0400–$7FFF` | 31 KB. Your variables (`BSS`) follow the program. The shell uses `$7A00–$7EDF` at its prompt: data you want to keep after your program ends goes below it |
| Zero page | `$00–$23`, `$30–$FF` | `ZEROPAGE` variables start at `$00`. The monitor's `$02` and `$24–$2C`, and the shell's `$10–$1D`, are free while your program runs, but they change at the prompt |
| Zero page, never | `$2D–$2F` | Keyboard pointers: the keyboard interrupt changes them |
| Stack | `$0100–$01FF` | Shared with the monitor |
| Spare | `$0280–$0296`, `$029A–$02FD` | 123 bytes nothing else uses while your program runs |
| Monitor input line | `$0200–$027F` | Free while your program runs; the monitor uses it at the prompt |
| Page 2, never | `$0297–$0299`, `$02FE–$02FF` | The keyboard interrupt changes them; `irq_vector` |
| Page 3, never | `$0300–$03FF` | Keyboard buffer: the keyboard interrupt writes it |

RAM starts random: give every variable its first value yourself.

`R` calls a program with `JSR`: `RTS` at the end returns to the monitor
prompt, if the stack is back as it was at the start. A program started with
`run`, from VS Code or from the emulator returns to the shell. Otherwise end with
`jmp shell_return` or `jmp GETLINE` ([Returning to the monitor](05-monitor.md#returning-to-the-monitor)).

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
| VS Code | Breakpoints in the `.s` file, step by source line, registers, watch, memory: F5 builds the program and runs it in the emulator ([Debugging in VS Code](../appendix/g-emulator.md#debugging-in-vs-code)) |
| Emulator | Breakpoints, single step and memory view in the **Debugger** tab, with the program's labels and source lines ([Debugging with symbols](../appendix/g-emulator.md#debugging-with-symbols)) |
| Board | Print values with `PRBYTE`; examine memory with the monitor after a reset (RAM is kept) |

The beep at reset shows that the ROM started.
