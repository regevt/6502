# 5. The shell and the monitor

The computer starts in the **shell**: you type commands to
work with the files on an SD card. The command `mon` starts the **monitor**,
which examines and changes memory and runs programs.

## The shell

After a reset the screen shows whether the card is ready, then the prompt:

```
SD card: ready
#
```

Type a command and press Enter. Capitals and small letters count the same.

| Type | To |
| --- | --- |
| `ls` | List the current folder |
| `cat notes.txt` | Print a text file, a page at a time |
| `edit notes.txt` | Write or change a text file: [The editor](#the-editor) |
| `asm hello.s` | Assemble a program: [Writing a program](#writing-a-program-on-the-computer) |
| `cd games` | Go into the folder `games` |
| `cd ..` | Go back up one folder |
| `cd` | Go back to the top folder |
| `mkdir games` | Make a folder |
| `touch notes.txt` | Make an empty file |
| `rm notes.txt` | Delete a file |
| `rmdir games` | Delete an empty folder |
| `cp notes.txt copy.txt` | Copy a file: [Copying](#copying) |
| `mv notes.txt old.txt` | Rename a file or a folder |
| `mv notes.txt games` | Move it into the folder `games`: [Moving and renaming](#moving-and-renaming) |
| `save game.prg 0400 1F0` | Save memory to a file: from `$0400`, `$1F0` bytes |
| `load game.prg` | Load a program into memory, where it belongs |
| `load game.prg 2000` | Load it at `$2000` |
| `game` | Start the program `game.prg`: [Running a program](#running-a-program-from-the-card) |
| `run game.prg` | The same |
| `run` | Start the last one loaded again |
| `echo hello` | Print `hello` |
| `help` | List the commands |
| `help save` | Show how to use `save`: [Help](#help) |
| `mon` | Start the monitor. Type `Q` to come back to the shell |
| `basic` | Start [BASIC](06-basic.md). Type `CALL 752` to come back to the shell |
| `basic game` | Start BASIC with the program `game.bas` loaded |

When `cat` or `ls` has filled the screen it waits: press **Enter** for the next
page, or **q** to stop.

Press **↑** to get your last command back, and again for the ones before it, up
to 4. Press **↓** to go the other way. You can change the line before you press
Enter.

Press **Tab** to save typing. Type the start of a command or a file name, and
Tab types the rest:

| Type | You get |
| --- | --- |
| `mk` Tab | `mkdir` |
| `cat no` Tab | `cat noTES.TXT` (capitals don't matter) |
| `cd g` Tab | `cd gAMES` |
| `help sa` Tab | `help save` |

If more than one name fits, Tab types the part they share. Press it again to
see them all.

Try it: make a folder, go into it, and save the first 256 bytes of the ROM
in a file.

```
# mkdir games
# cd games

# save rom.bin C000 100
# ls
.  <folder>
..  <folder>
ROM.BIN  256 bytes
```

### The bin folder

The folder `bin` in the card's top folder holds the computer's own files. You
can add programs of your own that you want to start from any folder.

| File | Needed for |
| --- | --- |
| `edit.prg` | `edit` |
| `asm.prg` | `asm`, and Ctrl+R in the editor |
| `help.txt` | `help` and a command, such as `help save` |

To set up a new card on a PC: type `make programs`, make the folder `bin` on
the card, and copy the three files into it from `6502/programs/`.

> **Note:** don't rename or move `bin` or the files in it: the commands
> above stop working until you put them back.

### Help

`help` lists the commands. `help` and a command shows more. That text is in
the file `help.txt`, in [the bin folder](#the-bin-folder).

You can add help for your own programs. Type `cd bin`, then `edit help.txt`.
Add a line with `=` and the name, then the text:

```
=game
game    My first game

  run game.prg
```

Now `help game` shows it. Write the name after `=` in small letters.

### Moving and renaming

`mv` takes two names. If the second one is a folder, the first goes into it.
If not, the second is the new name:

| Type | To |
| --- | --- |
| `mv notes.txt old.txt` | Give `notes.txt` the name `old.txt` |
| `mv notes.txt games` | Move `notes.txt` into the folder `games` |
| `mv notes.txt games/old.txt` | Both at once |
| `mv notes.txt ..` | Move it up one folder |
| `mv notes.txt /` | Move it to the top folder |
| `mv games/notes.txt .` | Bring it from `games` to the current folder |
| `mv games toys` | Rename the folder `games`, or move it into `toys` if there is one |

> **Note:** if there is a file with the new name already, `mv` replaces it
> without asking.

### Copying

`cp` works like `mv`, but the old file stays:

| Type | To |
| --- | --- |
| `cp notes.txt copy.txt` | Make a copy with another name |
| `cp notes.txt games` | Make a copy in the folder `games` |
| `cp games/notes.txt .` | Copy it from `games` to the current folder |

It copies files, not folders. A file with the new name is replaced without
asking. Big files take a while: wait for the `#`.

### Running a program from the card

1. Copy the program's `.prg` file to the card on a PC. In the emulator, use
   the [SD card tab](../appendix/g-emulator.md#the-sd-card-tab).
2. Type `ls` to see that it is there.
3. Type its name:

```
# sd_test
```

The shell looks for `sd_test.prg` in the current folder, then in
[the bin folder](#the-bin-folder). Put a program in `bin` to start it from any
folder. `run sd_test.prg` works too, but only in the current folder. Use it if
your program has the same name as a command, such as `ls.prg`.

When the program ends you are back in the shell, in the top folder. If it
doesn't end by itself, press reset.

> **Note:** programs use the memory from `$0400` to `$79FF`, and so does `load`.

> **Note:** if an old `.prg` stops the computer, press reset and assemble it
> again, such as `asm hello.s`. Programs assembled before the ROM had
> [fixed addresses](../appendix/a-computer-reference.md#rom-routines) need this once.

**.prg files:** as on the Commodore 64, a `.prg` file starts with the address
it belongs at, 2 bytes, low byte first. `save` writes the address if the name
ends in `.prg`, and `load` and `run` use it. Any other file is only the bytes,
and loads at `$0400` if you don't give an address.

### Writing a program on the computer

`asm` turns a source file into a program. It needs the file `asm.prg` in
[the bin folder](#the-bin-folder).

1. Type `edit hello.s` and write this program:

```asm
start:  ldx #0
@next:  lda text,x
        beq @done
        jsr OUTCH
        inx
        bne @next
@done:  rts

text:   .byte "Hello!", $0D, $0A, 0
```

2. Press **Ctrl+R**. The editor saves the file, makes `hello.prg` and runs it:

```
Assembling...
hello.prg  23 bytes at 0400
Hello!

Press a key to go back to the editor
```

3. Press a key. You are back in the editor, where you were.

If something is wrong, the program doesn't start. The cursor goes to the line
with the mistake, and the bottom row says what it is:

```
 Line 4: Unknown label: OUTCHH
```

> **Note:** if the program doesn't end, press reset. Then type `edit hello.s`
> to go on.

You can also do it from the shell. `asm` makes the program and `run` starts it:

```
# asm hello.s
hello.prg  23 bytes at 0400
# run hello.prg
Hello!
```

What you can write is in [The assembler](12-programming.md#the-assembler-on-the-computer).

> **Note:** `asm` replaces a `.prg` file that has the same name, and a program
> you had loaded is lost.

### The editor

`edit` and a name opens a text file on the whole screen. If there is no file
with that name, you start a new one. The editor is on the card: `edit` needs
the file `edit.prg` in [the bin folder](#the-bin-folder).

```
# edit notes.txt
```

```
 notes.txt *                                             Line 2, Col 17
 1  Buy a new PCB
 2  Fix the keyboard
 3  This is a long line that goes on past the edge of the screen, so it continue
    s on the next row, without a number




 ^S Save  ^Q Quit  ^F Find  ^N Next  ^G Go to  ^X Cut  ^C Copy  ^V Paste
```

Type your text, and press Enter at the end of a line. The `*` after the name
means there are changes you haven't saved. `^S` in the bottom row means: hold
**Ctrl** and press **S**.

| Press | To |
| --- | --- |
| ← → ↑ ↓ | Move the cursor |
| Backspace | Delete the character before the cursor |
| Tab | Type 2 spaces |
| Ctrl+S | Save |
| Ctrl+Q | Quit, back to the shell |
| Ctrl+A, Ctrl+E | Go to the start, the end of the line |
| Ctrl+U, Ctrl+D | Go up, down a page |
| Ctrl+G | Go to a line: type its number and press Enter |
| Ctrl+F | Find: type what to look for and press Enter. Capitals and small letters count the same |
| Ctrl+N | Find the next one |
| Ctrl+R | Save, assemble and run the program (`.s` and `.asm` files) |
| Ctrl+X | Cut the line |
| Ctrl+C | Copy the line and go to the next one |
| Ctrl+V | Paste the lines above the cursor's line |

**Programs:** a file whose name ends in `.s` or `.asm` is shown on black, with
colours:

| Colour | For |
| --- | --- |
| Light blue-green | Instructions |
| Yellow | Labels and other names, also where you use them |
| Blue | Numbers |
| Green | Text in quotes |
| Pink | Directives, such as `.byte` |
| Grey | Comments |

Press **Ctrl+R** to run it: see
[Writing a program on the computer](#writing-a-program-on-the-computer).

**Move several lines:** press Ctrl+X once for each line, go to the new place,
and press Ctrl+V.

**Quit:** if there are changes, the editor asks `Save changes?`. Press **Y** to
save them, **N** to throw them away, or **Esc** to go on editing. Esc also
cancels Find and Go to.

**Long files:** a file can have up to 24,320 bytes. The biggest ones take
about 10 seconds to open or save.

> **Note:** the editor uses the memory from `$0400` to `$79FF`. A program or
> data you loaded there is lost, so `save` it first.

> **Note:** the real board's keyboard adapter must send `$1C` for ←. If ←
> deletes a character instead of moving, its firmware still sends `$08`.

### Names and messages

> **Note:** `rm` deletes at once, without asking. `save`, `mv` and `cp` replace a file
> that has the same name. Keep a copy of a card that matters.

New names have up to 8 letters or digits, and can end in a dot and up to 3
more: `NOTES.TXT`. They are stored in capitals.

A file from a PC can have a longer name. The computer then uses its short
form: `ls` shows `my first game.prg` as `MYFIRS~1.PRG`. Type that name to use
it.

> **Note:** if you move or rename such a file with `mv`, the long name is gone
> on the PC, too. What is in the file stays the same.

| The shell says | Do this |
| --- | --- |
| `No SD card` | Insert a card, then type the command again |
| `The card isn't FAT16` | Format the card as FAT16 on a PC |
| `No such file or folder` | Check the name with `ls` |
| `That name is already there` | Choose another name |
| `Names are up to 8 letters, a dot and 3 more` | Choose a shorter name, without spaces |
| `That's a folder` | Use `rmdir` to delete it. `cp` copies files only |
| `That's a file: use rm` | `rmdir` deletes folders only |
| `Only an empty folder, and not the one you are in` | Delete the files in it first, or type `cd ..` |
| `Command not found` | Check the name. For a program, check that its `.prg` is in this folder or in `bin` |
| `It's already there, with that name` | Check both names: they are the same file |
| `A folder can't go into itself` | Choose a place outside the folder |
| `It doesn't fit: use memory from 0400 to 79FF` | Load it at a lower address, or make the program smaller |
| `Copy asm.prg to the card's bin folder first`, `Copy edit.prg…`, `Copy help.txt…` | Copy the file into [the bin folder](#the-bin-folder) on a PC |
| `This asm.prg is for another ROM`, `This edit.prg…` | Copy the new file into `bin` on the card |
| `Nothing loaded` | Type `run` with a name |
| `That file is empty` | Copy the file to the card again |
| `That file is read-only` | Clear the file's read-only setting on a PC |
| `Too big: the editor takes files up to 24320 bytes` | Split the file on a PC, or read it with `cat` |
| `The memory is full` | Save, and go on in another file |
| `The file's folder isn't on this card` | Put back the card you opened the file from, and press Ctrl+S again |
| `The card or the top folder is full` | Delete files, or make new ones inside a folder |
| `Can't read the card`, `Can't write to the card` | Check that the card is in properly, then try again |
| `The card's file table is damaged` | Repair the card on a PC |

## The monitor

Type `mon` in the shell to start it, and `Q` to go back to the shell. It is Steve Wozniak's Apple-1 monitor ("Wozmon"),
adapted to this board. It examines and changes memory and runs programs.
The original listing is in [WOZMON.pdf](../datasheets/WOZMON.pdf); the
source is `6502/boot/boot.s`.

Input comes from the keyboard and the serial port; output goes to the
serial port and the screen.

## Reset

At reset the ROM:

1. sets the VIA: CA1 and CB1 interrupts on rising edges, port B input, PA0
   output (speaker);
2. sets the ACIA to 19,200 baud, 8N1, no interrupts;
3. resets the graphics card's display (below);
4. sets `irq_vector` to the keyboard handler `irq`, then enables interrupts;
5. beeps;
6. starts the shell. `mon` then starts the monitor, which prints `\` and
   waits for a line.

The graphics card is not on the reset line. The monitor's `video_reset`
writes its control registers (console mode; copper, sprites and interrupts
off) and palette entries 0–15 (the console colours). The rest of the
palette and video memory are unchanged.

## Commands

Type a line and press Enter. Addresses and data are 1–4 hex digits, in
**capitals**: press Caps Lock first. Several commands can share a line, separated by spaces.

| Input | Action | Example output |
| --- | --- | --- |
| `C000` | Show the byte at `$C000` | `C000: 4C` |
| `C000.C00F` | Show `$C000–$C00F`, 8 bytes a line | `C000: 4C 00 C0 …` |
| `.C01F` | Continue showing up to `$C01F` | |
| `0400: A9 41` | Store bytes from `$0400` | |
| `: 8D 00 88` | Store more bytes after the last ones stored | |
| `0400 R` | Run from `$0400` | |
| `Q` | Go back to the shell, in the top folder of the card (`q` works too) | |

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

Type `mon`, then send `waz.txt` from the terminal while the monitor waits
for a line.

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
| `jmp shell_return` | To the shell, from anywhere |
| `jmp ($FFFC)` | Restart the computer: full reset sequence, beep, then the shell |

The addresses of `GETLINE` and `shell_return` change when the ROM changes; import them from
`rom_defs` ([Calling the ROM](12-programming.md#calling-the-rom)). Pressing
reset returns to the shell, with your program still in RAM.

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

The shell uses `$10–$1D` and `$7A00–$7EDF`. `$0030–$00FF` and `$0400–$79FF`
are free, but `edit` uses `$0030–$007D` and `$0400–$79FF`.

## The monitor's routines

Call with `JSR`. In a program for `asm`, use the names as they are. On a PC,
import them from `rom_defs`. Their addresses are in
[Appendix A](../appendix/a-computer-reference.md#rom-routines).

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
