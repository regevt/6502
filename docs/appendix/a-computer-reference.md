# A. Computer reference

## Memory map

| Address | Device |
| --- | --- |
| `$0000–$00FF` | RAM: zero page |
| `$0100–$01FF` | RAM: stack |
| `$0200–$03FF` | RAM: ROM work areas |
| `$0400–$7FFF` | RAM: programs |
| `$8000–$83FF` | VIA (IO0) |
| `$8400–$87FF` | ACIA (IO1) |
| `$8800–$8BFF` | Graphics card (IO2) |
| `$8C00–$97FF` | Free: IO3–IO5 |
| `$9800` | ROM switch: a write selects the shell (IO6) |
| `$9C00` | ROM switch: a write selects BASIC (IO7) |
| `$A000–$BFFF` | Not decoded |
| `$C000–$FFFF` | ROM: BASIC or shell and monitor |

## VIA (`$8000`)

| Address | Register | | Address | Register |
| --- | --- | --- | --- | --- |
| `$8000` | PORTB | | `$8008` | T2C_L |
| `$8001` | PORTA | | `$8009` | T2C_H |
| `$8002` | DDRB | | `$800A` | SR |
| `$8003` | DDRA | | `$800B` | ACR |
| `$8004` | T1C_L | | `$800C` | PCR |
| `$8005` | T1C_H | | `$800D` | IFR |
| `$8006` | T1L_L | | `$800E` | IER |
| `$8007` | T1L_H | | `$800F` | PORTA, no handshake |

| Pin | Function |
| --- | --- |
| PA1, PA6 | Sound chip BDIR, BC1 |
| PA2, PA3, PA4, PA5 | SD card CLK, /CS, MISO, MOSI |
| PA7 | Keyboard data |
| CA1 | Keyboard clock |
| PB0–PB7 | Sound chip DA0–DA7 |

IFR/IER bits: 7 any/set-clear, 6 T1, 5 T2, 4 CB1, 3 CB2, 2 SR, 1 CA1, 0 CA2.

## ACIA (`$8400`)

| Address | Read | Write |
| --- | --- | --- |
| `$8400` | Received byte | Byte to send |
| `$8401` | Status: bit 3 byte waiting, bit 7 interrupt | Reset |
| `$8402` | Command | Command: ROMs write `$0B` |
| `$8403` | Control | Control: `$1F` = 19,200 baud, 8N1 |

## Graphics card (`$8800`)

| Address | Write |
| --- | --- |
| `$8800` | Console character or escape code |
| `$8801` | Video address: bank, high, low |
| `$8802` | Video data, address + 1 |
| `$8803` | Clear interrupt bits |

All write-only. Details: [Appendix B](b-graphics-reference.md).

## Vectors

| Address | Vector | Monitor | BASIC |
| --- | --- | --- | --- |
| `$FFFA` | NMI | `RTI` | Code in page 2 |
| `$FFFC` | RESET | `RESET` | `RES_vec` |
| `$FFFE` | IRQ, BRK | `JMP (irq_vector)`; `irq_vector` = `irq` at reset | Code in page 2 (`$020D`) |

## Shell

| Command | Action |
| --- | --- |
| `ls`, `cd NAME`, `cd ..`, `cd` | List a folder; go into one, up, to the top |
| `cat NAME` | Print a text file: Enter for the next page, q to stop |
| `edit NAME` | Write or change a text file: Ctrl+S saves, Ctrl+Q quits, Ctrl+R runs a `.s` file |
| `asm NAME.s` | Assemble a program: makes `NAME.prg` |
| Tab key | Complete a command or a file name |
| ↑ and ↓ | The last 4 commands |
| `mkdir NAME`, `touch NAME`, `rm NAME` | Make a folder, make an empty file, delete a file |
| `rmdir NAME` | Delete an empty folder |
| `cp NAME NEW-NAME`, `cp NAME FOLDER` | Copy a file |
| `mv NAME NEW-NAME`, `mv NAME FOLDER` | Rename a file or folder; move it |
| `save NAME ADDRESS LENGTH` | Save memory to a file (numbers in hex) |
| `load NAME [ADDRESS]` | Load a file into memory. Without an address: a `.prg` where it belongs, others at `$0400` |
| `NAME` | Start `NAME.prg`, from this folder or from `bin` |
| `run NAME [ADDRESS]`, `run` | Load a program and start it; start the last one again |
| `echo TEXT` | Print text |
| `help`, `help COMMAND` | List the commands; show how to use one |
| `mon` | Start the monitor (`Q` goes back to the shell) |
| `basic`, `basic NAME` | Start BASIC; the same, with a program loaded (`CALL 752` goes back to the shell) |

## Monitor

| Input | Action |
| --- | --- |
| `AAAA` | Show one byte |
| `AAAA.BBBB` | Show a range |
| `.BBBB` | Continue showing to `BBBB` |
| `AAAA: DD DD …` | Store bytes |
| `: DD DD …` | Store after the last stored byte |
| `AAAA R` | Run (`JMP`) |

## ROM routines

These addresses stay the same when the ROM changes. Call them with `JSR`.
Those marked "jump" work from the monitor too: `FFCA R` starts the computer
again.

| Address | Routine | Function |
| --- | --- | --- |
| `$FFA0` | `OUTCH` | Print A |
| `$FFA3` | `ECHO` | Print A, CR as CR LF |
| `$FFA6` | `PRBYTE` | Print A as 2 hex digits |
| `$FFA9` | `PRHEX` | Print low 4 bits of A as 1 hex digit |
| `$FFAC` | `print_str` | Print the text at A/X, up to a 0 |
| `$FFAF` | `print_inline` | Print the text after the `JSR`, up to a 0 |
| `$FFB2` | `shell_newline` | Start a new line |
| `$FFB5` | `get_char` | Wait for a key: A = the key |
| `$FFB8` | `keyboard` | Take a key: `HAS_KEY_DATA` bit 7 set → A holds it |
| `$FFBB` | `shell_return` | Shell prompt (jump) |
| `$FFBE` | `GETLINE` | Monitor prompt (jump) |
| `$FFC1` | | Not used |
| `$FFC4` | `acia_delay` | Wait one serial byte |
| `$FFC7` | `irq` | The ROM's interrupt handler (jump) |
| `$FFCA` | `RESET` | Start the computer again (jump) |

## Memory the ROM uses

| Zero page and RAM | Use |
| --- | --- |
| `$02` | `HAS_KEY_DATA` |
| `$10–$1D`, `$7A00–$7EDF` | Shell variables |
| `$30–$7D`, `$0400–$79FF` | Used by `edit` and `asm`, otherwise free |
| `$24–$2C` | Monitor variables |
| `$2D–$2F` | Keyboard buffer pointers, flags |
| `$0200–$027F` | Input line |
| `$02FE–$02FF` | `irq_vector` |
| `$0300–$03FF` | Keyboard buffer |

## BASIC addresses in decimal

| Device | Address | Decimal |
| --- | --- | --- |
| VIA port B | `$8000` | 32768 |
| VIA port A | `$8001` | 32769 |
| VIA DDRB, DDRA | `$8002`, `$8003` | 32770, 32771 |
| VIA IFR, IER | `$800D`, `$800E` | 32781, 32782 |
| ACIA data | `$8400` | 33792 |
| ACIA status | `$8401` | 33793 |
| Graphics console | `$8800` | 34816 |
| Graphics address | `$8801` | 34817 |
| Graphics data | `$8802` | 34818 |
| Graphics IRQ_ACK | `$8803` | 34819 |
