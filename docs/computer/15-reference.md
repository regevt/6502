# A. Reference

## Memory map

| Address | Device |
| --- | --- |
| `$0000–$00FF` | RAM: zero page |
| `$0100–$01FF` | RAM: stack |
| `$0200–$03FF` | RAM: ROM buffers (monitor: input line, keyboard buffer; BASIC: vectors, buffers) |
| `$0400–$7FFF` | RAM: programs |
| `$8000` | VIA (IO0) |
| `$8400` | ACIA (IO1) |
| `$8800` | VGA card (IO2) |
| `$8C00` | IO3: see [Known issues](14-known-issues.md#8c00-irq-controller) |
| `$9000`, `$9400`, `$9800`, `$9C00` | IO4–IO7: free |
| `$A000–$BFFF` | not decoded |
| `$C000–$FFFF` | ROM (BASIC or monitor, SW2) |

## VIA (`$8000`)

| Addr | Reg | | Addr | Reg |
| --- | --- | --- | --- | --- |
| `$8000` | PORTB | | `$8008` | T2C_L |
| `$8001` | PORTA | | `$8009` | T2C_H |
| `$8002` | DDRB | | `$800A` | SR |
| `$8003` | DDRA | | `$800B` | ACR |
| `$8004` | T1C_L | | `$800C` | PCR |
| `$8005` | T1C_H | | `$800D` | IFR |
| `$8006` | T1L_L | | `$800E` | IER |
| `$8007` | T1L_H | | `$800F` | PORTA (no handshake) |

Pins: PA0 speaker · PA2 SD CLK · PA3 SD CS · PA4 SD MISO · PA5 SD MOSI ·
PB0–PB6 keyboard ASCII · CB1 keyboard strobe.

## ACIA (`$8400`)

| Addr | Read | Write |
| --- | --- | --- |
| `$8400` | received byte | send byte |
| `$8401` | status (bit 3 = byte waiting) | reset |
| `$8402` | command | command (`$0B`) |
| `$8403` | control | control (`$1F` = 19,200 8N1) |

## VGA card (`$8800`)

| Addr | Write |
| --- | --- |
| `$8800` | console character / escape code |
| `$8801` | video address (bank, high, low) |
| `$8802` | video data |
| `$8803` | interrupt acknowledge |

See the [graphics card reference card](../graphics-card/13-reference.md).

## Vectors

| Address | Monitor | BASIC |
| --- | --- | --- |
| `$FFFA` NMI | `RTI` | page 2 code |
| `$FFFC` RESET | `RESET` | `RES_vec` |
| `$FFFE` IRQ | `irq` (keyboard) | page 2 code (keyboard) |

## Monitor commands

| Input | Does |
| --- | --- |
| `AAAA` | show one byte |
| `AAAA.BBBB` | show a range |
| `AAAA: DD DD …` | store bytes |
| `AAAA R` | run (`JMP`) |

## Keyboard codes

Enter `$0D` · Backspace and ← `$08` · Tab `$09` · Esc `$1B` · ↑ `$0B` · ↓
`$0A` · → `$0C` · Ctrl+letter `$01–$1A` · letters always capitals.

## Expansion connector J1

Odd pins: +5 V, A0–A15, PHI2, /NMI, R/W. Even pins: GND, D0–D7, /IO0–/IO7,
/RES, /IRQ, /RAMWE. Full table in [The expansion connector](11-expansion.md#pinout).

## Datasheets

In `docs/datasheets/`:

| Chip | File |
| --- | --- |
| W65C02S CPU | [w65c02s.pdf](../datasheets/w65c02s.pdf) |
| W65C22 VIA | [w65c22.pdf](../datasheets/w65c22.pdf) |
| W65C51 ACIA | [W65C51S.PDF](../datasheets/W65C51S.PDF) |
| AT28C256 EEPROM | [28c256.pdf](../datasheets/28c256.pdf) |
| CY62256 RAM | [CY62256NLL.pdf](../datasheets/CY62256NLL.pdf) |
| 74HC00 | [74hc00.pdf](../datasheets/74hc00.pdf) |
| MAX232 (RS-232 levels) | [MAX232E.PDF](../datasheets/MAX232E.PDF) |
| AY-3-8910 sound chip | [AY-3-8910A.pdf](../datasheets/AY-3-8910A.pdf) |
| Board schematic (mike42) | [6502_computer_schematic.pdf](../datasheets/6502_computer_schematic.pdf) |
| EhBASIC manual (the BASIC ROM's language) | [EhBASIC-manual.pdf](../datasheets/EhBASIC-manual.pdf) |
| Wozmon, the original Apple-1 monitor listing | [WOZMON.pdf](../datasheets/WOZMON.pdf) |
| 6502 instruction notes | [6502 assembler operations.md](16-instruction-set.md) |
| Serial wiring picture | [6502-serial.png](../datasheets/6502-serial.png) |
