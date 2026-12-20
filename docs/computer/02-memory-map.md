# 2. Memory map and address decoding

## The map

```
$FFFF ┌──────────────────────────┐
      │ vectors $FFFA-$FFFF      │
      │                          │
      │ ROM, 16 KB               │  one half of the 32 KB EEPROM (switch SW2)
      │                          │
$C000 ├──────────────────────────┤
      │ not decoded, 8 KB        │  reads return whatever is on the bus
$A000 ├──────────────────────────┤
      │ $9C00 IO7  free          │
      │ $9800 IO6  free          │
      │ $9400 IO5  free          │
      │ $9000 IO4  free          │
      │ $8C00 IO3  (see below)   │
      │ $8800 IO2  VGA card      │
      │ $8400 IO1  ACIA (serial) │
$8000 │ $8000 IO0  VIA           │
      ├──────────────────────────┤
      │                          │
      │ RAM, 32 KB               │
      │                          │
$0000 └──────────────────────────┘
```

| Range | Size | Device | Select signal |
| --- | --- | --- | --- |
| `$0000–$7FFF` | 32 KB | RAM | A15 = 0 |
| `$8000–$83FF` | 1 KB | VIA (16 registers, repeated 64 times) | IO0 |
| `$8400–$87FF` | 1 KB | ACIA (4 registers, repeated) | IO1 |
| `$8800–$8BFF` | 1 KB | VGA card (4 registers, repeated) | IO2 |
| `$8C00–$8FFF` | 1 KB | `IRQ_CONTROLLER` in the old notes; nothing on this board's schematic | IO3 |
| `$9000–$9FFF` | 4 KB | free: four slots on the expansion connector | IO4–IO7 |
| `$A000–$BFFF` | 8 KB | nothing | — |
| `$C000–$FFFF` | 16 KB | ROM | A15 = 1 and A14 = 1 |

Each I/O chip only looks at the lowest address lines (A0–A3 for the VIA,
A0–A1 for the ACIA and the VGA card), so its registers repeat through the
whole 1 KB slot. Always use the addresses at the start of the slot.

> **IO3 (`$8C00`).** Older notes listed an `IRQ_CONTROLLER` there and the
> emulator maps a placeholder that reads `$00`, but the mike42 schematic has
> nothing on IO3: it only goes to the expansion connector. If your board has
> something there, it was added later. Check before relying on it.

## Address decoding

Four NAND gates (74LS00) and a 3-to-8 decoder (74LS138) do all the work.

### RAM

| RAM pin | Connected to | Effect |
| --- | --- | --- |
| /CS | A15 | selected for `$0000–$7FFF` |
| /OE | RAMOE = NOT R/W | outputs data on read cycles |
| /WE | RAMWE = NOT (NOT R/W AND PHI2) | writes only while PHI2 is high on a write cycle |

The `PHI2` term in the write strobe matters: the address and data are only
guaranteed steady during the second half of the clock cycle.

### ROM

| ROM pin | Connected to | Effect |
| --- | --- | --- |
| /CE | NOT A15 | chip enabled for `$8000–$FFFF` |
| /OE | NOT A14 | outputs only for `$C000–$FFFF` |
| /WE | +5 V | never written by the CPU |
| A14 | ROMSEL (switch SW2) | which 16 KB half |

The ROM is "enabled" for the I/O area too, but its outputs stay off there
(A14 = 0), so it never fights the I/O chips. Because /WE is tied high, a stray
write to the ROM area does nothing.

### I/O

The 74LS138 decodes A10–A12 into eight selects, enabled only when A15 = 1,
A14 = 0 and A13 = 0:

| 74LS138 pin | Signal |
| --- | --- |
| A, B, C | A10, A11, A12 |
| E3 (active high) | A15 |
| /E2 | A14 |
| /E1 | A13 |
| /O0 … /O7 | IO0 … IO7 (active low) |

| A12 A11 A10 | Select | Address |
| --- | --- | --- |
| 0 0 0 | IO0 | `$8000` |
| 0 0 1 | IO1 | `$8400` |
| 0 1 0 | IO2 | `$8800` |
| 0 1 1 | IO3 | `$8C00` |
| 1 0 0 | IO4 | `$9000` |
| 1 0 1 | IO5 | `$9400` |
| 1 1 0 | IO6 | `$9800` |
| 1 1 1 | IO7 | `$9C00` |

The selects are not qualified by PHI2: an I/O chip that needs it (the VIA
and the ACIA both do) takes PHI2 on its own pin. A device you add to the
expansion connector must do the same, or gate the select with PHI2 itself
(the VGA card does: see [The expansion connector](11-expansion.md)).

## How the RAM is used

The CPU fixes two pages: **zero page** (`$0000–$00FF`, fast addressing) and
the **stack** (`$0100–$01FF`). The rest is convention. The two ROMs and the
programs use it like this:

| Range | Monitor ROM | BASIC ROM | Your programs |
| --- | --- | --- | --- |
| `$0002` | `HAS_KEY_DATA` | (zero page variables) | free with care |
| `$0024–$002C` | monitor variables (`XAML`…`ATSOL`) | | avoid if you return to the monitor |
| `$002D–$002F` | keyboard buffer pointers | | avoid if the keyboard IRQ is on |
| `$0080–$00FF` | free | BASIC uses most of zero page | the manual's examples use `$80–$9F` |
| `$0100–$01FF` | stack | stack | stack |
| `$0200–$027F` | input line (`IN`) | vectors, IRQ code, input buffer | |
| `$02FE–$02FF` | IRQ vector in RAM (`irq_vector`) | | set it to put your own handler first |
| `$0300–$03FF` | keyboard buffer (256 bytes) | start of BASIC program memory | |
| `$0400–$7FFF` | free | BASIC program and variables | **programs load here** |

Details in [The monitor](05-monitor.md#memory-the-monitor-uses),
[BASIC](06-basic.md#memory) and [Writing programs](12-writing-programs.md#memory-rules).

## Reading unused addresses

Nothing drives the data bus for `$A000–$BFFF`, for an empty I/O slot, or
for a write-only device like the VGA card. A read there returns whatever was
left on the bus, usually the last byte the CPU fetched (often the high byte
of the address). The emulator returns `$FF` (`unmappedValue` in
`machine.json`). Don't write programs that depend on either.
