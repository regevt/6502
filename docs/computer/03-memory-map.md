# 3. Memory map

## Address map

```
$FFFF ┌──────────────────────────┐
      │ vectors $FFFA-$FFFF      │
      │ ROM, 16 KB               │  one half of the EEPROM (SW2)
$C000 ├──────────────────────────┤
      │ not decoded, 8 KB        │
$A000 ├──────────────────────────┤
      │ $9C00 IO7  free          │
      │ $9800 IO6  free          │
      │ $9400 IO5  free          │
      │ $9000 IO4  free          │
      │ $8C00 IO3  free          │
      │ $8800 IO2  graphics card │
      │ $8400 IO1  ACIA          │
$8000 │ $8000 IO0  VIA           │
      ├──────────────────────────┤
      │ RAM, 32 KB               │
$0000 └──────────────────────────┘
```

| Range | Size | Device | Selected by |
| --- | --- | --- | --- |
| `$0000–$7FFF` | 32 KB | RAM | A15 = 0 |
| `$8000–$83FF` | 1 KB | [VIA](07-via.md): 16 registers, repeated | IO0 |
| `$8400–$87FF` | 1 KB | [ACIA](08-serial.md): 4 registers, repeated | IO1 |
| `$8800–$8BFF` | 1 KB | [Graphics card](../graphics-card/02-registers-and-memory.md): 4 registers, repeated | IO2 |
| `$8C00–$9FFF` | 5 KB | Free: IO3–IO7 on the [expansion connector](11-expansion.md) | IO3–IO7 |
| `$A000–$BFFF` | 8 KB | Not decoded | — |
| `$C000–$FFFF` | 16 KB | ROM | A15 = 1, A14 = 1 |

The VIA decodes A0–A3; the ACIA and the graphics card decode A0–A1. Their
registers repeat through the whole slot. Use the addresses at the start of
each slot.

> **Note:** a read from `$A000–$BFFF`, a free I/O slot or a write-only
> device (the graphics card) returns whatever is left on the data bus,
> usually the last byte fetched. The emulator returns `$FF`.

## RAM

| RAM pin | Signal | Function |
| --- | --- | --- |
| /CS | A15 | Selected for `$0000–$7FFF` |
| /OE | RAMOE = NOT R/W | Drives the bus on reads |
| /WE | RAMWE = NOT (NOT R/W AND PHI2) | Writes while PHI2 is high on a write cycle |

## ROM

| ROM pin | Signal | Function |
| --- | --- | --- |
| /CE | NOT A15 | Enabled for `$8000–$FFFF` |
| /OE | NOT A14 | Drives the bus only for `$C000–$FFFF` |
| /WE | +5 V | Never written by the CPU |
| A14 | ROMSEL (SW2) | Selects the 16 KB image |

| SW2 | EEPROM bytes | Image |
| --- | --- | --- |
| Low | `$0000–$3FFF` | Enhanced BASIC (`6502/basic/basic.bin`) |
| High | `$4000–$7FFF` | Monitor (`6502/boot/boot.bin`) |

Each image has its own vectors. Writes to the ROM area are ignored.

> **Note:** changing SW2 while the CPU runs swaps the ROM under it. Press
> reset afterwards.

## I/O decoding

The 74LS138 decodes A10–A12 into eight active-low selects. It is enabled
when A15 = 1, A14 = 0 and A13 = 0.

| 74LS138 pin | Signal |
| --- | --- |
| A, B, C | A10, A11, A12 |
| E3 | A15 |
| /E2 | A14 |
| /E1 | A13 |
| /O0–/O7 | /IO0–/IO7 |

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

The selects are not qualified by PHI2. The VIA and ACIA take PHI2 on their
own pins; an added device must do the same
([Adding a device](11-expansion.md#adding-a-device)).

## RAM use

The CPU uses zero page (`$0000–$00FF`) for short addressing and page 1
(`$0100–$01FF`) for the stack. The ROMs use the rest as follows:

| Range | Monitor | BASIC | Programs |
| --- | --- | --- | --- |
| `$0002` | `HAS_KEY_DATA` | zero-page variables | Free with care |
| `$0024–$002F` | Monitor variables, keyboard buffer pointers | zero-page variables | Avoid while using the monitor's routines |
| `$0030–$00FF` | Free | Most of it used by BASIC | Free under the monitor |
| `$0100–$01FF` | Stack | Stack | Stack |
| `$0200–$027F` | Input line (`IN`) | Vectors, IRQ code, input line | — |
| `$02FE–$02FF` | `irq_vector` | — | Point it at your own IRQ handler |
| `$0300–$03FF` | Keyboard buffer | Program memory | — |
| `$0400–$7FFF` | Free | Program memory | **Programs load here** |

Details: [Memory the monitor uses](05-monitor.md#memory-the-monitor-uses),
[BASIC memory](06-basic.md#memory), [Memory rules](12-programming.md#memory-rules).
