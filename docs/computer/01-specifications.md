# 1. Specifications

## Summary

| | |
| --- | --- |
| CPU | WDC W65C02S, 8-bit, 1.8432 MHz |
| RAM | 32 KB, `$0000–$7FFF` |
| ROM | 16 KB at `$C000–$FFFF`: one of two images in a 32 KB EEPROM, chosen by the `basic` command or switch SW2 |
| I/O | 8 KB at `$8000–$9FFF`: eight 1 KB slots, three in use |
| Serial | W65C51N ACIA, 19,200 baud, 8N1, 5 V TTL levels |
| Parallel I/O | W65C22S VIA: two 8-bit ports, two timers, shift register |
| Keyboard | PS/2, on two wires of VIA port A |
| Display | Graphics card: 80×30 text console at 640×480, or 320×240 graphics with 2 layers and 64 sprites; VGA or SCART RGB |
| Sound | AY-3-8910: 3 tones, noise and an envelope, mono line-out |
| Storage | SD card socket on VIA port A (SPI by software) |
| Expansion | 40-pin connector with the full bus |
| ROM software | Wozmon-style monitor; Enhanced BASIC 2.22p5 |
| Power | 7–12 V DC barrel jack, regulated to 5 V on the board |

## Parts

| Ref | Part | Function |
| --- | --- | --- |
| U1 | WDC W65C02S | CPU |
| U9 | HM62256 or CY62256 | 32 KB static RAM |
| U8 | AT28C256 | 32 KB EEPROM |
| U3 | WDC W65C22S | VIA: keyboard, sound chip, SD card |
| U6 | WDC W65C51N | ACIA: serial port |
| U2 | 74LS138 | I/O slot decoder |
| U4 | 74LS00 | RAM and ROM selects, RAM write strobe |
| X1 | 1.8432 MHz oscillator (DIP-8 can) | CPU clock and ACIA baud clock |
| U7 | DS1813-5 | Power-on reset, reset button debounce |
| U5 | L7805 | 5 V regulator |
| SW1 | Switch | Power |
| SW2 | Switch | ROM image: BASIC (low) or monitor (high) |
| SW3 | Push button | Reset |
| J1 | 2×20 header | [Expansion connector](11-expansion.md) |
| J3 | 2×2 jumper block | Interrupt routing |
| J4, J5 | 2×6 headers | VIA port A, port B |
| J6 | 1×6 header | Serial (FTDI-style adapter) |

Added to the board:

| Part | Connected to | Function |
| --- | --- | --- |
| Raspberry Pi Pico 2 graphics card | J1, I/O slot 2 (`$8800`) | [Text console and graphics](../graphics-card/README.md) |
| PS/2 keyboard | VIA PA7, CA1 (J4) | [Keyboard](09-keyboard.md) |
| AY-3-8910 sound chip | VIA PB0–PB7, PA1, PA6; CLK and /RES on J1 | [Sound chip](10-sound-and-sd.md#the-sound-chip) |
| SD card socket | VIA PA2–PA5 | [Storage](10-sound-and-sd.md#the-sd-card) |
| Schottky diode | J3 pins 3–4 | Lets other devices share /IRQ with the VIA ([The IRQ line](04-cpu.md#the-irq-line)) |
| Jumper | J3 pins 1–2 | Keeps /NMI high |
| Resistor, 3.3 kΩ or 4.7 kΩ | J1 pin 38 to +5 V | Keeps /IRQ high |

## Block diagram

```
                         ┌──────────────── 16-bit address bus ────────────────┐
                         │                 8-bit data bus                       │
   ┌────────┐      ┌─────┴─────┐   ┌──────────┐   ┌──────────┐   ┌──────────┐  │
   │ X1 osc │─PHI2▶│  W65C02   │◀─▶│ RAM 32K  │   │ ROM 32K  │   │ 74LS138  │──┘
   └────────┘      │   CPU     │   │ $0000-   │   │ (16K at  │   │ + 74LS00 │
   ┌────────┐      │           │   │  $7FFF   │   │ $C000-)  │   │ decoding │
   │ DS1813 │─RES─▶│           │   └──────────┘   └────▲─────┘   └──┬───────┘
   └───▲────┘      └─────▲─────┘                       │ SW2         │ IO0..IO7
     SW3                 │ /IRQ                       A14          │
                         │       ┌──────────────┬──────────────┬───┴──────────┐
                         │       │ IO0 $8000    │ IO1 $8400    │ IO2 $8800    │
                         │       ▼              ▼              ▼              │
                    J3 ──┤  ┌─────────┐   ┌─────────┐   ┌─────────────┐  IO3-IO7
                         ├──│ W65C22  │   │ W65C51  │   │ Graphics    │  free
                         │  │  VIA    │   │  ACIA   │   │ card (J1)   │  (on J1)
                         └──│         │   │         │   └──────┬──────┘
                            └┬───┬───┬┘   └────┬────┘          │
                             │   │   │         │ J6        VGA / SCART
                        PA7+CA1  │  PB0-7   serial
                         │    PA2-PA5  │
                  PS/2 keyboard  SD   sound chip
```

## Clock-dependent figures

| | At 1.8432 MHz |
| --- | --- |
| One cycle | 0.543 µs |
| Cycles per millisecond | 1,843 |
| Cycles per 60 Hz video frame | about 30,750 |
| Cycles per 50 Hz video frame | about 36,800 |
| One serial byte at 19,200 baud | about 960 cycles |
