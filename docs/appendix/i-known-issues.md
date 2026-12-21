# I. Known issues

## Monitor ROM

| Issue | Where | Effect | Fix |
| --- | --- | --- | --- |
| `speaker_beep` uses addresses, not constants | `6502/boot/hardware/speaker.s`: `ORA %00000001`, `AND %11111110` | ORs and ANDs port A with the bytes at `$01` and `$FE`, which can change other port A pins | `ORA #%00000001`, `AND #%11111110` |
| Reset does not set the stack pointer | `RESET` in `boot.s` | The stack pointer is undefined after power-on | `LDX #$FF`, `TXS` at the start of `RESET` |
| CA1 interrupt enabled with nothing on CA1 | `RESET` and `irq` in `boot.s` (PCR `%00010001`, IER `%10010010`) | Noise on CA1 is stored as a key | Enable only CB1 (PCR `%00010000`, IER `%10010000`), or tie CA1 to a level |
| `irq` does not check the source | `irq` in `boot.s` | Any other interrupt source is stored as a key and never cleared | Test VIA IFR bit 4 first. Programs can install a handler in `irq_vector` |
| `BSS` in the stack page | `boot.cfg` places `BSS` at `$0100` | The declarations are unused; anything placed in `BSS` shares page 1 with the stack | Start `RAM` at `$0200` or above |
| Unused keyboard decoder | `boot.s` includes `hardware/keyboard.s`, never called | ROM space | Remove the include |

## BASIC ROM

| Issue | Where | Effect | Fix |
| --- | --- | --- | --- |
| One-key keyboard buffer | `IRQ_CODE`, `ACIAin` in `min_mon.s` | A key typed before the last one was read replaces it | A ring buffer, as in the monitor |
| Interrupt code does not check the source | `IRQ_CODE` in `min_mon.s` | Any other source is taken as a key | Test VIA IFR first |

## Programs

| Issue | Where | Effect | Fix |
| --- | --- | --- | --- |
| `sd_test` needs another ROM | `6502/programs/sd_test` | Imports routines from the mike42 shell ROM; does not link against the monitor. The emulator's test supplies stand-ins | Port its imports to the monitor's routines |

## Graphics card

| Issue | Effect |
| --- | --- |
| Drawing time per line | A logical line must be drawn in 63.6 µs on average (VGA). `video_test` takes about 55 µs a line on average and 63 µs at most in its tile scene, 51 µs in its bitmap scene. The card draws two lines ahead, so a slow line borrows time from its neighbours. A screen slower than 63.6 µs a line on average shows older lines on its busiest lines; fewer or smaller sprites there fix it |
| Mid-frame CPU writes | Land up to two lines later than in the emulator on VGA, one on a TV. The copper is exact |
| Console sound | Command 1 and BEL do nothing |
| 50/60 Hz TV | The 60 Hz TV picture needs a firmware rebuild (`TV_60HZ`); there is no jumper for it |

## Emulator

| Issue | Effect |
| --- | --- |
| Placeholder at IO3 | `machine.json` maps `$8C00–$8FFF` as a device that reads `$00`; the board has nothing there |
