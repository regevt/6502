# I. Known issues

## Monitor ROM

| Issue | Where | Effect | Fix |
| --- | --- | --- | --- |
| `speaker_beep` uses addresses, not constants | `6502/boot/hardware/speaker.s`: `ORA %00000001`, `AND %11111110` | ORs and ANDs port A with the bytes at `$01` and `$FE`, which can change other port A pins | `ORA #%00000001`, `AND #%11111110` |

## BASIC ROM

| Issue | Where | Effect | Fix |
| --- | --- | --- | --- |
| One-key keyboard buffer | `IRQ_CODE`, `ACIAin` in `min_mon.s` | A key typed before the last one was read replaces it | A ring buffer, as in the monitor |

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
