# 9. The keyboard

## Connecting a keyboard

The keyboard connects to header J4 with four wires. With the power off:

| Keyboard | 6-pin PS/2 plug | USB plug | Connect to |
| --- | --- | --- | --- |
| Clock | 5 | D+ | J4 pin 3 (CA1), and 4.7 kΩ to +5 V |
| Data | 1 | D− | J4 pin 12 (PA7), and 4.7 kΩ to +5 V |
| +5 V | 4 | +5 V | J4 pin 1 |
| Ground | 3 | GND | J4 pin 2 |

> **Note:** the pins of a plug and a socket are mirrored. Find the wires with
> a meter before you turn the power on: swapping +5 V and ground can damage
> the keyboard.

> **Note:** a USB keyboard works only if it can also speak PS/2. Many older
> and simple ones can.

## Testing it

Copy `kbtest.prg` to the card. Type `kbtest` on the serial terminal, then
press keys on the keyboard. Pressing and releasing `a` shows:

```
1C a
F0 1C
```

Press **Q** in the terminal to stop. The last line should end with
`wrong: $0000`.

| It shows | Do this |
| --- | --- |
| Nothing | Check the keyboard's +5 V and ground |
| `(the data wire moves, but the clock doesn't)` | Check the clock wire: J4 pin 3, not pin 4 |
| `(clock, but the data wire stays high…)` | Check the data wire, or swap clock and data |
| `The data wire (PA7) is low` | Check the data wire's 4.7 kΩ resistor |
| `(bad: …)`, `(half a code…)` | Use shorter wires, and check the two resistors |

## Key codes

| Key | Code |
| --- | --- |
| Letters | `$61`–`$7A` (`a`–`z`); with Shift or Caps Lock `$41`–`$5A` (`A`–`Z`) |
| Digits, punctuation | ASCII |
| Enter | `$0D` |
| Backspace | `$08` |
| Tab | `$09` |
| Esc | `$1B` |
| Ctrl+A – Ctrl+Z | `$01`–`$1A` |
| ↑ | `$0B` |
| ↓ | `$0A` |
| ← | `$1C` |
| → | `$0C` |
| Keypad | Its digits, `.`, `+`, `-`, `*`, `/` and Enter |
| Function keys, Home, End, … | No code |

> **Note:** ↓ sends LF (`$0A`), which BASIC converts to Enter.

The full table is in [Character codes](../appendix/c-character-codes.md).

## Reading the keyboard

In a program, with the ROM's `keyboard`:

```asm
.import keyboard, HAS_KEY_DATA

wait_key:
        jsr keyboard
        bit HAS_KEY_DATA        ; bit 7 set: A holds a key
        bpl wait_key
        rts
```

> **Note:** this needs interrupts on. While a program has them off (`SEI`),
> keys are lost. If a program changes them, it must put back timer 2 (ACR bit
> 5 = 0), PA7 as an input, and the VIA's CA1 interrupt.

## Typing speed

Each key costs the ROM its handler plus an echo with fixed delays. Text
pasted as keystrokes needs a gap between characters: the emulator uses
30 ms.

Keys you type while BASIC saves or loads a program are lost. If a letter goes
missing just after it, press the key again.
