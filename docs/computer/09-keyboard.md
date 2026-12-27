# 9. The keyboard

## Operation

```
PS/2 keyboard ──clock, data──▶ ATmega328P adapter ──ASCII, 7 bits──▶ VIA PB0-PB6
                                                  ──strobe──────────▶ VIA CB1 ──▶ /IRQ
```

The ATmega328P adapter decodes the keyboard's scancodes, including Shift,
Caps Lock and Ctrl, and for each key:

1. puts the 7-bit code on VIA PB0–PB6 (PB7 = 0);
2. pulses CB1; the VIA sets its CB1 flag and pulls /IRQ low.

The interrupt handler reads port B, which also clears the flag.

> **Note:** there is no handshake. The code stays on port B until the next
> key; a key that arrives before the handler has read the previous one
> replaces it.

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
| Function keys, keypad, Home, End, … | No code |

> **Note:** ↓ sends LF (`$0A`), which BASIC converts to Enter.

> **Note:** the real board's keyboard adapter must send `$1C` for ←. If ←
> deletes a character instead of moving, its firmware still sends `$08`.

The full table is in [Character codes](../appendix/c-character-codes.md).

## ROM handlers

| | Monitor (`irq`) | BASIC (`IRQ_CODE`) |
| --- | --- | --- |
| Buffer | 256-byte ring at `$0300` (`kb_buffer`) | One key at `$0296` |
| Pointers / flag | `kb_wptr` (`$2D`), `kb_rptr` (`$2E`) | `$0295` bit 7 |
| Read with | `keyboard` routine | BASIC input |
| Checks the source | No: every interrupt is a key | No |

## Reading the keyboard

With the monitor ROM, through its buffer:

```asm
.import keyboard, HAS_KEY_DATA

wait_key:
        jsr keyboard
        bit HAS_KEY_DATA        ; bit 7 set: A holds a key
        bpl wait_key
        rts
```

With interrupts disabled, by polling the VIA:

```asm
get_key:
        lda VIA_IFR
        and #%00010000          ; CB1 flag
        beq get_key
        lda VIA_PORTB           ; reading port B clears the flag
        and #$7F
        rts
```

Polling works when VIA interrupts are disabled in IER too, for example
while waiting with `SEI` + `WAI` on the graphics card.

## Typing speed

Each key costs the ROM its handler plus an echo with fixed delays. Text
pasted as keystrokes needs a gap between characters: the emulator uses
30 ms.
