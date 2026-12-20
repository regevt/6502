# 9. The keyboard

## How keys get in

```
PS/2 keyboard ──clock, data──▶ ATmega328P adapter ──ASCII on 7 wires──▶ VIA PB0-PB6
                                                  ──strobe──────────────▶ VIA CB1  ──▶ /IRQ
```

A PS/2 keyboard sends **scancodes**: a code when a key goes down, `F0` and the
code when it comes up, an `E0` prefix for the extra keys. Decoding them on the
6502 is possible (`6502/boot/hardware/keyboard.s` is an old decoder that did that),
but this machine has an **ATmega328P** in between that does it and hands the
6502 finished ASCII:

1. The adapter decodes the scancodes with its own tables, handling Shift,
   Caps Lock and Ctrl.
2. It puts the 7-bit character on VIA port B, bits 0–6 (bit 7 is 0).
3. It pulses **CB1**. The VIA sees the rising edge, sets its CB1 flag, and
   pulls /IRQ low.
4. The 6502's interrupt handler reads port B (which also clears the flag)
   and stores the key.

The byte stays on port B until the next key. There's **no handshake**: the
adapter doesn't wait for the 6502 to read it, so if a second key comes before
the handler runs, the first is lost.

The adapter's firmware isn't in this project.

## Key codes

| Key | Code |
| --- | --- |
| Letters | `A`–`Z` (`$41`–`$5A`): the adapter is set to send capitals only |
| Digits, punctuation | their ASCII codes, with Shift |
| Enter | `$0D` |
| Backspace | `$08` |
| Tab | `$09` |
| Esc | `$1B` |
| Ctrl+A … Ctrl+Z | `$01`–`$1A` (Ctrl+C = `$03`) |
| ↑ | `$0B` |
| ↓ | `$0A` |
| ← | `$08` (same as Backspace) |
| → | `$0C` |
| F-keys, keypad, Home, End, … | nothing |

Note: **↓ sends `$0A` (line feed)**, which BASIC turns into Enter, and **←
is the same as Backspace**.

## The interrupt handlers

Each ROM has its own handler. Both assume that every interrupt is a key.

### The monitor (`6502/boot/boot.s`, `irq`)

1. turns off the CA1 and CB1 interrupts,
2. reads port B, keeps the low 7 bits,
3. stores the key in a 256-byte ring buffer at `$0300` (`kb_buffer`, write
   pointer `kb_wptr` at `$2D`),
4. turns the interrupts back on and returns.

The monitor's `keyboard` routine takes keys out of the buffer (read pointer
`kb_rptr` at `$2E`). With 256 bytes the monitor never loses keys to buffering.

### BASIC (`6502/basic/min_mon.s`, `IRQ_CODE`)

1. sets EhBASIC's interrupt flag (for `ON IRQ`),
2. turns off the CB1 interrupt,
3. reads port B, keeps 7 bits, stores it as **the** waiting key (`$0296`) and
   sets bit 7 of the flag at `$0295`,
4. clears the CB1 flag, turns the interrupt back on, returns.

BASIC's input routine `ACIAin` takes that one key, turns LF into CR and small
letters into capitals, and waits a few milliseconds. A second key typed
before BASIC reads the first replaces it.

## Reading the keyboard in your own program

With the monitor ROM, the simplest way is to use its buffer through
`keyboard`:

```asm
.import keyboard, HAS_KEY_DATA

wait_key:
        jsr keyboard
        bit HAS_KEY_DATA        ; bit 7 set: A holds a key
        bpl wait_key
        rts
```

To read the keyboard without the ROM's handler (with interrupts off), poll
the VIA's CB1 flag:

```asm
get_key:
        lda VIA_IFR
        and #%00010000          ; CB1 flag
        beq get_key
        lda VIA_PORTB           ; reading port B clears the flag
        and #$7F
        rts
```

That's also the way to use the keyboard in a program that turns VIA
interrupts off (as the [graphics card](../graphics-card/09-interrupts-and-timing.md)
examples do).

## Typing speed

Every key costs the ROM some time: the handler, then the echo to the serial
port and screen with its fixed delays. Typing by hand is fine. Pasting into
the keyboard (in the emulator: Ctrl+Shift+V or **Type file…**) needs a gap
between characters; the emulator uses 30 ms (`typeGapMicros`).
