# 14. Known issues

Things found while writing this book. None of them has been changed in the
code; each entry says where it is and what a fix would look like.

## Hardware and set-up

### `$8C00` "IRQ controller"

- **Where:** `emulator/machine.json` (a placeholder region that reads `$00`),
  left over from older notes.
- **Why it matters:** the schematic has nothing on IO3. If there is a device,
  it isn't documented; if there isn't, the placeholder is stale.
- **Fix:** check the board; if nothing is there, drop the placeholder from
  `machine.json`.

## Monitor ROM (`6502/boot/`)

### `speaker_beep` uses addresses, not constants

- **Where:** `6502/boot/hardware/speaker.s`: `ORA %00000001` and `AND %11111110`.
- **Why it matters:** without `#` these are zero-page reads (of `$01` and
  `$FE`), so the beep sets and clears whatever bits happen to be in those
  bytes, possibly on other port A pins (the SD card's).
- **Fix:** `ORA #%00000001` and `AND #%11111110`.

### The reset code doesn't set the stack pointer

- **Where:** `RESET` in `6502/boot/boot.s`.
- **Why it matters:** the stack pointer is undefined after power-on. It works
  because the stack wraps within page 1, but a program that assumes `$01FF`
  may be surprised, and it's one more thing that differs between power-on and
  the emulator.
- **Fix:** `LDX #$FF`, `TXS` at the start of `RESET` (EhBASIC's reset does this).

### The CA1 interrupt is enabled, but nothing is on CA1

- **Where:** `RESET` and `irq` in `6502/boot/boot.s` (PCR `%00010001`, IER `%10010010`).
- **Why it matters:** an unconnected CA1 input can pick up noise, and each
  edge would interrupt and be stored as a "key" (whatever is on port B).
- **Fix:** enable only CB1, as BASIC does (PCR `%00010000`, IER `%10010000`),
  or tie CA1 to ground or 5 V through a resistor.

### The IRQ handler assumes every interrupt is the keyboard

- **Where:** `irq` in `6502/boot/boot.s` and `IRQ_CODE` in `6502/basic/min_mon.s`.
- **Why it matters:** any other source (a VIA timer, the ACIA, the graphics
  card) makes the handler store a junk key and never clears that source, so
  /IRQ stays low and the machine hangs in the handler.
- **Fix:** check the VIA's IFR first (bit 4, CB1) and only read the keyboard
  then. Half done in the boot monitor: its IRQ vector now jumps through RAM
  (`irq_vector`, `$02FE`), so a program can put its own handler first and
  pass only the VIA's interrupts on (see
  [Your own interrupt handler](05-monitor.md#your-own-interrupt-handler)).
  The ROM's `irq` itself still doesn't check.

### The monitor's variables would land in the stack page

- **Where:** `6502/boot/boot.cfg` puts `BSS` at `$0100`; `boot.s` declares
  `shell_buffer` and friends there.
- **Why it matters:** they're unused today, but anything the monitor puts in
  `BSS` shares page 1 with the stack.
- **Fix:** start `RAM` in `boot.cfg` at `$0200` or later (above `IN` and
  the keyboard buffer), or remove the unused declarations.

### Unused code in the ROM

- **Where:** `6502/boot/hardware/keyboard.s` (a raw PS/2 scancode decoder for the
  old wiring on port A) is included by `boot.s` but never called.
- **Fix:** remove the include to save ROM space.

## BASIC (`6502/basic/`)

### One-key keyboard buffer

- **Where:** `IRQ_CODE` and `ACIAin` in `6502/basic/min_mon.s` (the comment
  about a 256-byte buffer is stale).
- **Why it matters:** a key typed before BASIC has read the last one replaces
  it.
- **Fix:** a small ring buffer, like the monitor's.

## Tools and programs

### `sd_test` expects the old shell

- **Where:** `6502/programs/sd_test` imports routines from the mike42 shell's
  ROM, which this board doesn't have. The emulator's test runs it with
  stand-ins for those routines.
- **Fix:** port its imports to the monitor's routines (or a small library).

