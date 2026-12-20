# 8. The serial port

The **W65C51N** ACIA at `$8400` is a UART: it turns bytes into a serial
signal and back. Both ROMs use it as a second console, so a PC terminal can
do everything the keyboard and screen can. Datasheet:
[W65C51S.PDF](../datasheets/W65C51S.PDF).

## Registers

| Address | Read | Write |
| --- | --- | --- |
| `$8400` | received byte | byte to send |
| `$8401` | status | (any write) programmed reset |
| `$8402` | command | command |
| `$8403` | control | control |

### Status (`$8401`)

| Bit | Meaning |
| --- | --- |
| 7 | interrupt (any source) |
| 6 | /DSR level |
| 5 | /DCD level |
| 4 | transmit data register empty (**don't trust it on the W65C51N**: see below) |
| 3 | receive data register full: a byte is waiting |
| 2 | overrun: a byte was lost |
| 1 | framing error |
| 0 | parity error |

### Control (`$8403`)

| Bits | Meaning | ROM setting `$1F` |
| --- | --- | --- |
| 7 | stop bits: 0 = 1 | 1 stop bit |
| 5–6 | word length: 00 = 8 bits | 8 bits |
| 4 | receiver clock: 1 = baud rate generator | internal |
| 0–3 | baud rate | `1111` = 19,200 (with a 1.8432 MHz clock) |

### Command (`$8402`)

| Bits | Meaning | ROM setting `$0B` |
| --- | --- | --- |
| 5–7 | parity | none |
| 4 | echo | off |
| 2–3 | transmit interrupt / RTS | RTS low, transmit interrupt off |
| 1 | receive interrupt: 1 = **off** | off |
| 0 | DTR: 1 = on | on |

So the line is **19,200 baud, 8 data bits, no parity, 1 stop bit (8N1)**, no
flow control, polled.

## The transmit bug

WDC's current W65C51N has a known fault: the "transmit register empty" status
bit doesn't work. Software can't tell when a byte has gone, so it must wait
long enough for one byte to be sent before writing the next. At 19,200 baud a
byte (10 bits) takes about 520 µs.

Both ROMs do this with a fixed delay after every byte:

| Routine | Where | Delay |
| --- | --- | --- |
| `acia_delay` / `ACIAdelay` | `6502/boot/hardware/acia.s`, `6502/basic/min_mon.s` | 6 × 104 × 5 ≈ 3,100 cycles |
| `OUTCH`'s loop | `6502/boot/boot.s` (monitor) | 255 × 5 ≈ 1,300 cycles |

These are counted in CPU cycles, so they depend on the clock: at 1.8432 MHz,
1,300 cycles is 0.7 ms, just over one byte time. If you ever speed up the
CPU, make the delays longer.

## Sending and receiving

```asm
; send A (then wait for it to go)
serial_out:
        sta ACIA_DATA
        jmp acia_delay          ; from boot/hardware/acia.s

; wait for a byte; return it in A
serial_in:
        lda ACIA_STATUS
        and #$08                ; receive register full?
        beq serial_in
        lda ACIA_DATA
        rts
```

The ACIA holds only one received byte. If the program doesn't read it before
the next one arrives, the old one is lost (and status bit 2 is set). That's
why the monitor and BASIC need characters sent with a gap between them.

## Connecting a PC

Header **J6** takes a 6-pin "FTDI" USB-to-serial cable or adapter (5 V
logic, not RS-232 levels): ground, TX, RX and RTS. Check your adapter's pin
order against the board before plugging it in; the board's TX goes to the
adapter's RX and the other way round.

| Signal | ACIA pin |
| --- | --- |
| UART_TX | TxD (10) |
| UART_RX | RxD (12) |
| UART_RTS | /RTS (8) |
| /CTS | tied low on the board: always clear to send |
| /DCD, /DSR, DTR | joined on the board |

On the PC, set **19,200 baud, 8 data bits, no parity, 1 stop bit, no flow
control**. The port is usually `/dev/ttyUSB0` or `/dev/ttyACM0` on Linux
(`/dev/cu.usbserial-…` on a Mac). On Linux your user must be in the
`dialout` group to open it (`sudo usermod -aG dialout $USER`, then log out
and in).

| Program | Notes |
| --- | --- |
| **CuteCom** | window app like Serial2 on the Mac; set "Char delay" to about 2 ms before **Send file** |
| picocom | quick for typing: `picocom -b 19200 /dev/ttyUSB0`, quit with Ctrl+A Ctrl+X; no character delay, so don't paste long text |
| minicom | `minicom -b 19200 -D /dev/ttyUSB0`; Ctrl+A T sets "Character tx delay" |
| tio | reconnects when the adapter is unplugged |

To load a program, send `waz.txt` (see
[The monitor](05-monitor.md#loading-a-program-over-the-serial-port)): its
lines end with CR, the only line end the monitor accepts.

If you see only junk bytes (`$F0`–`$FF` and the like), the line settings
don't match or the signal is bad: check the baud rate, that ground is
connected, that TX and RX are crossed, and that the adapter is 5 V TTL, not
RS-232. Junk that keeps coming with the board switched off is noise on an
unconnected wire.

## Interrupts

The ACIA can interrupt on a received byte (command bit 1 = 0). That would let
a program receive at full speed into a buffer. Its IRQ output goes to the
**J3** jumper block, where it can be connected to /IRQ or /NMI. Neither ROM
uses it, and both interrupt handlers would treat it as a key press, so an
interrupt-driven serial driver also needs its own IRQ handler.

## In the emulator

The **Serial** tab is a terminal connected to the ACIA. **Send to serial…**
sends a file with a gap between characters (`charGapMicros` in
`machine.json`, 600 µs by default). See [The emulator](13-emulator.md).
