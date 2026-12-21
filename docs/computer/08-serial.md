# 8. The serial port

The **W65C51N** ACIA at `$8400` is a UART. Both ROMs use it as a second
console. Datasheet: [W65C51S.PDF](../datasheets/W65C51S.PDF).

## Registers

| Address | Read | Write |
| --- | --- | --- |
| `$8400` | Received byte | Byte to send |
| `$8401` | Status | Programmed reset (any value) |
| `$8402` | Command | Command |
| `$8403` | Control | Control |

### `$8401` Status (R)

| Bit | Function |
| --- | --- |
| 7 | Interrupt pending; cleared by reading this register |
| 6 | /DSR level |
| 5 | /DCD level |
| 4 | Transmit data register empty: **not valid on the W65C51N** (below) |
| 3 | Receive data register full: a byte is waiting |
| 2 | Overrun: a byte was lost |
| 1 | Framing error |
| 0 | Parity error |

### `$8402` Command (R/W)

| Bits | Function | ROM value `$0B` |
| --- | --- | --- |
| 5–7 | Parity | None |
| 4 | Receiver echo | Off |
| 2–3 | Transmit interrupt and /RTS | /RTS low, transmit interrupt off |
| 1 | Receive interrupt: 1 = disabled | Disabled |
| 0 | DTR: 1 = on | On |

### `$8403` Control (R/W)

| Bits | Function | ROM value `$1F` |
| --- | --- | --- |
| 7 | Stop bits: 0 = 1 | 1 |
| 5–6 | Word length: 00 = 8 bits | 8 |
| 4 | Receiver clock: 1 = baud rate generator | Generator |
| 0–3 | Baud rate | `1111` = 19,200 at 1.8432 MHz |

Line settings: **19,200 baud, 8 data bits, no parity, 1 stop bit**, no flow
control, polled.

## Transmitting

> **Note:** on the W65C51N, status bit 4 does not show when a byte has been
> sent. Wait one byte time (about 520 µs, 960 cycles) after each write to
> `$8400`.

| Routine | File | Delay |
| --- | --- | --- |
| `acia_delay` | `6502/boot/hardware/acia.s` | About 3,100 cycles |
| `ACIAdelay` | `6502/basic/min_mon.s` | About 3,100 cycles |
| `OUTCH` loop | `6502/boot/boot.s` | About 1,300 cycles |

The delays are counted in cycles: a faster CPU clock needs longer loops.

## Sending and receiving

```asm
; Send A
serial_out:
        sta ACIA_DATA
        jmp acia_delay          ; wait until it has gone

; Wait for a byte, return it in A
serial_in:
        lda ACIA_STATUS
        and #%00001000          ; byte waiting?
        beq serial_in
        lda ACIA_DATA
        rts
```

The ACIA holds one received byte. A byte that is not read before the next
one arrives is lost, and status bit 2 is set.

## Interrupts

With command bit 1 = 0, the ACIA interrupts on each received byte. Its IRQ
output goes to J3, which joins it to /IRQ or /NMI
([The IRQ line](04-cpu.md#the-irq-line)). The ROMs poll the ACIA and do not
use its interrupt; their handlers would take it as a key.

## Connecting a PC

Header **J6** takes a 6-pin FTDI-style USB-to-serial adapter with **5 V
TTL** levels, not RS-232. The board's TX goes to the adapter's RX, and RX
to TX. Pinout: [Connectors](../appendix/d-connectors.md#j6-serial).

| Signal | ACIA pin |
| --- | --- |
| TX | TxD (10) |
| RX | RxD (12) |
| RTS | /RTS (8) |
| /CTS | Tied low: always clear to send |
| /DCD, /DSR, DTR | Joined on the board |

On Linux the port is `/dev/ttyUSB0` or `/dev/ttyACM0`. Opening it needs
membership of the `dialout` group (`sudo usermod -aG dialout $USER`, then
log in again).

| Program | Use |
| --- | --- |
| CuteCom | Set **Char delay** to 2 ms, then **Send file** |
| picocom | `picocom -b 19200 /dev/ttyUSB0`; quit with Ctrl+A Ctrl+X. No character delay |
| minicom | `minicom -b 19200 -D /dev/ttyUSB0`; Ctrl+A T sets the character delay |
| tio | Reconnects when the adapter is unplugged |

Line end: CR. Character delay: 2 ms
([Loading a program](05-monitor.md#loading-a-program-over-the-serial-port)).
