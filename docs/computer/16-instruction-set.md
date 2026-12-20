# B. 65C02 instruction set

The instructions of the W65C02S, grouped by what they do, from the project's
own notes (`docs/datasheets/6502 assembler operations.md`). For opcodes, cycle
counts and addressing modes, see the [W65C02S datasheet](../datasheets/w65c02s.pdf).

Instructions marked with the 65C02 in [CPU, clock, reset and
interrupts](03-cpu-clock-reset.md#the-w65c02s) (`BRA`, `STZ`, `PHX`, `PHY`,
`PLX`, `PLY`, `TRB`, `TSB`, `BBR`, `BBS`, `RMB`, `SMB`, `WAI`, `STP`) don't exist
on the original NMOS 6502.

<!-- include: ../datasheets/6502 assembler operations.md -->
