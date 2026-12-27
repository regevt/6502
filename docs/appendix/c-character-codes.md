# C. Character codes

## Keyboard

| Key | Code | | Key | Code |
| --- | --- | --- | --- | --- |
| Enter | `$0D` | | ↑ | `$0B` |
| Backspace | `$08` | | ↓ | `$0A` |
| Tab | `$09` | | ← | `$1C` |
| Esc | `$1B` | | → | `$0C` |
| Space | `$20` | | Ctrl+A – Ctrl+Z | `$01`–`$1A` |

Letters are small, `$61`–`$7A`, or capitals with Shift or Caps Lock,
`$41`–`$5A`. Digits and punctuation give their
ASCII codes. The keypad gives its digits and signs. Function keys, Home,
End, Page Up and Page Down give no code.

## Console control characters

| Code | Action |
| --- | --- |
| `$07` | Nothing |
| `$08` | Cursor left, erase |
| `$09` | Cursor right 4 columns |
| `$0A` | Cursor down, scroll at the bottom |
| `$0D` | Cursor to column 1 |
| `$11`, `$12`, `$13`, `$14` | Cursor up, down, right, left |
| `$1B` | Escape sequence ([The text console](../graphics-card/10-console.md#escape-sequences)) |

The monitor's `ECHO` sends CR as CR LF.

## ASCII

| | `$_0` | `$_1` | `$_2` | `$_3` | `$_4` | `$_5` | `$_6` | `$_7` | `$_8` | `$_9` | `$_A` | `$_B` | `$_C` | `$_D` | `$_E` | `$_F` |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `$2_` | SP | `!` | `"` | `#` | `$` | `%` | `&` | `'` | `(` | `)` | `*` | `+` | `,` | `-` | `.` | `/` |
| `$3_` | `0` | `1` | `2` | `3` | `4` | `5` | `6` | `7` | `8` | `9` | `:` | `;` | `<` | `=` | `>` | `?` |
| `$4_` | `@` | `A` | `B` | `C` | `D` | `E` | `F` | `G` | `H` | `I` | `J` | `K` | `L` | `M` | `N` | `O` |
| `$5_` | `P` | `Q` | `R` | `S` | `T` | `U` | `V` | `W` | `X` | `Y` | `Z` | `[` | `\` | `]` | `^` | `_` |
| `$6_` | `` ` `` | `a` | `b` | `c` | `d` | `e` | `f` | `g` | `h` | `i` | `j` | `k` | `l` | `m` | `n` | `o` |
| `$7_` | `p` | `q` | `r` | `s` | `t` | `u` | `v` | `w` | `x` | `y` | `z` | `{` | `\|` | `}` | `~` | DEL |

The graphics card's tile font (`6502/boot/hardware/font.s`) has the
characters `$20`–`$7E` and a solid block.
