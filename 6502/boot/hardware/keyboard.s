; Pointers in zero page, buffer in page 3: page 2 ($0200-$027F) is
; Wozmon's input line (IN), so the two must not share it.
kb_wptr = $2D
kb_rptr = $2E
kb_flags = $2F

kb_buffer = $0300  ; 256-byte kb buffer 0300-03ff

; In page 2, after the input line: the interrupt changes them while a program
; runs, too, so they can't be with the shell's variables. (BASIC has them there.)
kb_state  = $0297
kb_code   = $0298
kb_parity = $0299

.include "ps2.s"
