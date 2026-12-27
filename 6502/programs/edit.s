.setcpu "65C02"
;==============================================================================
;  edit -- the full-screen text editor (the shell's "edit" command)
;==============================================================================
;
;  "edit hello.s" makes the shell load edit.prg at the top of memory and the
;  file at TEXT. Then it calls edit.prg with A/X = edit_table (boot/shell.s):
;  the addresses of what the editor needs from the ROM. The table's "s_args"
;  points to:
;    a_end   = the address after the text's last byte (TEXT for a new file)
;    a_name  = its name
;    a_line  = the line to go to; if that's 0, a_place = the position
;    a_note  = a message to start with (0: none)
;  It returns when the user quits (A = EDIT_QUIT), or presses Ctrl+R in an
;  assembly source (A = EDIT_RUN). Then the file is saved, and a_place is the
;  cursor's position, to come back to. A = EDIT_OLD: the ROM is another version.
;
;  The shell and its SD card routines are in use while this runs, so it keeps
;  away from their zero page ($10-$1D) and from the monitor's ($24-$2F).
;
;  How the text is kept
;  --------------------
;  In memory a line ends with one LF ($0A), whatever the file has; "line_kind"
;  remembers what to write back. The free memory is a gap at the cursor:
;
;    TEXT      gap_start          gap_end          text_end      TEXT_TOP
;    | before the cursor | free ... | after the cursor | cut lines |
;
;  Typing a letter puts it at gap_start. Moving the cursor moves bytes from
;  one side of the gap to the other. So there are two ways to give a place:
;    a position: the address it would have without the gap. The cursor's is
;                gap_start. Moving the cursor doesn't change positions.
;    a pointer:  where the byte really is (to_pointer, to_position).
;
;  What is on the screen
;  ---------------------
;  Row 1 is the top bar, rows 2-29 show text, row 30 is the bottom bar. A line
;  that is too long goes on in the next row. row_lo/row_hi hold the position
;  where each row starts, so after a change only the rows from there on are
;  drawn, and drawing stops when the rest just moved along.
;
;  Assembly sources
;  ----------------
;  They are shown on black, with colours. The card prints the character under
;  the blinking cursor again when the cursor leaves it, and in white then. So
;  the row the cursor was in is always drawn again (draw_until).

.macpack longbranch               ; jeq, jne...: branches that reach any distance

EDIT_VERSION = 1                  ; these four: the same as in boot/shell.s
EDIT_QUIT    = 0
EDIT_RUN     = 1
EDIT_OLD     = 2

VDP_BASE = $8800                  ; the graphics card: prints what it's sent

TEXT     = $0400
.import __MAIN_START__, __BSS_RUN__, __BSS_SIZE__
TEXT_TOP = __MAIN_START__         ; this program: the Makefile says where
.assert __BSS_RUN__ + __BSS_SIZE__ <= $7A00, lderror, "edit.prg runs into the shell's variables: lower its START in the Makefile"

ROWS      = 28                    ; rows of text
INPUT_MAX = 40
SPARE     = 16                    ; the gap never gets smaller than this

LF    = $0A
CR    = $0D
ESC   = $1B
LEFT  = $1C                       ; the arrow keys
RIGHT = $0C
UP    = $0B
DOWN  = $0A

CTRL  = '@'                       ; Ctrl+A is 'A' - CTRL

.macro MOVE16 from, to
  lda from
  sta to
  lda from + 1
  sta to + 1
.endmacro

.macro INC16 what
  inc what
  bne :+
  inc what + 1
:
.endmacro

.macro DEC16 what
  lda what
  bne :+
  dec what + 1
:
  dec what
.endmacro

; Z set if the two are equal.
.macro SAME16 one, other
  lda one
  cmp other
  bne :+
  lda one + 1
  cmp other + 1
:
.endmacro

; Carry set if one >= other.
.macro COMPARE16 one, other
  lda one
  cmp other
  lda one + 1
  sbc other + 1
.endmacro

.macro SET16 what, value
  lda #<(value)
  sta what
  lda #>(value)
  sta what + 1
.endmacro

.macro SAY text
  lda #<text
  ldx #>text
  jsr say
.endmacro

.segment "ZEROPAGE"
            .res $30              ; not ours: see above
gap_start: .res 2                 ; the cursor: the first free byte
gap_end:   .res 2                 ; the first byte after the gap
text_end:  .res 2                 ; the first byte after the text
ptr:       .res 2                 ; the byte being read
src:       .res 2                 ; copying from
dst:       .res 2                 ; copying to
count:     .res 2
place:     .res 2                 ; a position, given to or by a routine
start:     .res 2                 ; back_rows: where a line or row starts
column:    .res 1                 ; the column in the row, from 0
char:      .res 1

top:         .res 2               ; the position of the first row
cur_line:    .res 2               ; the cursor's line, from 1
total_lines: .res 2
gutter:      .res 1               ; the line number and the spaces around it
columns:     .res 1               ; characters in a row, after that
first_digit: .res 1               ; the first of "digits" to print
cur_row:     .res 1               ; the cursor's row, 0-27
cur_column:  .res 1               ; and column in it
want_column: .res 1               ; the column up and down try to keep
keep_want:   .res 1               ; not 0: this key keeps want_column
draw_first:  .res 1               ; the first row to draw again (ROWS: none)
draw_full:   .res 1               ; not 0: draw everything from top
draw_to_end: .res 1               ; not 0: lines came or went
recenter:    .res 1               ; not 0: put the cursor mid-screen
moved:       .res 2               ; how far the text after the cursor moved
row:         .res 1               ; draw: the row being drawn
row_line:    .res 2               ; its line number
line_starts: .res 1               ; not 0: a line starts in this row
ended:       .res 1               ; not 0: the text has ended
changed:     .res 1               ; not 0: there's something to save
line_kind:   .res 1               ; 0: LF, 1: CR LF, 2: CR ($FF: none seen yet)
key:         .res 1
last_key:    .res 1
message:     .res 1               ; not 0: the bottom bar shows a message
clip_lines:  .res 2               ; how many lines were cut or copied
clip_used:   .res 2               ; bytes: take_line
add_lf:      .res 1
saved_place: .res 2
steps:       .res 1               ; back_rows: rows still to go
ring_next:   .res 1               ; back_rows: the last 32 rows of a line
ring_count:  .res 1
number:      .res 2               ; for to_digits
digits:      .res 5
input_used:  .res 1
wrapped:     .res 1               ; find: 1 = gone back to the top
asm_mode:    .res 1               ; not 0: the file is an assembly source
run_request: .res 1               ; not 0: Ctrl+R: the shell should run it
draw_until:  .res 1               ; draw at least up to this row
paint_state: .res 1               ; what we're in the middle of: see paint
paint_after: .res 1               ; the state after this word
paint_quote: .res 1
paint_now:   .res 1               ; the colour of this character
paint_shown: .res 1               ; the colour the card prints in

save_len:    .res 2

.segment "BSS"
services:                         ; a copy of edit_table
s_version:   .res 2
s_args:      .res 2
s_get_char:  .res 2
s_is_asm:    .res 2               ; carry set: the file is an assembly source
s_save:      .res 2               ; save A/X bytes at TEXT to the file. Carry
SERVICES = * - services           ; set: it failed, A/X = why, in words
args:                             ; a copy of what s_args points to
a_end:       .res 2
a_name:      .res 2
a_place:     .res 2
a_line:      .res 2
a_note:      .res 2
ARGS = * - args
row_lo:      .res ROWS + 1        ; where each row starts, and the one after
row_hi:      .res ROWS + 1        ; the last ($FFFF: the text ended before it)
ring_lo:     .res 32
ring_hi:     .res 32
input:       .res INPUT_MAX + 1   ; what's typed in the bottom bar
find_text:   .res INPUT_MAX + 1   ; what "find" looks for

.segment "CODE"

;==============================================================================
;  Start, keys, end
;==============================================================================

editor:
  sta ptr
  stx ptr + 1
  ldy #SERVICES - 1
@service:
  lda (ptr), y
  sta services, y
  dey
  bpl @service
  lda s_version
  cmp #<EDIT_VERSION
  bne @old
  lda s_version + 1
  cmp #>EDIT_VERSION
  beq @start
@old:
  lda #EDIT_OLD
  rts
@start:
  MOVE16 s_args, ptr
  ldy #ARGS - 1
@arg:
  lda (ptr), y
  sta args, y
  dey
  bpl @arg

  stz changed
  stz last_key
  stz message
  stz clip_lines
  stz clip_lines + 1
  stz want_column
  stz cur_row
  stz cur_column
  stz gutter                      ; refresh sets it
  stz find_text
  stz keep_want
  stz run_request
  stz draw_until
  jsr @is_asm                     ; (carry set: yes)
  lda #0
  rol
  sta asm_mode
  beq @blue
  jsr put_inline                  ; white on black
  .byte ESC, "[37;40m", 0
@blue:
  lda #$FF
  sta line_kind
  MOVE16 a_end, gap_start
  jsr to_lines                    ; one LF for every line end
  MOVE16 total_lines, cur_line    ; the cursor is at the end...
  SET16 gap_end, TEXT_TOP
  SET16 text_end, TEXT_TOP
  SET16 top, TEXT
  MOVE16 a_place, place
  COMPARE16 gap_start, place      ; (if the text is long enough)
  bcs @place
  SET16 place, TEXT
@place:
  jsr move_to                     ; ...now it's where it should be
  MOVE16 a_line, number
  ora number                      ; (A = the high byte)
  beq @no_line
  jsr go_to_line
@no_line:

  lda #1
  sta draw_full
  stz recenter
  jsr bottom_bar
  lda a_note
  ldx a_note + 1                  ; (no message is in page 0)
  beq @loop
  jsr say

@loop:
  jsr refresh
  jsr get_char
  sta key
  lda message                     ; a message goes away with the next key
  beq @no_message
  jsr bottom_bar
@no_message:
  stz keep_want
  jsr do_key
  bcs @quit
  lda key
  sta last_key
  bra @loop
@quit:
  MOVE16 s_args, ptr
  ldy #a_place - args
  lda gap_start
  sta (ptr), y
  iny
  lda gap_start + 1
  sta (ptr), y
  jsr put_inline                  ; back to an empty screen, in blue
  .byte ESC, "[37;44m", ESC, "[2J", 0
  lda run_request                 ; EDIT_QUIT or EDIT_RUN
  rts
@is_asm:
  jmp (s_is_asm)

get_char:                         ; wait for a key: A
  jmp (s_get_char)

; Do what the key asks. Out: carry set = quit.
do_key:
  lda key
  cmp #' '
  bcs @letter
  ldx #KEY_COUNT - 1
@look:
  cmp key_codes, x
  beq @found
  dex
  bpl @look
  clc                             ; no meaning: ignore it
  rts
@found:
  cmp #'Q' - CTRL
  beq @quit
  cmp #'R' - CTRL
  beq key_run
  txa
  asl
  tax
  jsr @call
  clc
  rts
@call:
  jmp (key_routines, x)
@quit:
  jmp key_quit
@letter:
  cmp #$7F
  bcs @done
  jsr insert
@done:
  clc
  rts

key_codes:
  .byte LEFT, RIGHT, UP, DOWN, $08, CR, $09
  .byte 'A' - CTRL, 'E' - CTRL, 'U' - CTRL, 'D' - CTRL
  .byte 'X' - CTRL, 'C' - CTRL, 'V' - CTRL
  .byte 'S' - CTRL, 'F' - CTRL, 'N' - CTRL, 'G' - CTRL, 'Q' - CTRL, 'R' - CTRL
KEY_COUNT = * - key_codes
key_routines:
  .word key_left, key_right, key_up, key_down, key_backspace, key_enter, key_tab
  .word key_home, key_end, key_page_up, key_page_down
  .word key_cut, key_copy, key_paste
  .word key_save, key_find, key_find_next, key_go_to       ; (do_key knows Ctrl+Q and Ctrl+R)

; Save, and leave the editor to assemble and run. Carry clear = stay.
key_run:
  lda asm_mode
  beq @no
  lda changed
  beq @run
  jsr key_save
  lda changed
  beq @run
  clc                             ; it can't be saved: the bar says why
  rts
@run:
  inc run_request
  sec
  rts
@no:
  SAY text_not_asm
  clc
  rts

; Quit: carry set = yes. Asks about changes first.
key_quit:
  lda changed
  beq @yes
  lda #<text_quit
  ldx #>text_quit
  jsr start_say
@ask:
  jsr get_char
  cmp #ESC
  beq @no
  and #%11011111                  ; capitals
  cmp #'N'
  beq @throw_away
  cmp #'Y'
  bne @ask
  jsr end_bar
  jsr key_save
  lda changed                     ; it wasn't saved: stay, with the reason
  beq @yes
  clc
  rts
@no:
  jsr end_bar
  jsr bottom_bar
  clc
  rts
@throw_away:
  jsr end_bar
@yes:
  sec
  rts

;==============================================================================
;  Moving
;==============================================================================

key_left:
  SAME16 gap_start, text_address
  beq @done
  MOVE16 gap_start, place
  DEC16 place
  jmp move_to
@done:
  rts

key_right:
  SAME16 gap_end, text_end
  beq @done
  MOVE16 gap_start, place
  INC16 place
  jmp move_to
@done:
  rts

key_up:
  inc keep_want
  ldx cur_row
  beq @above
  dex
  jmp go_to_row
@above:                           ; the row before the screen's first
  SAME16 top, text_address
  beq @done
  MOVE16 top, place
  lda #1
  jsr back_rows
  jmp go_to_place
@done:
  rts

key_down:
  inc keep_want
  ldx cur_row
  inx
  ; falls through
; Go to row X (up to ROWS), at column want_column. Nothing if there's no such
; row.
go_to_row:
  lda row_hi, x
  cmp #$FF
  beq key_done
  sta place + 1
  lda row_lo, x
  sta place
  ; falls through
; Go to column want_column in the row that starts at place, or to its end if
; it's shorter.
go_to_place:
  jsr to_pointer
  stz column
@next:
  MOVE16 ptr, src                 ; the place before this character
  lda column
  cmp want_column
  bcs @here
  jsr next_char
  bcs @here
  cmp #LF
  beq @here
  jsr next_column
  bcc @next                       ; carry set: the next row starts
@here:
  MOVE16 src, ptr
  jsr to_position
  jmp move_to
key_done:
  rts

key_home:
  jsr line_start
  jmp move_to

key_end:
  MOVE16 gap_end, ptr
@next:
  MOVE16 ptr, src
  jsr next_char
  bcs @here
  cmp #LF
  bne @next
@here:
  MOVE16 src, ptr
  jsr to_position
  jmp move_to

; Page down: the last row becomes the first.
key_page_down:
  lda row_hi + ROWS               ; the end is on the screen already
  cmp #$FF
  beq @end
  inc keep_want
  lda row_lo + ROWS - 1
  sta top
  sta place
  lda row_hi + ROWS - 1
  sta top + 1
  sta place + 1
  inc draw_full
  jmp go_to_place
@end:
  MOVE16 text_end, ptr
  jsr to_position
  jmp move_to

; Page up: the first row becomes the last.
key_page_up:
  SAME16 top, text_address
  beq @start
  inc keep_want
  MOVE16 top, place
  lda #ROWS - 1
  jsr back_rows
  MOVE16 place, top
  inc draw_full
  jmp go_to_place
@start:
  SET16 place, TEXT
  ; falls through

; Move the cursor to position place. Counts cur_line along.
move_to:
  COMPARE16 place, gap_start
  bcs @right
@left:
  DEC16 gap_start
  DEC16 gap_end
  lda (gap_start)
  sta (gap_end)
  cmp #LF
  bne @left_next
  DEC16 cur_line
@left_next:
  SAME16 gap_start, place
  bne @left
  rts
@right:
  SAME16 gap_start, place
  beq @done
  lda (gap_end)
  sta (gap_start)
  cmp #LF
  bne @right_next
  INC16 cur_line
@right_next:
  INC16 gap_start
  INC16 gap_end
  bra @right
@done:
  rts

; place = the start of the cursor's line.
line_start:
  MOVE16 gap_start, place
; place = the start of the line that position place is in (not after the
; cursor).
line_start_of_place:
@back:
  SAME16 place, text_address
  beq @done
  MOVE16 place, src
  DEC16 src
  lda (src)
  cmp #LF
  beq @done
  MOVE16 src, place
  bra @back
@done:
  rts

; Go back A rows (1-32) from the row that starts at place. The place after it
; must not be past the cursor. Stops at the start of the text.
back_rows:
  sta steps
@line:
  SAME16 place, text_address
  jeq @done
  lda steps
  jeq @done
  MOVE16 place, dst               ; dst = the last place before it
  DEC16 dst
  MOVE16 dst, place
  jsr line_start_of_place
  MOVE16 place, start
  stz ring_next
  stz ring_count
  stz column
@push:                            ; remember where each row starts
  ldx ring_next
  lda start
  sta ring_lo, x
  lda start + 1
  sta ring_hi, x
  inx
  txa
  and #31
  sta ring_next
  lda ring_count
  cmp #32
  bcs @walk
  inc ring_count
@walk:
  SAME16 start, dst
  beq @pop
  lda (start)
  tax
  INC16 start
  txa
  jsr next_column
  bcs @push
  bra @walk
@pop:
  lda ring_next
  dec
  and #31
  sta ring_next
  tax
  lda ring_lo, x
  sta place
  lda ring_hi, x
  sta place + 1
  dec steps
  beq @done
  dec ring_count
  bne @pop
  jmp @line
@done:
  rts

;==============================================================================
;  Changing the text
;==============================================================================

key_enter:
  lda #LF
  bra insert
key_tab:
  lda #' '
  jsr insert
  lda #' '
  ; falls through

; Insert character A at the cursor.
insert:
  sta char
  lda #1
  ldx #0
  jsr room
  bcs @full
  jsr mark
  lda char
  sta (gap_start)
  INC16 gap_start
  INC16 moved
  lda char
  cmp #LF
  bne @done
  INC16 cur_line
  INC16 total_lines
  inc draw_to_end
@done:
  jmp set_changed
@full:
  SAY text_full
  rts

key_backspace:
  SAME16 gap_start, text_address
  beq @done
  jsr mark
  DEC16 gap_start
  DEC16 moved
  lda (gap_start)
  cmp #LF
  bne @changed
  DEC16 cur_line
  DEC16 total_lines
  inc draw_to_end
@changed:
  jmp set_changed
@done:
  rts

set_changed:
  lda changed
  bne @done
  inc changed
  jsr top_bar
@done:
  rts

; The text changes at the cursor: draw again from its row.
mark:
  COMPARE16 gap_start, top
  bcs @on_screen
  inc recenter                    ; it's above the screen
  rts
@on_screen:
  jsr find_row
  cpx draw_first
  bcs @done
  stx draw_first
@done:
  rts

; Is there room for A (low), X (high) more bytes? Carry set = no.
; A file with CR LF line ends needs one more byte for each line to save it.
room:
  sta count
  stx count + 1
  sec
  lda gap_end
  sbc gap_start
  sta dst
  lda gap_end + 1
  sbc gap_start + 1
  sta dst + 1
  lda line_kind
  cmp #1
  bne @spare
  sec
  lda dst
  sbc total_lines
  sta dst
  lda dst + 1
  sbc total_lines + 1
  sta dst + 1
  bcc @no
@spare:
  sec
  lda dst
  sbc #SPARE
  sta dst
  lda dst + 1
  sbc #0
  sta dst + 1
  bcc @no
  COMPARE16 dst, count
  bcc @no
  clc
  rts
@no:
  sec
  rts

; ---- cut, copy, paste ----

key_cut:
  jsr take_line
  bcs @done
  jsr mark
  clc                             ; take it out: the gap grows over it
  lda gap_end
  adc clip_used
  sta gap_end
  lda gap_end + 1
  adc clip_used + 1
  sta gap_end + 1
  lda add_lf                      ; (the last line may have no LF)
  bne @lines
  DEC16 total_lines
@lines:
  inc draw_to_end
  jsr set_changed
@done:
  rts

key_copy:
  jsr take_line
  bcs @done
  clc                             ; on to the next line
  lda gap_start
  adc clip_used
  sta place
  lda gap_start + 1
  adc clip_used + 1
  sta place + 1
  jsr move_to
  SAY text_copied
@done:
  rts

; Go to the start of the line and add the line to the cut lines (or start
; again, if the last key wasn't cut or copy).
; Out: clip_used = its length; add_lf not 0 = it had no LF, so the copy got one.
; Carry set = nothing done.
take_line:
  jsr key_home
  stz add_lf
  MOVE16 gap_end, ptr
@measure:
  jsr next_char
  bcs @no_lf
  cmp #LF
  bne @measure
  bra @measured
@no_lf:
  inc add_lf
@measured:
  sec
  lda ptr
  sbc gap_end
  sta clip_used
  lda ptr + 1
  sbc gap_end + 1
  sta clip_used + 1
  ora clip_used
  bne @something
  sec                             ; the empty line at the end
  rts
@something:
  lda last_key
  cmp #'X' - CTRL
  beq @add
  cmp #'C' - CTRL
  beq @add
  jsr empty_clip
@add:
  clc                             ; how much it takes
  lda clip_used
  adc add_lf
  pha
  lda clip_used + 1
  adc #0
  tax
  pla
  jsr room                        ; (leaves it in count)
  bcc @fits
  SAY text_full
  sec
  rts
@fits:
  ; Move everything after the gap down by count, into the gap.
  MOVE16 gap_end, src
  sec
  lda gap_end
  sbc count
  sta dst
  sta gap_end
  lda gap_end + 1
  sbc count + 1
  sta dst + 1
  sta gap_end + 1
  sec
  lda text_end
  sbc count
  sta text_end
  lda text_end + 1
  sbc count + 1
  sta text_end + 1
  sec
  lda #<TEXT_TOP
  sbc src
  sta count
  lda #>TEXT_TOP
  sbc src + 1
  sta count + 1
  jsr copy_up                     ; leaves dst after the last byte
  MOVE16 gap_end, src             ; and add a copy of the line at the end
  MOVE16 clip_used, count
  jsr copy_up
  lda add_lf
  beq @done
  lda #LF
  sta TEXT_TOP - 1
@done:
  INC16 clip_lines
  clc
  rts

; Forget the cut lines: the text after the gap moves up over them.
empty_clip:
  stz clip_lines
  stz clip_lines + 1
  sec
  lda text_end                    ; count = the text after the gap
  sbc gap_end
  sta count
  lda text_end + 1
  sbc gap_end + 1
  sta count + 1
  MOVE16 text_end, src
  SET16 dst, TEXT_TOP
  jsr copy_down
  MOVE16 dst, gap_end
  SET16 text_end, TEXT_TOP
  rts

key_paste:
  sec                             ; how much is there?
  lda #<TEXT_TOP
  sbc text_end
  sta count
  lda #>TEXT_TOP
  sbc text_end + 1
  sta count + 1
  ora count
  bne @something
  SAY text_no_clip
  rts
@something:
  jsr key_home                    ; whole lines go above this one
  clc
  lda count
  adc clip_lines                  ; (their CRs, in a file with CR LF)
  pha
  lda count + 1
  adc clip_lines + 1
  tax
  pla
  jsr room
  bcc @fits
  SAY text_full
  rts
@fits:
  jsr mark
  MOVE16 text_end, src
@next:
  lda (src)
  sta (gap_start)
  cmp #LF
  bne @same_line
  INC16 cur_line
  INC16 total_lines
@same_line:
  INC16 gap_start
  INC16 src
  lda src
  cmp #<TEXT_TOP
  bne @next
  lda src + 1
  cmp #>TEXT_TOP
  bne @next
  inc draw_to_end
  jmp set_changed

; Copy count bytes from src to dst, first byte first (dst may be just below
; src). Leaves dst after the last byte.
copy_up:
  ldy #0
  ldx count + 1
  beq @rest
@page:
  lda (src), y
  sta (dst), y
  iny
  bne @page
  inc src + 1
  inc dst + 1
  dex
  bne @page
@rest:
  cpy count
  beq @done
  lda (src), y
  sta (dst), y
  iny
  bra @rest
@done:
  clc
  tya
  adc dst
  sta dst
  bcc @same_page
  inc dst + 1
@same_page:
  rts

; Copy the count bytes that end before src to where they end before dst, last
; byte first (dst may be just above src). Leaves dst at the first byte.
copy_down:
  ldx count + 1
  beq @rest
@page:                            ; whole pages
  dec src + 1
  dec dst + 1
  ldy #0
@byte:
  dey
  lda (src), y
  sta (dst), y
  tya
  bne @byte
  dex
  bne @page
@rest:                            ; and what's left
  sec
  lda src
  sbc count
  sta src
  bcs @same_page
  dec src + 1
@same_page:
  sec
  lda dst
  sbc count
  sta dst
  bcs @start
  dec dst + 1
@start:
  ldy count
@next:
  cpy #0
  beq @done
  dey
  lda (src), y
  sta (dst), y
  bra @next
@done:
  rts

;==============================================================================
;  Find, go to line
;==============================================================================

key_find:
  lda #<text_find
  ldx #>text_find
  jsr ask
  jcs find_done
  lda input_used                  ; just Enter: the same as last time
  beq key_find_next
  ldx #INPUT_MAX
@keep:
  lda input, x
  sta find_text, x
  dex
  bpl @keep
  ; falls through
key_find_next:
  lda find_text
  jeq find_done
  stz wrapped
  MOVE16 gap_end, ptr             ; from the character after the cursor
  jsr next_char
  bcs @from_top
@next:
  lda wrapped                     ; back where we started?
  beq @try
  lda gap_end
  cmp ptr
  lda gap_end + 1
  sbc ptr + 1
  bcc @not_found
@try:
  MOVE16 ptr, src                 ; does it start here?
  ldy #0
@compare:
  lda find_text, y
  beq @found
  jsr small_letter
  sta char
  jsr next_char
  bcs @differs
  jsr small_letter
  iny
  cmp char
  beq @compare
@differs:
  MOVE16 src, ptr                 ; no: one further
  jsr next_char
  bcc @next
@from_top:
  lda wrapped
  bne @not_found
  inc wrapped
  SET16 ptr, TEXT
  bra @next
@not_found:
  SAY text_not_found
  rts
@found:
  MOVE16 src, ptr
  jsr to_position
  jsr move_to
  lda wrapped
  beq find_done
  SAY text_from_top
find_done:
  rts

key_go_to:
  lda #<text_go_to
  ldx #>text_go_to
  jsr ask
  bcs find_done
  stz number
  stz number + 1
  ldy #0
@digit:
  lda input, y
  beq @end
  iny
  sec
  sbc #'0'
  bcc @bad
  cmp #10
  bcs @bad
  pha
  lda number + 1                  ; more than 4 digits' worth: the last line
  cmp #$0C
  bcs @big
  jsr times_ten
  pla
  clc
  adc number
  sta number
  bcc @digit
  inc number + 1
  bra @digit
@bad:
  SAY text_bad_line
  rts
@big:
  pla
  lda #$7F
  sta number + 1
@end:
  cpy #0                          ; nothing typed
  jeq find_done
  ; falls through
go_to_line:                       ; go to line number
  SET16 ptr, TEXT
  lda number
  ora number + 1
  beq @here                       ; line 0: the first one
@line:
  DEC16 number                    ; one line fewer to pass
  lda number
  ora number + 1
  beq @here
  MOVE16 ptr, src
@skip:
  jsr next_char
  bcs @last
  cmp #LF
  bne @skip
  bra @line
@last:                            ; there aren't that many: the last line
  MOVE16 src, ptr
@here:
  jsr to_position
  jmp move_to

times_ten:                        ; number = number * 10
  asl number
  rol number + 1
  lda number
  ldx number + 1
  asl number
  rol number + 1
  asl number
  rol number + 1
  clc
  adc number
  sta number
  txa
  adc number + 1
  sta number + 1
  rts

; A as a small letter. Keeps X and Y.
small_letter:
  cmp #'A'
  bcc @done
  cmp #'Z' + 1
  bcs @done
  ora #%00100000
@done:
  rts

;==============================================================================
;  Saving
;==============================================================================

key_save:
  SAY text_saving
  MOVE16 gap_start, saved_place
  MOVE16 text_end, ptr            ; put all the text together, at TEXT
  jsr to_position
  jsr move_to
  jsr to_file                     ; with the file's own line ends
  sec
  lda dst
  sbc #<TEXT
  sta save_len
  lda dst + 1
  sbc #>TEXT
  sta save_len + 1
  lda save_len
  ldx save_len + 1
  jsr @save
  php
  pha
  phx
  MOVE16 save_len, gap_start      ; and back
  clc
  lda gap_start + 1
  adc #>TEXT
  sta gap_start + 1
  jsr to_lines
  MOVE16 saved_place, place
  jsr move_to
  plx
  pla
  plp
  bcs @failed
  stz changed
  jsr top_bar
  SAY text_saved
  rts
@failed:
  jmp say                         ; what's wrong
@save:
  jmp (s_save)

.assert <TEXT = 0, error, "key_save adds only the high byte of TEXT"

; Change the line ends of the text at TEXT, up to gap_start (nothing after the
; gap): CR, LF and CR LF all become LF. Sets line_kind if it's $FF, gap_start
; and total_lines.
to_lines:
  SET16 src, TEXT
  SET16 dst, TEXT
  SET16 total_lines, 1
@next:
  SAME16 src, gap_start
  beq @end
  lda (src)
  sta char
  INC16 src
  lda char
  cmp #CR
  beq @cr
  cmp #LF
  bne @store
  lda #0
  bra @line
@cr:
  SAME16 src, gap_start
  beq @cr_only
  lda (src)
  cmp #LF
  bne @cr_only
  INC16 src
  lda #1
  bra @line
@cr_only:
  lda #2
@line:                            ; A = which kind it was
  ldx line_kind
  cpx #$FF
  bne @known
  sta line_kind
@known:
  INC16 total_lines
  lda #LF
  sta char
@store:
  lda char
  sta (dst)
  INC16 dst
  jmp @next
@end:
  MOVE16 dst, gap_start
  rts

; The other way round: LF becomes what line_kind says. Out: dst = the end.
to_file:
  MOVE16 gap_start, src
  MOVE16 gap_start, dst
  lda line_kind
  cmp #1
  beq @cr_lf
  cmp #2
  bne @done
@cr:                              ; LF → CR, from the end
  SAME16 src, text_address
  beq @done
  DEC16 src
  lda (src)
  cmp #LF
  bne @cr
  lda #CR
  sta (src)
  bra @cr
@cr_lf:                           ; every line gets one byte longer
  clc
  lda gap_start
  adc total_lines
  sta dst
  lda gap_start + 1
  adc total_lines + 1
  sta dst + 1
  DEC16 dst                       ; (the last one has no line end)
  lda dst
  pha
  lda dst + 1
  pha
@back:
  SAME16 src, text_address
  beq @expanded
  DEC16 src
  DEC16 dst
  lda (src)
  sta (dst)
  cmp #LF
  bne @back
  DEC16 dst
  lda #CR
  sta (dst)
  bra @back
@expanded:
  pla
  sta dst + 1
  pla
  sta dst
@done:
  rts

;==============================================================================
;  Reading the text
;==============================================================================

; A = the character at ptr; ptr moves on, over the gap too.
; Carry set = the end of the text. Keeps X and Y.
next_char:
  lda ptr
  cmp gap_start
  bne @not_gap
  lda ptr + 1
  cmp gap_start + 1
  bne @not_gap
  MOVE16 gap_end, ptr
@not_gap:
  lda ptr
  cmp text_end
  bne @not_end
  lda ptr + 1
  cmp text_end + 1
  beq @end                        ; (carry set)
@not_end:
  lda (ptr)
  inc ptr
  bne @done
  inc ptr + 1
@done:
  clc
@end:
  rts

; Count character A in column. Carry set = the row is full: the next character
; starts a new one (column = 0). Keeps X and Y.
next_column:
  cmp #$09
  beq @tab
  inc column
  lda column
@check:
  cmp columns
  bcc @done
  stz column
@done:
  rts
@tab:                             ; to the next multiple of 8
  lda column
  ora #%00000111
  inc
  sta column
  bra @check

; ptr = where position place really is.
to_pointer:
  COMPARE16 place, gap_start
  bcs @after
  MOVE16 place, ptr
  rts
@after:                           ; + the size of the gap
  sec
  lda gap_end
  sbc gap_start
  tax
  lda gap_end + 1
  sbc gap_start + 1
  tay
  txa
  clc
  adc place
  sta ptr
  tya
  adc place + 1
  sta ptr + 1
  rts

; place = the position of what's at ptr.
to_position:
  COMPARE16 ptr, gap_end
  bcs @after
  MOVE16 ptr, place
  rts
@after:                           ; - the size of the gap
  sec
  lda ptr
  sbc gap_end
  tax
  lda ptr + 1
  sbc gap_end + 1
  tay
  txa
  clc
  adc gap_start
  sta place
  tya
  adc gap_start + 1
  sta place + 1
  rts

;==============================================================================
;  Drawing
;==============================================================================

; Bring the screen up to date after a key.
refresh:
  jsr set_gutter
  lda recenter
  jne @recenter
  COMPARE16 gap_start, top
  bcs @not_above

  MOVE16 gap_start, place         ; the cursor is above the screen: which row?
  INC16 place
  lda #1
  jsr back_rows
  MOVE16 place, start
  SAME16 start, top               ; (the screen's first row got longer)
  beq @one_up
  MOVE16 gap_start, src           ; just one character up: one row up
  INC16 src
  SAME16 src, top
  beq @one_up
  jsr to_pointer                  ; does the row after it start at top?
  stz column
@row_above:
  jsr next_char
  jcs @recenter
  cmp #LF
  beq @row_ends
  jsr next_column
  bcc @row_above
@row_ends:
  jsr to_position
  SAME16 place, top
  jne @recenter
@one_up:
  MOVE16 start, top
  jmp @full

@not_above:
  lda draw_full
  jne @full
  lda asm_mode
  beq @from
  lda cur_row                     ; the row the cursor was in, too
  sta draw_until
  cmp draw_first
  bcs @from
  sta draw_first
@from:
  jsr find_row                    ; what to draw starts at the cursor's row,
  lda draw_first                  ; if not before it
  cmp #ROWS
  bcs @drawn                      ; nothing changed
  cpx draw_first
  bcs @draw
  stx draw_first
@draw:
  lda asm_mode
  beq @go
  ldx draw_first
  beq @go
  lda row_lo, x                   ; does a line go on in this row? Then the
  sta src                         ; colour of a word in the row above can
  lda row_hi, x                   ; change, too
  sta src + 1
  DEC16 src
  lda (src)
  cmp #LF
  beq @go
  dec draw_first
@go:
  jsr draw
@drawn:
  jsr below_screen
  bcc @visible

  MOVE16 gap_start, place         ; which row is the cursor in?
  INC16 place
  lda #1
  jsr back_rows
  lda place                       ; the first one below the screen: one row on
  cmp row_lo + ROWS
  bne @recenter
  lda place + 1
  cmp row_hi + ROWS
  bne @recenter
  lda row_lo + 1
  sta top
  lda row_hi + 1
  sta top + 1
  bra @full

@recenter:
  MOVE16 gap_start, place
  INC16 place
  lda #1 + ROWS / 2
  jsr back_rows
  MOVE16 place, top
@full:
  lda top
  sta row_lo
  lda top + 1
  sta row_hi
  lda #1
  sta draw_to_end
  stz draw_first
  jsr draw
  stz draw_full
  stz recenter
  jsr below_screen                ; (after a page down or up it can be)
  bcs @recenter

@visible:
  lda #ROWS                       ; nothing left to draw
  sta draw_first
  stz draw_to_end
  stz moved
  stz moved + 1

  jsr find_row
  stx cur_row
  lda row_lo, x                   ; and the column
  sta src
  lda row_hi, x
  sta src + 1
  stz column
@column:
  SAME16 src, gap_start
  beq @at_cursor
  lda (src)
  tax
  INC16 src
  txa
  jsr next_column
  bra @column
@at_cursor:
  lda column
  sta cur_column
  lda keep_want
  bne @wanted
  lda column
  sta want_column
@wanted:
  jmp position_bar                ; (puts the cursor back in the text)

; The numbers get as much room as the last line's needs, with 1 space before
; and 2 after them. If that changed, the rows have a new length.
set_gutter:
  MOVE16 total_lines, number
  jsr to_digits
  ldx #0
@zeros:
  lda digits, x
  cmp #'0'
  bne @digit
  inx
  bra @zeros
@digit:
  stx first_digit
  sec
  lda #5 + 3
  sbc first_digit
  cmp gutter
  beq @done
  sta gutter
  sec
  lda #80
  sbc gutter
  sta columns
  inc draw_full
  COMPARE16 gap_start, top
  bcs @top
  inc recenter                    ; the cursor is above the screen
  rts
@top:                             ; the first row starts somewhere else now
  MOVE16 top, place
  INC16 place
  lda #1
  jsr back_rows
  MOVE16 place, top
@done:
  rts

; Carry set if the cursor is after the last row.
below_screen:
  lda gap_start
  cmp row_lo + ROWS
  lda gap_start + 1
  sbc row_hi + ROWS
  rts

; X = the row the cursor is in: the last one that starts at or before it.
find_row:
  ldx #ROWS - 1
@look:
  lda gap_start
  cmp row_lo, x
  lda gap_start + 1
  sbc row_hi, x
  bcs @done
  dex
  bne @look
@done:
  rts

; Draw the rows from draw_first on. Unless draw_to_end is set, stop when the
; rest of the rows only moved by "moved".
draw:
  ldx draw_first
  stx row
  lda row_lo, x
  sta place
  lda row_hi, x
  sta place + 1

  ; Its line number: the cursor's, less the lines in between.
  MOVE16 cur_line, row_line
  MOVE16 place, src
@lines:
  SAME16 src, gap_start
  beq @counted
  lda (src)
  cmp #LF
  bne @same_line
  DEC16 row_line
@same_line:
  INC16 src
  bra @lines
@counted:

  lda #1                          ; does a line start in this row?
  sta line_starts
  SAME16 place, text_address
  beq @starts
  MOVE16 place, src
  DEC16 src
  lda (src)
  cmp #LF
  beq @starts
  stz line_starts
@starts:
  jsr paint_start
  jsr to_pointer
  stz ended
  lda row
  clc
  adc #2
  ldx #1
  jsr put_at

@row:
  jsr draw_row
  inc row
  ldx row
  lda ended
  bne @none
  jsr to_position                 ; where the next one starts
  ldx row
  lda draw_to_end
  bne @store
  lda asm_mode
  beq @compare
  cpx draw_until                  ; colours can change up to the line's end
  bcc @store
  beq @store
  lda line_starts
  beq @store
@compare:
  lda row_hi, x                   ; the same as before, but moved?
  cmp #$FF
  beq @store
  clc
  lda row_lo, x
  adc moved
  cmp place
  bne @store
  lda row_hi, x
  adc moved + 1
  cmp place + 1
  bne @store
  bra @rest_moved
@none:                            ; the text has ended
  lda draw_to_end
  bne @no_row
  lda row_hi, x                   ; it did here before, too
  cmp #$FF
  beq @done
@no_row:
  lda #$FF
  sta row_lo, x
  sta row_hi, x
  bra @next
@store:
  lda place
  sta row_lo, x
  lda place + 1
  sta row_hi, x
@next:
  cpx #ROWS
  bcs @done
  jmp @row
@done:
  rts

@rest_moved:
  lda row_hi, x
  cmp #$FF
  beq @done
  clc
  lda row_lo, x
  adc moved
  sta row_lo, x
  lda row_hi, x
  adc moved + 1
  sta row_hi, x
  inx
  cpx #ROWS + 1
  bcc @rest_moved
  rts

; Draw one row, from ptr, and go to the start of the next one on the screen.
draw_row:
  lda ended
  beq @text
  jmp @clear                      ; below the text
@text:
  lda line_starts
  beq @no_number
  MOVE16 row_line, number
  jsr to_digits
  ldx first_digit
  lda #' '
  sta VDP_BASE
@blank:                           ; spaces for the zeros in front
  lda digits, x
  cmp #'0'
  bne @digit
  lda #' '
  sta VDP_BASE
  inx
  bra @blank
@digit:
  lda digits, x
  sta VDP_BASE
  inx
  cpx #5
  bcc @digit
  lda #' '
  sta VDP_BASE
  sta VDP_BASE
  bra @numbered
@no_number:
  ldx gutter
  lda #' '
@space:
  sta VDP_BASE
  dex
  bne @space
@numbered:

  stz column
@next:
  jsr next_char
  bcs @end
  cmp #LF
  beq @line_end
  ldx asm_mode
  beq @painted
  jsr paint
@painted:
  cmp #$09
  beq @tab
  cmp #' '                        ; other control codes: a dot
  bcc @dot
  cmp #$7F
  bne @print
@dot:
  lda #'.'
@print:
  sta VDP_BASE
  inc column
  lda column
  cmp columns
  bcc @next
@full:                            ; the screen goes on to the next row itself
  stz line_starts
  jmp paint_white
@tab:
  lda #' '
  sta VDP_BASE
  inc column
  lda column
  cmp columns
  bcs @full
  and #%00000111
  bne @tab
  bra @next
@line_end:
  stz paint_state                 ; a new line
  INC16 row_line
  lda #1
  sta line_starts
  bra @clear
@end:
  inc ended
@clear:
  jsr paint_white
  jsr put_inline
  .byte ESC, "[K", CR, LF, 0
  rts

; ---- the colours of an assembly source ----

; What paint is in the middle of
PAINT_START   = 0                 ; before the label or the instruction
PAINT_REST    = 1                 ; after it, between words
PAINT_WORD    = 2                 ; a name or a number
PAINT_STRING  = 3
PAINT_COMMENT = 4

; The colours (the last digit of ESC[9xm, but white is ESC[37m)
GREY   = '0'                      ; comments
GREEN  = '2'                      ; text
YELLOW = '3'                      ; labels, also where they are used
BLUE   = '4'                      ; numbers
PINK   = '5'                      ; .directives
CYAN   = '6'                      ; instructions
WHITE  = '7'                      ; the rest

; Get ready to paint from position place: read the line's text before it.
paint_start:
  stz paint_state
  lda #WHITE
  sta paint_now
  sta paint_shown
  lda asm_mode
  beq @done
  lda line_starts
  bne @done
  MOVE16 place, start
  jsr line_start_of_place
  MOVE16 place, ptr
  MOVE16 start, place
@next:                            ; (all of it is before the gap)
  jsr next_char
  jsr paint_kind
  SAME16 ptr, place
  bne @next
@done:
  rts

; Set the colour for character A, the one before ptr. Keeps A.
paint:
  pha
  jsr paint_kind
  lda paint_now
  jsr paint_colour
  pla
  rts

paint_white:
  lda #WHITE
paint_colour:                     ; the colour to print in = A
  cmp paint_shown
  beq @done
  sta paint_shown
  jsr put_inline
  .byte ESC, "[", 0
  lda paint_shown
  eor #WHITE                      ; "3" for white, else "9"
  beq @white
  lda #'9' - '3'
@white:
  clc
  adc #'3'
  sta VDP_BASE
  lda paint_shown
  sta VDP_BASE
  lda #'m'
  sta VDP_BASE
@done:
  rts

; paint_now = the colour of character A, the one before ptr.
paint_kind:
  ldx paint_state
  cpx #PAINT_COMMENT
  beq @same
  cpx #PAINT_STRING
  jeq @string
  cpx #PAINT_WORD
  bne @new
  jsr is_name_char
  bcc @same
  ldx paint_after
  stx paint_state

@new:                             ; something new starts here
  ldx #WHITE
  stx paint_now
  cmp #' ' + 1
  bcc @same
  cmp #';'
  beq @comment
  cmp #'"'
  beq @quote
  cmp #$27
  beq @quote
  ldy paint_state                 ; Y = what it was
  ldx #PAINT_REST                 ; what comes after it
  stx paint_after
  cpy #PAINT_START
  bne @rest

  cmp #'.'
  beq @directive
  cmp #':'                        ; after a label: still the start
  beq @same
  jsr is_name_char
  bcs @other
  jsr is_label
  bcc @label
  ldx #CYAN
  bra @word
@directive:
  ldx #PINK
  bra @word
@label:
  stz paint_after                 ; an instruction can follow
  ldx #YELLOW
@word:
  stx paint_now
@plain_word:
  ldx #PAINT_WORD
@state:
  stx paint_state
@same:
  rts

@rest:
  cmp #'.'
  beq @directive
  ldx #BLUE
  cmp #'$'
  beq @word
  cmp #'%'
  beq @word
  jsr is_name_char
  bcs @other
  cmp #'9' + 1
  bcc @word
  jsr is_register
  bcc @plain_word
  ldx #YELLOW                     ; a label is used here
  bra @word
@other:
  ldx #PAINT_REST
  bra @state
@comment:
  ldx #GREY
  stx paint_now
  ldx #PAINT_COMMENT
  bra @state
@quote:
  sta paint_quote
  ldx #GREEN
  stx paint_now
  ldx #PAINT_STRING
  bra @state
@string:
  cmp paint_quote                 ; its end?
  beq @other
  rts

; Carry clear if A can be in a name. Keeps A and Y.
is_name_char:
  cmp #'_'
  beq @yes
  cmp #'@'
  beq @yes
  cmp #'0'
  bcc @no
  cmp #'9' + 1
  bcc @yes
  pha
  and #%11011111                  ; capitals
  cmp #'A'
  bcc @no_letter
  cmp #'Z' + 1
  pla
  rts
@no_letter:
  pla
@no:
  sec
  rts
@yes:
  clc
  rts

; Carry clear if A, the character before ptr, is a register: a, x or y alone.
is_register:
  and #%11011111                  ; capitals
  cmp #'A'
  beq @letter
  cmp #'X'
  beq @letter
  cmp #'Y'
  beq @letter
  sec
  rts
@letter:
  lda ptr
  pha
  lda ptr + 1
  pha
  jsr next_char
  bcs @alone
  jsr is_name_char
  bcs @alone
  sec
  bra restore_ptr
@alone:
  clc
  bra restore_ptr

; Carry clear if the word at ptr ends in ":" or "=".
is_label:
  lda ptr
  pha
  lda ptr + 1
  pha
@next:
  jsr next_char
  bcs @end
  jsr is_name_char
  bcc @next
@spaces:
  cmp #':'
  beq @yes
  cmp #'='
  beq @yes
  cmp #' '
  bne @no
  jsr next_char
  bcc @spaces
@no:
  sec
  bra @end
@yes:
  clc
@end:
restore_ptr:
  pla
  sta ptr + 1
  pla
  sta ptr
  rts

; ---- the bars ----
;
; The bars are drawn with the colours swapped. The card draws the character
; under the blinking cursor again in the colours of the moment, so the colours
; may only be swapped while the cursor is in a bar ("bar" does that), and
; swapped back on a cell that is written afterwards ("end_bar").

; The top bar: the name, * if it's changed, and the cursor's place.
top_bar:
  lda #1
  jsr bar
  lda #' '
  sta VDP_BASE
  MOVE16 a_name, src
  ldy #0
@name:
  lda (src), y
  beq @named
  sta VDP_BASE
  iny
  cpy #48
  bcc @name
@named:
  lda changed
  beq @done
  jsr put_inline
  .byte " *", 0
@done:
  jmp end_bar

; Only the place, on the right of the top bar.
position_bar:
  jsr put_inline                  ; drawing the last row leaves the cursor at
  .byte ESC, "[30;1H", 0          ; the start of the bottom bar: write the
  jsr swap_colours                ; space there again
  jsr put_inline
  .byte " ", ESC, "[1;58HLine ", 0
  MOVE16 cur_line, number
  jsr put_number
  jsr put_inline
  .byte ", Col ", 0
  jsr line_start                  ; the column in the line, not in the row
  sec
  lda gap_start
  sbc place
  sta number
  lda gap_start + 1
  sbc place + 1
  sta number + 1
  INC16 number
  jsr put_number
  jsr put_inline                  ; wipe a longer number
  .byte ESC, "[K", 0
  jmp end_bar

; The bottom bar: the keys.
bottom_bar:
  stz message
  lda #ROWS + 2
  jsr bar
  lda #<text_keys
  ldx #>text_keys
  jsr put_string
  lda #<text_next
  ldx #>text_next
  ldy asm_mode
  beq @next
  lda #<text_run
  ldx #>text_run
@next:
  jsr put_string
  lda #<text_more_keys
  ldx #>text_more_keys
  jsr put_string
  jsr end_bar
  jmp top_bar

; Show message A/X in the bottom bar.
say:
  jsr start_say
  ; falls through
; Leave the bar: the cursor and the colours go back to the text.
end_bar:
  jsr put_inline                  ; column 1 below the top bar is always a
  .byte ESC, "[2;1H", ESC, "[7m ", 0   ; space: write it with the text's colours
  lda cur_row
  clc
  adc #2
  tay
  lda cur_column
  sec                             ; + 1: columns count from 1
  adc gutter
  tax
  tya
  jmp put_at

; Show message A/X in the bottom bar, and stay there.
start_say:
  pha
  phx
  lda #ROWS + 2
  jsr bar
  lda #' '
  sta VDP_BASE
  plx
  pla
  jsr put_string
  lda #1
  sta message
  rts

swap_colours:
  jsr put_inline
  .byte ESC, "[7m", 0
  rts

; Go to row A and start an empty bar there.
bar:
  ldx #1
  jsr put_at
  jsr swap_colours
  jsr put_inline
  .byte ESC, "[2K", 0
  rts

; Ask question A/X in the bottom bar. Out: input = the answer, zero-ended,
; input_used = its length; carry set = Esc.
ask:
  jsr start_say
  stz input_used
@key:
  jsr get_char
  cmp #CR
  beq @enter
  cmp #ESC
  beq @cancel
  cmp #$08
  beq @backspace
  cmp #' '
  bcc @key
  cmp #$7F
  bcs @key
  ldx input_used
  cpx #INPUT_MAX
  bcs @key
  sta input, x
  inc input_used
  sta VDP_BASE
  bra @key
@backspace:
  ldx input_used
  beq @key
  dec input_used
  sta VDP_BASE
  bra @key
@cancel:
  stz input_used
  sec
  bra @done
@enter:
  clc
@done:
  php
  ldx input_used
  stz input, x
  jsr end_bar
  jsr bottom_bar
  plp
  rts

; ---- printing on the screen only ----

; Go to row A, column X (both from 1).
put_at:
  phx
  pha
  jsr put_inline
  .byte ESC, "[", 0
  pla
  jsr put_small_number
  lda #';'
  sta VDP_BASE
  pla
  jsr put_small_number
  lda #'H'
  sta VDP_BASE
  rts

put_small_number:                 ; A in decimal
  sta number
  stz number + 1
put_number:                       ; number in decimal
  jsr to_digits
  ldx #0
@zeros:                           ; not the zeros in front
  lda digits, x
  cmp #'0'
  bne @digit
  inx
  cpx #4
  bcc @zeros
@digit:
  lda digits, x
  sta VDP_BASE
  inx
  cpx #5
  bcc @digit
  rts

; digits = number as 5 decimal digits. Changes number.
to_digits:
  ldx #0
@digit:
  ldy #'0'
@subtract:
  sec
  lda number
  sbc tens_lo, x
  sta char
  lda number + 1
  sbc tens_hi, x
  bcc @too_much
  sta number + 1
  lda char
  sta number
  iny
  bra @subtract
@too_much:
  tya
  sta digits, x
  inx
  cpx #4
  bcc @digit
  lda number
  ora #'0'
  sta digits + 4
  rts
tens_lo: .byte <10000, <1000, <100, <10
tens_hi: .byte >10000, >1000, >100, >10

; Print the zero-ended string after the JSR.
put_inline:
  plx                             ; the return address
  ply
  stx dst
  sty dst + 1
  ldy #1
@next:
  lda (dst), y
  beq @end
  sta VDP_BASE
  iny
  bra @next
@end:
  tya
  clc
  adc dst
  tax
  lda dst + 1
  adc #0
  pha
  phx
  rts

; Print the zero-ended string at A/X.
put_string:
  sta dst
  stx dst + 1
  ldy #0
@next:
  lda (dst), y
  beq @done
  sta VDP_BASE
  iny
  bra @next
@done:
  rts

.segment "RODATA"
text_address: .word TEXT
text_keys:      .asciiz " ^S Save  ^Q Quit  "
text_next:      .asciiz "^N Next  "
text_run:       .asciiz "^R Run  "
text_more_keys: .asciiz "^F Find  ^G Go to  ^X Cut  ^C Copy  ^V Paste"
text_not_asm:   .asciiz "Ctrl+R runs assembly files: name.s"
text_quit:      .asciiz "Save changes?  Y / N   (Esc: keep editing)"
text_find:      .asciiz "Find: "
text_go_to:     .asciiz "Go to line: "
text_not_found: .asciiz "Not found"
text_from_top:  .asciiz "Found, starting again from the top"
text_bad_line:  .asciiz "That isn't a line number"
text_full:      .asciiz "The memory is full"
text_no_clip:   .asciiz "Nothing to paste: cut or copy a line first"
text_copied:    .asciiz "Copied"
text_saving:    .asciiz "Saving..."
text_saved:     .asciiz "Saved"
