.setcpu "65C02"
;==============================================================================
;  asm -- the assembler (the shell's "asm" command)
;==============================================================================
;
;  "asm hello.s" makes the shell load asm.prg and call it with A/X = asm_table
;  (boot/shell.s): the addresses of what it needs from the ROM. It writes
;  hello.prg and returns. Carry set = the card failed (A = the error; the shell
;  says what's wrong). What it prints (s_outch) is one line for the shell: the
;  result, or a mistake in the source; the shell gets its line number too.
;
;  The source is read twice, a block at a time from the card:
;    pass 1 finds out where every label is,
;    pass 2 makes the program, now that all labels are known.
;  Both passes must make every instruction the same size. So a name that is
;  used before it's defined always gets a 2-byte address, in both passes
;  ("forward").
;
;  Reading the card is slow, so pass 1 keeps a copy of the source if there's
;  room, and pass 2 reads that. If the program then grows into the part of it
;  that isn't read yet, pass 2 starts again and reads the card.
;
;  Memory:
;    heap_start  the program being made, growing up (out)
;    the source  pass 1: the copy, from heap_start up
;                pass 2: moved up, to end at the symbols
;    symbols     the names, growing down from the shell's variables
;
;  The language is a part of ca65's: a source that works here gives the same
;  bytes there.
;
;  The shell and its SD card routines are in use while this runs, so it keeps
;  away from their zero page ($10-$1D) and from the monitor's ($24-$2F).

.macpack longbranch

ASM_VERSION = 2                   ; the same as in boot/shell.s

LF   = $0A
CR   = $0D
TAB  = $09
MAX_NAME = 40                     ; the longest name
START = $0400                     ; where a program goes without .org

; Kinds of operand (addressing modes), as in the instruction table.
IMP = 0                           ; nothing
ACC = 1                           ; a
IMM = 2                           ; #n
ZP  = 3                           ; n
ZPX = 4                           ; n,x
ZPY = 5                           ; n,y
ABS = 6                           ; nn
ABX = 7                           ; nn,x
ABY = 8                           ; nn,y
IZX = 9                           ; (n,x)
IZY = 10                          ; (n),y
IZP = 11                          ; (n)
IND = 12                          ; (nn)
IAX = 13                          ; (nn,x)
REL = 14                          ; a label, for a branch
ZPR = 15                          ; n,label: bbr and bbs
NONE = $FF

.segment "ZEROPAGE"
  .res $30                        ; not ours: see above
table:       .res 2               ; the shell's asm_table
ptr:         .res 2
sym:         .res 2               ; the symbol lookup found
sym_low:     .res 2               ; the last one made
out:         .res 2               ; pass 2: where the next byte goes
pc:          .res 2               ; its address in the program
val:         .res 2               ; the value of a term or an expression
sum:         .res 2               ; of the expression so far
read_ptr:    .res 2               ; the next character of the block
read_left:   .res 2
cache_end:   .res 2               ; after the copy of the source
count:       .res 2
number:      .res 2
pos:         .res 1               ; where we are in the line
pass:        .res 1               ; 1, 2 (or 3: 2 again)
term_fwd:    .res 1               ; not 0: the term uses a forward name...
forward:     .res 1               ; ...the expression does
unknown:     .res 1               ; the same, even if only < or > of it is used
temp:        .res 1
name_len:    .res 1
scope:       .res 2               ; counts the normal labels, for @labels
look_scope:  .res 2
bucket:      .res 1

.segment "BSS"
cache:       .res 1               ; the copy of the source: 0 = there's none,
                                  ; 1 = being made, 2 = being read
stack:       .res 1               ; to return from anywhere
services:                         ; a copy of asm_table
s_version:   .res 2
s_top:       .res 2               ; the end of free memory
s_name:      .res 2               ; address of the pointer to the source's name
s_buffer:    .res 2               ; the block read
s_bytes:     .res 2               ; address of the number of bytes in it
s_from:      .res 2               ; address of file_save's pointer
s_len:       .res 2               ; and length
s_names:     .res 2               ; the ROM's names
s_open:      .res 2
s_read:      .res 2
s_save:      .res 2
s_outch:     .res 2
s_line:      .res 2               ; address of the line number the shell wants
SERVICES = * - services
line_number: .res 2
at_end:      .res 1               ; not 0: the whole file has been read
last_cr:     .res 1               ; not 0: the last line ended with CR
started:     .res 1               ; not 0: the program has a byte already
load_addr:   .res 2               ; its first address
opcode:      .res 1
digit:       .res 1               ; rmb0-7...: the digit * 16, or $FF
op_list:     .res 2               ; the instruction's kinds and opcodes
small_kind:  .res 1               ; the kind it can be with a 1-byte operand
big_kind:    .res 1               ; and with 2 bytes
operand:     .res 2               ; bbr, bbs: the first of the two
name:        .res MAX_NAME + 1
def_value:   .res 2
def_pass:    .res 1
out_name:    .res 68
decimal:     .res 5
bucket_lo:   .res 128             ; the first symbol with each hash
bucket_hi:   .res 128
line:        .res 256

.import __BSS_RUN__, __BSS_SIZE__
heap_start = __BSS_RUN__ + __BSS_SIZE__

; A symbol in memory
SYM_NEXT  = 0                     ; the next one with the same hash (0: none)
SYM_VALUE = 2
SYM_PASS  = 4                     ; defined in this pass so far ($FF: always)
SYM_SCOPE = 5                     ; @labels: which label they belong to, else 0
SYM_LEN   = 7
SYM_NAME  = 8

.macro INC16 what
  inc what
  bne :+
  inc what + 1
:
.endmacro

.macro MOVE16 from, to
  lda from
  sta to
  lda from + 1
  sta to + 1
.endmacro

.macro FAIL text                  ; stop with this message
  lda #<text
  ldx #>text
  jmp fail
.endmacro

.segment "CODE"

;==============================================================================
;  Start and end
;==============================================================================

main:
  sta table
  stx table + 1
  tsx
  stx stack
  ldy #SERVICES - 1
@copy:
  lda (table), y
  sta services, y
  dey
  bpl @copy
  lda #<text_rom
  ldx #>text_rom
  ldy s_version
  cpy #ASM_VERSION
  beq @right
  cpy #0                          ; started with "run", not "asm"
  bne @stop
  lda #<text_use
  ldx #>text_use
  bra @stop
@right:
  jsr make_out_name
  lda #<text_prg
  ldx #>text_prg
  bcs @stop
  jsr add_rom_names

  lda #1
  sta pass
  sta cache
  lda #<heap_start
  sta cache_end
  lda #>heap_start
  sta cache_end + 1
  jsr do_pass
  lda started
  beq @empty
  jsr move_cache
  bra pass_2
@empty:
  lda #<text_empty
  ldx #>text_empty
@stop:                            ; a message without a line number
  jsr print
  jsr new_line
  clc
  rts

pass_2:
  inc pass
  jsr do_pass
  jsr save
  bcs main_done                   ; the shell says what's wrong
  lda #<out_name                  ; hello.prg  42 bytes at 0400
  ldx #>out_name
  jsr print
  lda #<text_gap
  ldx #>text_gap
  jsr print
  jsr program_size
  MOVE16 count, number
  jsr print_number
  lda #<text_bytes
  ldx #>text_bytes
  jsr print
  lda load_addr + 1
  jsr print_hex
  lda load_addr
  jsr print_hex
  stz line_number                 ; all is well
  stz line_number + 1
  jsr tell_line
  clc
main_done:
  rts

; Stop: print "Line N: " and message A/X, and return to the shell.
fail:
  jsr fail_line
  jsr new_line
leave:
  clc
leave_carry:
  ldx stack
  txs
  rts

; The same, and then the name.
fail_name:
  jsr fail_line
  lda #<name
  ldx #>name
  jsr print
  jsr new_line
  bra leave

; Stop: the rest of the line makes no sense.
fail_syntax:
  ldx pos
  lda line, x
  beq @nothing
  lda #<text_syntax
  ldx #>text_syntax
  jsr fail_line
  clc
  lda #<line
  adc pos
  tay
  lda #>line
  adc #0
  tax
  tya
  jsr print
  jsr new_line
  bra leave
@nothing:
  FAIL text_missing

fail_line:
  pha
  phx
  jsr tell_line
  lda #<text_line
  ldx #>text_line
  jsr print
  MOVE16 line_number, number
  jsr print_number
  lda #':'
  jsr outch
  lda #' '
  jsr outch
  plx
  pla
  jmp print

; Tell the shell the number of the line with the mistake, 0 for none.
tell_line:
  MOVE16 s_line, ptr
  lda line_number
  sta (ptr)
  ldy #1
  lda line_number + 1
  sta (ptr), y
  rts

; out_name = the source's name with .prg at the end instead of what's after its
; last dot. Carry set = it is a .prg already.
make_out_name:
  MOVE16 s_name, ptr              ; (the address of a pointer)
  ldy #1
  lda (ptr), y
  tax
  lda (ptr)
  sta ptr
  stx ptr + 1
  lda #$FF
  sta temp                        ; no dot yet
  ldy #0
@copy:
  lda (ptr), y
  sta out_name, y
  beq @copied
  cmp #'.'
  bne @next
  sty temp
@next:
  iny
  bra @copy
@copied:
  ldx temp
  cpx #$FF
  bne @dot
  tya                             ; no dot: at the end
  tax
  bra @add
@dot:
  ldy #0                          ; is it .prg?
@compare:
  lda out_name, x
  beq @compared
  cmp #'A'
  bcc @small
  cmp #'Z' + 1
  bcs @small
  ora #%00100000
@small:
  cmp dot_prg, y
  bne @other
  inx
  iny
  bra @compare
@compared:
  cpy #4
  beq @is_prg
@other:
  ldx temp
@add:
  ldy #0
@extension:
  lda dot_prg, y
  sta out_name, x
  beq @done
  inx
  iny
  bra @extension
@done:
  clc
  rts
@is_prg:
  sec
  rts

; count = the program's size in bytes.
program_size:
  sec
  lda pc
  sbc load_addr
  sta count
  lda pc + 1
  sbc load_addr + 1
  sta count + 1
  rts

; Save the program: its address, then the bytes. Carry set = failed (A).
save:
  lda load_addr
  sta heap_start
  lda load_addr + 1
  sta heap_start + 1
  jsr program_size
  MOVE16 s_from, ptr
  lda #<heap_start
  sta (ptr)
  ldy #1
  lda #>heap_start
  sta (ptr), y
  MOVE16 s_len, ptr
  clc
  lda count
  adc #2
  sta (ptr)
  lda count + 1
  adc #0
  sta (ptr), y
  lda #<out_name
  ldx #>out_name
  jmp (s_save)

;==============================================================================
;  The source, line by line
;==============================================================================

do_pass:
  lda #<START
  sta pc
  sta load_addr
  lda #>START
  sta pc + 1
  sta load_addr + 1
  lda #<(heap_start + 2)          ; after the load address
  sta out
  lda #>(heap_start + 2)
  sta out + 1
  stz started
  stz scope
  stz scope + 1
  stz line_number
  stz line_number + 1
  stz at_end
  stz last_cr
  stz read_left
  stz read_left + 1
  lda cache
  cmp #2
  bne @card
  inc at_end                      ; all of it is there
  MOVE16 cache_end, read_ptr      ; (move_cache made it the start)
  sec
  lda sym_low
  sbc read_ptr
  sta read_left
  lda sym_low + 1
  sbc read_ptr + 1
  sta read_left + 1
  bra @next
@card:
  jsr @open
  bcs card_failed
@next:
  jsr read_line
  bcs @done
  jsr do_statement
  bra @next
@done:
  rts
@open:
  jmp (s_open)

card_failed:
  sec
  jmp leave_carry

; line = the next line, zero-ended. Carry set = there are no more.
; A line ends with CR, LF or both.
read_line:
  INC16 line_number
  ldx #0
@next:
  lda read_left
  ora read_left + 1
  bne @have
  lda at_end
  bne @end
  phx
  jsr read_block
  plx
  bra @next
@have:
  lda (read_ptr)
  tay
  INC16 read_ptr
  lda read_left
  bne @low
  dec read_left + 1
@low:
  dec read_left
  tya
  cmp #LF
  beq @lf
  stz last_cr
  cmp #CR
  beq @cr
  cmp #0                          ; (a 0 would end the line)
  bne @store
  lda #' '
@store:
  sta line, x
  inx
  bne @next
  FAIL text_long
@lf:
  lda last_cr                     ; the LF of CR LF: the line has ended already
  beq @line
  stz last_cr
  bra @next
@cr:
  inc last_cr
@line:
  stz line, x
  stz pos
  clc
  rts
@end:                             ; the last line may have no end
  txa
  bne @line
  sec
  rts

read_block:
  jsr @read
  bcs @end
  MOVE16 s_buffer, read_ptr
  MOVE16 s_bytes, ptr
  lda (ptr)
  sta read_left
  ldy #1
  lda (ptr), y
  sta read_left + 1
  lda cache
  beq @done

  clc                             ; keep a copy, if there's room
  lda cache_end
  adc read_left
  tax
  lda cache_end + 1
  adc read_left + 1
  tay
  cpx sym_low
  sbc sym_low + 1
  bcc @keep
  stz cache
@done:
  rts
@keep:
  MOVE16 cache_end, sum           ; (free here)
  stx cache_end
  sty cache_end + 1
  MOVE16 read_ptr, ptr
@copy:
  lda (ptr)
  sta (sum)
  INC16 ptr
  INC16 sum
  lda sum
  cmp cache_end
  bne @copy
  lda sum + 1
  cmp cache_end + 1
  bne @copy
  rts
@end:
  cmp #0                          ; the end of the file
  jne card_failed
  inc at_end
  rts
@read:
  jmp (s_read)

; Pass 1 is done: move the copy of the source up to the symbols, so the program
; can grow below it. cache_end = its start.
move_cache:
  lda cache
  beq @done
  inc cache
  MOVE16 sym_low, sum
@next:
  lda cache_end
  cmp #<heap_start
  bne @byte
  lda cache_end + 1
  cmp #>heap_start
  beq @moved
@byte:
  lda cache_end
  bne :+
  dec cache_end + 1
: dec cache_end
  lda sum
  bne :+
  dec sum + 1
: dec sum
  lda (cache_end)
  sta (sum)
  bra @next
@moved:
  MOVE16 sum, cache_end
@done:
  rts

; The program needs the memory of the copy: read the card after all.
no_cache:
  stz cache
  ldx stack
  txs
  jmp pass_2

;==============================================================================
;  One line
;==============================================================================

do_statement:
  jsr skip_spaces
  beq @done                       ; (Z set: the end, or a comment)
  cmp #'.'
  jeq directive
  cmp #'*'
  jeq @star
  jsr read_name
  jcs fail_syntax
  jsr skip_spaces
  cmp #':'
  beq @label
  cmp #'='
  beq @assign
  lda name
  cmp #'@'
  jeq fail_syntax
  jmp instruction

@done:
  rts

@label:
  inc pos
  ldx pos
  lda line, x
  cmp #'='                        ; := is the same as =
  beq @assign
  lda name
  cmp #'@'
  beq @local
  INC16 scope                     ; @labels start again after a label
@local:
  MOVE16 pc, def_value
  jsr define
  bra do_statement                ; something may follow it

@assign:
  lda name
  cmp #'@'
  jeq fail_syntax
  inc pos
  ldx #MAX_NAME                   ; the expression uses "name" too
@keep:
  lda name, x
  pha
  dex
  bpl @keep
  lda name_len
  pha
  jsr expression
  jsr must_be_known
  pla
  sta name_len
  ldx #0
@back:
  pla
  sta name, x
  inx
  cpx #MAX_NAME + 1
  bcc @back
  MOVE16 val, def_value
  INC16 scope
  jsr define
  jmp end_of_line

@star:                            ; * = nn is the same as .org nn
  inc pos
  jsr skip_spaces
  cmp #'='
  jne fail_syntax
  inc pos
  ; falls through

do_org:
  jsr expression
  jsr must_be_known
  jsr end_of_line
  lda started
  bne @fill
  lda val                         ; nothing yet: the program starts there
  sta pc
  sta load_addr
  lda val + 1
  sta pc + 1
  sta load_addr + 1
  rts
@fill:                            ; else fill up with zeros
  lda val
  cmp pc
  lda val + 1
  sbc pc + 1
  bcc @back
@next:
  lda pc
  cmp val
  bne @zero
  lda pc + 1
  cmp val + 1
  beq @done
@zero:
  lda #0
  jsr emit
  bra @next
@done:
  rts
@back:
  FAIL text_org

; Nothing but a comment may follow.
end_of_line:
  jsr skip_spaces
  jne fail_syntax
  rts

must_be_known:
  lda unknown
  bne @no
  rts
@no:
  FAIL text_known

;==============================================================================
;  Directives
;==============================================================================

directive:
  inc pos
  jsr read_name
  jcs fail_syntax
  ldx name_len                    ; as small letters
@small:
  lda name - 1, x
  jsr small_letter
  sta name - 1, x
  dex
  bne @small

  lda #<directives
  sta ptr
  lda #>directives
  sta ptr + 1
@try:
  lda (ptr)                       ; an empty name ends the list
  beq @no
  ldy #0
@compare:
  lda (ptr), y
  cmp name, y
  bne @skip
  iny
  cmp #0
  bne @compare
  lda (ptr), y
  sta count
  iny
  lda (ptr), y
  sta count + 1
  jmp (count)
@skip:                            ; past its 0 and its address
  lda (ptr), y
  beq @skipped
  iny
  bra @skip
@skipped:
  tya
  clc
  adc #3
  adc ptr
  sta ptr
  bcc @try
  inc ptr + 1
  bra @try
@no:
  lda #<text_directive
  ldx #>text_directive
  jmp fail_name

do_ignore:                        ; ca65 needs it, we don't
  rts

do_segment:                       ; there's only one here
  jsr skip_spaces
  ldy #0
@compare:
  ldx pos
  lda line, x
  cmp code_segment, y
  bne @no
  inc pos
  iny
  cpy #6
  bcc @compare
  jmp end_of_line
@no:
  FAIL text_segment

do_asciiz:
  jsr byte_list
  lda #0
  jmp emit

do_byte:
byte_list:
  jsr skip_spaces
  cmp #'"'
  beq @text
  jsr expression
  jsr byte_value
  jsr emit
@more:
  jsr skip_spaces
  beq @done
  cmp #','
  jne fail_syntax
  inc pos
  bra byte_list
@done:
  rts
@text:
  inc pos
  ldx pos
  lda line, x
  beq @no_quote
  cmp #'"'
  beq @quote
  jsr emit
  bra @text
@quote:
  inc pos
  bra @more
@no_quote:
  FAIL text_quote

do_word:
  jsr expression
  lda val
  jsr emit
  lda val + 1
  jsr emit
  jsr skip_spaces
  beq @done
  cmp #','
  jne fail_syntax
  inc pos
  bra do_word
@done:
  rts

do_res:                           ; .res how many, what
  jsr expression
  jsr must_be_known
  lda val
  pha
  lda val + 1
  pha
  stz temp
  jsr skip_spaces
  beq @fill
  cmp #','
  jne fail_syntax
  inc pos
  jsr expression
  jsr byte_value
  sta temp
  jsr end_of_line
@fill:
  pla
  sta count + 1
  pla
  sta count
@next:
  lda count
  ora count + 1
  beq @done
  lda temp
  jsr emit
  lda count
  bne @low
  dec count + 1
@low:
  dec count
  bra @next
@done:
  rts

; A = the expression as a byte. It must fit.
byte_value:
  lda pass
  cmp #1
  beq @fits                       ; (pass 1 may not know it yet)
  lda val + 1
  beq @fits
  FAIL text_byte
@fits:
  lda val
  rts

; The next byte of the program. Keeps X and Y.
emit:
  phx
  pha
  lda pass
  cmp #1
  beq @count
  lda cache
  beq @no_copy
  lda out                         ; below the text that isn't read yet?
  cmp read_ptr
  lda out + 1
  sbc read_ptr + 1
  jcs no_cache
@no_copy:
  lda out                         ; is there room below the names?
  cmp sym_low
  lda out + 1
  sbc sym_low + 1
  bcs @full
  pla
  pha
  sta (out)
  INC16 out
@count:
  pla
  plx
  inc started                     ; (not 0 is all that counts)
  bne :+
  inc started
: INC16 pc
  rts
@full:
  FAIL text_memory

;==============================================================================
;  Instructions
;==============================================================================

instruction:
  jsr find_instruction
  jsr read_operand                ; → small_kind, big_kind, val
  lda big_kind
  cmp #ZPR
  beq @only_small
  cmp #ABS
  bne @not_branch
  lda #REL                        ; is it a branch?
  jsr find_opcode
  jcc @branch
@not_branch:
  lda forward                     ; 1 byte if it fits and we know it already
  bne @big
  lda val + 1
  bne @big
  lda small_kind
  jsr find_opcode
  bcc @small
@big:
  lda big_kind
  jsr find_opcode
  bcc @two_bytes
@only_small:
  lda small_kind
  jsr find_opcode
  bcs @no
@small:
  lda opcode
  jsr emit
  lda small_kind
  cmp #IMM                        ; (IMP and ACC have no operand)
  bcc @done
  cmp #ZPR
  beq @bit_branch
  jsr byte_value
  jmp emit
@two_bytes:
  lda opcode
  jsr emit
  lda val
  jsr emit
  lda val + 1
  jmp emit
@no:
  FAIL text_operand

@bit_branch:                      ; bbr0 n,label
  ldx #1
@swap:
  lda val, x
  pha
  lda operand, x
  sta val, x
  dex
  bpl @swap
  jsr byte_value
  jsr emit
  pla
  sta val
  pla
  sta val + 1
  bra @distance
@branch:
  lda opcode
  jsr emit
@distance:                        ; from the next instruction
  clc
  lda pc
  adc #1
  sta temp
  lda pc + 1
  adc #0
  tax
  sec
  lda val
  sbc temp
  sta val
  stx temp
  lda val + 1
  sbc temp
  sta val + 1
  lda pass
  cmp #1
  beq @near
  lda val                         ; -128 to 127?
  bmi @behind
  lda val + 1
  beq @near
  bra @far
@behind:
  lda val + 1
  cmp #$FF
  bne @far
@near:
  lda val
  jmp emit
@done:
  rts
@far:
  FAIL text_far

; op_list, digit = the instruction in name.
find_instruction:
  lda #$FF
  sta digit
  lda name_len
  cmp #3
  beq @length
  cmp #4                          ; rmb0-7, smb, bbr, bbs
  bne @no
  lda name + 3
  sec
  sbc #'0'
  cmp #8
  bcs @no
  asl
  asl
  asl
  asl
  sta digit
@length:
  stz number                      ; pack its 3 letters in 15 bits
  stz number + 1
  ldx #0
@letter:
  lda name, x
  jsr small_letter
  cmp #'a'
  bcc @no
  cmp #'z' + 1
  bcs @no
  ldy #5
@shift:
  asl number
  rol number + 1
  dey
  bne @shift
  and #%00011111
  ora number
  sta number
  inx
  cpx #3
  bcc @letter

  lda #<instructions
  sta ptr
  lda #>instructions
  sta ptr + 1
@try:
  ldy #1
  lda (ptr), y
  cmp number + 1
  bne @next
  lda (ptr)
  cmp number
  beq @found
@next:
  clc
  lda ptr
  adc #4
  sta ptr
  bcc :+
  inc ptr + 1
: lda ptr
  cmp #<instructions_end
  bne @try
  lda ptr + 1
  cmp #>instructions_end
  bne @try
@no:
  lda #<text_instruction
  ldx #>text_instruction
  jmp fail_name
@found:
  iny
  lda (ptr), y
  sta op_list
  iny
  lda (ptr), y
  sta op_list + 1
  sta ptr + 1
  lda op_list
  sta ptr
  ldy #1                          ; only those with opcodes ending in 7 or F
  lda (ptr), y                    ; have a digit
  and #%00000111
  cmp #7
  beq @digit
  lda digit
  bpl @no
  rts
@digit:
  lda digit
  bmi @no
  rts

; opcode = the instruction's with an operand of kind A. Carry set = none.
find_opcode:
  sta temp
  MOVE16 op_list, ptr
  ldy #0
@try:
  lda (ptr), y
  cmp #NONE
  beq @no                         ; (carry set)
  iny
  cmp temp
  beq @found
  iny
  bra @try
@found:
  lda digit
  bpl @digit
  lda #0
@digit:
  clc
  adc (ptr), y
  sta opcode
  clc
@no:
  rts

; Read what's after the instruction: small_kind and big_kind = what it can be,
; val = the number in it (operand and val for bbr and bbs).
read_operand:
  stz forward
  stz val + 1                     ; nothing: it "fits in a byte"
  ldy #NONE
  jsr skip_spaces
  bne @something
  lda #IMP                        ; nothing: or it works on the accumulator
  sta small_kind
  lda #ACC
  sta big_kind
  jsr find_opcode
  bcs @end
  lda #ACC
  sta small_kind
@end:
  rts

@something:
  cmp #'#'
  beq @immediate
  cmp #'('
  beq @brackets
  jsr small_letter
  cmp #'a'
  bne @plain
  inx                             ; "a" alone?
  lda line, x
  jsr name_letter
  bcc @plain
  inc pos
  lda #ACC
  ldy #NONE
  bra @kinds

@immediate:
  inc pos
  jsr expression
  lda #IMM
  ldy #NONE
  bra @kinds

@plain:
  jsr expression
  jsr skip_spaces
  cmp #','
  beq @comma
  lda #ZP
  ldy #ABS
@kinds:
  sta small_kind
  sty big_kind
  jmp end_of_line

@comma:
  inc pos
  jsr read_register
  bcs @second
  cmp #'x'
  bne @y
  lda #ZPX
  ldy #ABX
  bra @kinds
@y:
  lda #ZPY
  ldy #ABY
  bra @kinds
@second:                          ; bbr0 n,label
  MOVE16 val, operand
  jsr expression
  lda #ZPR
  sta small_kind
  sta big_kind
  jmp end_of_line

@brackets:
  inc pos
  jsr expression
  jsr skip_spaces
  cmp #')'
  beq @closed
  cmp #','
  bne @syntax
  inc pos
  jsr read_register               ; (n,x)
  bcs @syntax
  cmp #'x'
  bne @syntax
  jsr skip_spaces
  cmp #')'
  bne @syntax
  inc pos
  lda #IZX
  ldy #IAX
  bra @kinds
@closed:
  inc pos
  jsr skip_spaces
  cmp #','
  beq @indexed
  lda #IZP
  ldy #IND
  bra @kinds
@indexed:                         ; (n),y
  inc pos
  jsr read_register
  bcs @syntax
  cmp #'y'
  bne @syntax
  lda #IZY
  ldy #NONE
  jmp @kinds
@syntax:
  jmp fail_syntax

; A = 'x' or 'y' if that comes next, and go past it. Carry set = it doesn't.
read_register:
  jsr skip_spaces
  jsr small_letter
  cmp #'x'
  beq @maybe
  cmp #'y'
  bne @no
@maybe:
  pha
  inx
  lda line, x
  jsr name_letter
  pla
  bcc @no
  inc pos
  clc
  rts
@no:
  sec
  rts

;==============================================================================
;  Expressions
;==============================================================================

; val = the expression at pos: terms with + and - in between.
expression:
  stz forward
  stz unknown
  jsr term
  lda term_fwd
  sta forward
@next:
  MOVE16 val, sum
  jsr skip_spaces
  cmp #'+'
  beq @plus
  cmp #'-'
  beq @minus
  rts
@plus:
  jsr @operand
  clc
  lda sum
  adc val
  sta val
  lda sum + 1
  adc val + 1
  sta val + 1
  bra @next
@minus:
  jsr @operand
  sec
  lda sum
  sbc val
  sta val
  lda sum + 1
  sbc val + 1
  sta val + 1
  bra @next
@operand:
  inc pos
  jsr term
  lda term_fwd
  tsb forward
  rts

; val = one number or name. term_fwd not 0 = it isn't known yet.
term:
  stz term_fwd
  jsr skip_spaces
  cmp #'<'
  beq @low
  cmp #'>'
  beq @high
  cmp #'-'
  beq @negative
  cmp #'+'
  beq @positive
  cmp #'$'
  beq @hex
  cmp #'%'
  beq @binary
  cmp #$27
  beq @character
  cmp #'*'
  beq @here
  cmp #'0'
  bcc @name
  cmp #'9' + 1
  bcs @name
  jmp read_decimal
@name:
  jmp @is_name

@positive:
  inc pos
  bra term
@low:
  inc pos
  jsr term
  stz val + 1
  stz term_fwd                    ; whatever it is, it's a byte
  rts
@high:
  inc pos
  jsr term
  lda val + 1
  sta val
  stz val + 1
  stz term_fwd
  rts
@negative:
  inc pos
  jsr term
  sec
  lda #0
  sbc val
  sta val
  lda #0
  sbc val + 1
  sta val + 1
  rts
@here:
  inc pos
  MOVE16 pc, val
  rts
@hex:
  ldy #4                          ; bits in a digit
  bra @digits
@binary:
  ldy #1
@digits:
  inc pos
  jmp read_digits

@character:
  ldx pos
  lda line + 1, x
  beq @no_quote
  sta val
  stz val + 1
  lda line + 2, x
  cmp #$27
  bne @no_quote
  inc pos
  inc pos
  inc pos
  rts
@no_quote:
  FAIL text_quote

@is_name:
  jsr read_name
  jcs fail_syntax
  jsr lookup
  bcs @not_found
  ldy #SYM_VALUE
  lda (sym), y
  sta val
  iny
  lda (sym), y
  sta val + 1
  iny
  lda (sym), y                    ; defined before this line?
  cmp pass
  bcs @known
@unknown:
  inc term_fwd
  inc unknown
@known:
  rts
@not_found:
  stz val
  stz val + 1
  lda pass
  cmp #1
  beq @unknown
  lda #<text_unknown
  ldx #>text_unknown
  jmp fail_name

; val = hex (Y = 4) or binary (Y = 1) digits.
read_digits:
  sty temp
  stz val
  stz val + 1
  stz count                       ; how many
@next:
  ldx pos
  lda line, x
  sec
  sbc #'0'
  bcc @end
  cmp #10
  bcc @digit
  lda line, x
  jsr small_letter
  cmp #'a'
  bcc @end
  cmp #'f' + 1
  bcs @end
  sbc #'a' - 10 - 1               ; (carry clear)
@digit:
  ldy temp
  cpy #1
  bne @shift
  cmp #2                          ; binary
  jcs fail_syntax
@shift:
  asl val
  rol val + 1
  bcs @big
  dey
  bne @shift
  ora val
  sta val
  inc count
  inc pos
  bra @next
@end:
  lda count
  jeq fail_syntax
  jmp after_number
@big:
  FAIL text_big

read_decimal:
  stz val
  stz val + 1
@next:
  ldx pos
  lda line, x
  sec
  sbc #'0'
  bcc after_number
  cmp #10
  bcs after_number
  pha
  asl val                         ; val * 10 = (val * 4 + val) * 2
  rol val + 1
  bcs @big
  MOVE16 val, number              ; (val * 2)
  asl val
  rol val + 1
  bcs @big
  asl val
  rol val + 1
  bcs @big
  clc
  lda val
  adc number
  sta val
  lda val + 1
  adc number + 1
  sta val + 1
  bcs @big
  pla
  clc
  adc val
  sta val
  bcc @fits
  inc val + 1
  beq @too_big
@fits:
  inc pos
  bra @next
@big:
@too_big:
  FAIL text_big

after_number:                     ; no letter may follow: 12ab
  ldx pos
  lda line, x
  jsr name_letter
  jcc fail_syntax
  rts

;==============================================================================
;  Names
;==============================================================================

; name = the name at pos, zero-ended, with the @ of an @label.
; Carry set = there's none.
read_name:
  ldy #0
  ldx pos
  lda line, x
  cmp #'@'
  bne @first
  sta name
  iny
  inx
  bra @next                       ; (@1 is fine)
@first:
  cmp #'9' + 1                    ; it can't start with a digit
  bcc @no
@next:
  lda line, x
  jsr name_letter
  bcs @end
  cpy #MAX_NAME
  bcs @long
  sta name, y
  iny
  inx
  bra @next
@end:
  lda #0
  sta name, y
  sty name_len
  cpy #0
  beq @no
  cpy #1                          ; just "@"?
  bne @yes
  lda name
  cmp #'@'
  beq @no
@yes:
  stx pos
  clc
  rts
@no:
  sec
  rts
@long:
  FAIL text_name_long

; Carry clear if A can be in a name: a letter, a digit or _. Keeps A, X and Y.
name_letter:
  cmp #'_'
  beq @yes
  cmp #'0'
  bcc @no
  cmp #'9' + 1
  bcc @yes
  cmp #'A'
  bcc @no
  cmp #'Z' + 1
  bcc @yes
  cmp #'a'
  bcc @no
  cmp #'z' + 1
  bcc @yes
@no:
  sec
  rts
@yes:
  clc
  rts

small_letter:                     ; keeps X and Y
  cmp #'A'
  bcc @done
  cmp #'Z' + 1
  bcs @done
  ora #%00100000
@done:
  rts

; Go to the next character that isn't a space. A = that character, X = pos.
; Z set (and A = 0) at the end of the line or at a comment.
skip_spaces:
  ldx pos
@next:
  lda line, x
  beq @done
  cmp #' '
  beq @skip
  cmp #TAB
  beq @skip
  cmp #';'
  bne @other
  lda #0
@done:
  stx pos
  cmp #0
  rts
@skip:
  inx
  bra @next
@other:
  stx pos
  cmp #0
  rts

; sym = the symbol called name. Carry set = there's none (bucket = where it
; would be).
lookup:
  stz look_scope
  stz look_scope + 1
  lda name
  cmp #'@'
  bne @hash
  MOVE16 scope, look_scope
@hash:
  ldx #0
  lda look_scope
@add:
  asl
  adc #0
  eor name, x
  inx
  cpx name_len
  bne @add
  and #%01111111
  sta bucket
  tax
  lda bucket_lo, x
  sta sym
  lda bucket_hi, x
  sta sym + 1
@try:
  lda sym + 1
  beq @none
  ldy #SYM_SCOPE
  lda (sym), y
  cmp look_scope
  bne @next
  iny
  lda (sym), y
  cmp look_scope + 1
  bne @next
  iny
  lda (sym), y
  cmp name_len
  bne @next
  tax                             ; compare from the last character back
  clc
  adc #SYM_NAME - 1
  tay
@compare:
  lda (sym), y
  cmp name - 1, x
  bne @next
  dey
  dex
  bne @compare
  clc
  rts
@next:
  ldy #SYM_NEXT + 1
  lda (sym), y
  tax
  lda (sym)
  sta sym
  stx sym + 1
  bra @try
@none:
  sec
  rts

; Make a symbol: name, def_value, def_pass. "lookup" must have set bucket.
add_symbol:
  clc
  lda name_len
  adc #SYM_NAME
  sta temp
  sec
  lda sym_low
  sbc temp
  sta sym_low
  sta sym
  lda sym_low + 1
  sbc #0
  sta sym_low + 1
  sta sym + 1
  lda cache_end                   ; does it need the memory of the copy?
  cmp sym_low
  lda cache_end + 1
  sbc sym_low + 1
  bcc @room
  stz cache
@room:
  lda #<heap_start                ; any room left?
  cmp sym_low
  lda #>heap_start
  sbc sym_low + 1
  bcs @full
  ldx bucket                      ; the first one with this hash now
  lda bucket_lo, x
  sta (sym)
  lda sym
  sta bucket_lo, x
  ldy #SYM_NEXT + 1
  lda bucket_hi, x
  sta (sym), y
  lda sym + 1
  sta bucket_hi, x
  iny
  lda def_value
  sta (sym), y
  iny
  lda def_value + 1
  sta (sym), y
  iny
  lda def_pass
  sta (sym), y
  iny
  lda look_scope
  sta (sym), y
  iny
  lda look_scope + 1
  sta (sym), y
  iny
  lda name_len
  sta (sym), y
  ldx #0
@name:
  iny
  lda name, x
  sta (sym), y
  inx
  cpx name_len
  bne @name
  rts
@full:
  FAIL text_memory

; The source defines name as def_value.
define:
  jsr lookup
  bcs @new
  ldy #SYM_PASS
  lda (sym), y
  bmi @new                        ; one of the ROM's: the source's own wins
  cmp pass
  bcs @twice
  lda pass                        ; pass 2: we know it from here on
  sta (sym), y
  dey
  lda (sym), y
  cmp def_value + 1
  bne @moved
  dey
  lda (sym), y
  cmp def_value
  bne @moved
  rts
@new:
  lda pass
  sta def_pass
  jmp add_symbol
@twice:
  lda #<text_twice
  ldx #>text_twice
  jmp fail_name
@moved:                           ; its uses had 1 byte in pass 1 and 2 in pass 2
  FAIL text_moved

; The ROM's names: length, name, value; a length of 0 ends the list.
add_rom_names:
  ldx #127
@clear:
  stz bucket_lo, x
  stz bucket_hi, x
  dex
  bpl @clear
  MOVE16 s_top, sym_low
  lda #$FF
  sta def_pass
  MOVE16 s_names, table
@next:
  lda (table)
  beq @done
  sta name_len
  tay
  lda #0
  sta name, y
@copy:
  lda (table), y
  sta name - 1, y
  dey
  bne @copy
  ldy name_len
  iny
  lda (table), y
  sta def_value
  iny
  lda (table), y
  sta def_value + 1
  tya
  sec                             ; + 1
  adc table
  sta table
  bcc :+
  inc table + 1
: jsr lookup
  jsr add_symbol
  bra @next
@done:
  rts

;==============================================================================
;  Printing
;==============================================================================

outch:
  jmp (s_outch)

new_line:
  lda #CR
  jsr outch
  lda #LF
  bra outch

; Print the zero-ended text at A/X.
print:
  sta ptr
  stx ptr + 1
  ldy #0
@next:
  lda (ptr), y
  beq @done
  jsr outch
  iny
  bra @next
@done:
  rts

print_hex:
  pha
  lsr
  lsr
  lsr
  lsr
  jsr @digit
  pla
  and #%00001111
@digit:
  cmp #10
  bcc @print
  adc #6                          ; "A" (the carry adds 1)
@print:
  adc #'0'
  bra outch

; Print number in decimal.
print_number:
  ldx #0                          ; the digits, from the last one back
@digit:
  lda #0                          ; number / 10, the rest in A
  ldy #16
@divide:
  asl number
  rol number + 1
  rol
  cmp #10
  bcc @less
  sbc #10
  inc number
@less:
  dey
  bne @divide
  ora #'0'
  sta decimal, x
  inx
  lda number
  ora number + 1
  bne @digit
@print:
  dex
  lda decimal, x
  jsr outch
  cpx #0
  bne @print
  rts

;==============================================================================
;  Tables
;==============================================================================

.segment "RODATA"
dot_prg:      .asciiz ".prg"
code_segment: .byte '"', "CODE", '"'

text_line:        .asciiz "Line "
text_gap:         .asciiz "  "
text_bytes:       .asciiz " bytes at "
text_use:         .asciiz "Use: asm NAME"
text_rom:         .asciiz "This asm.prg is for another ROM: copy the new one to the card"
text_prg:         .asciiz "That's a program already: type the name of its source file"
text_empty:       .asciiz "There's no program in that file"
text_syntax:      .asciiz "I don't understand this: "
text_missing:     .asciiz "Something is missing at the end"
text_unknown:     .asciiz "Unknown label: "
text_twice:       .asciiz "This name is used twice: "
text_moved:       .asciiz "Define HAS_KEY_DATA before you use it"
text_instruction: .asciiz "Unknown instruction: "
text_directive:   .asciiz "Unknown directive: ."
text_segment:     .asciiz "The only segment is CODE"
text_operand:     .asciiz "This instruction can't be used that way"
text_byte:        .asciiz "The number is bigger than a byte: use < or >"
text_big:         .asciiz "The number is too big"
text_far:         .asciiz "The label is too far for a branch: use jmp"
text_known:       .asciiz "Use only names from the lines above here"
text_org:         .asciiz "The address must be after the program so far"
text_long:        .asciiz "The line is too long"
text_name_long:   .asciiz "That name is too long"
text_quote:       .asciiz "A quote is missing"
text_memory:      .asciiz "Out of memory: the program is too long"

.macro DIRECTIVE text, routine
  .asciiz text
  .word routine
.endmacro
directives:
  DIRECTIVE "org", do_org
  DIRECTIVE "byte", do_byte
  DIRECTIVE "byt", do_byte
  DIRECTIVE "word", do_word
  DIRECTIVE "addr", do_word
  DIRECTIVE "res", do_res
  DIRECTIVE "asciiz", do_asciiz
  DIRECTIVE "segment", do_segment
  DIRECTIVE "code", end_of_line
  DIRECTIVE "setcpu", do_ignore
  DIRECTIVE "import", do_ignore
  DIRECTIVE "importzp", do_ignore
  DIRECTIVE "export", do_ignore
  .byte 0

; Each instruction: its name in 15 bits and its list of kinds and opcodes.
.macro OP text, k1,o1, k2,o2, k3,o3, k4,o4, k5,o5, k6,o6, k7,o7, k8,o8, k9,o9
.local list
  .word (.strat(text, 0) & 31) << 10 | (.strat(text, 1) & 31) << 5 | (.strat(text, 2) & 31)
  .word list
  .pushseg
  .segment "DATA"
list:
  .byte k1, o1
  .ifnblank k2
  .byte k2, o2
  .endif
  .ifnblank k3
  .byte k3, o3
  .endif
  .ifnblank k4
  .byte k4, o4
  .endif
  .ifnblank k5
  .byte k5, o5
  .endif
  .ifnblank k6
  .byte k6, o6
  .endif
  .ifnblank k7
  .byte k7, o7
  .endif
  .ifnblank k8
  .byte k8, o8
  .endif
  .ifnblank k9
  .byte k9, o9
  .endif
  .byte NONE
  .popseg
.endmacro

instructions:
  OP "lda", IMM,$A9, ZP,$A5, ZPX,$B5, ABS,$AD, ABX,$BD, ABY,$B9, IZX,$A1, IZY,$B1, IZP,$B2
  OP "sta", ZP,$85, ZPX,$95, ABS,$8D, ABX,$9D, ABY,$99, IZX,$81, IZY,$91, IZP,$92
  OP "ldx", IMM,$A2, ZP,$A6, ZPY,$B6, ABS,$AE, ABY,$BE
  OP "ldy", IMM,$A0, ZP,$A4, ZPX,$B4, ABS,$AC, ABX,$BC
  OP "stx", ZP,$86, ZPY,$96, ABS,$8E
  OP "sty", ZP,$84, ZPX,$94, ABS,$8C
  OP "stz", ZP,$64, ZPX,$74, ABS,$9C, ABX,$9E
  OP "jsr", ABS,$20
  OP "jmp", ABS,$4C, IND,$6C, IAX,$7C
  OP "rts", IMP,$60
  OP "rti", IMP,$40
  OP "bne", REL,$D0
  OP "beq", REL,$F0
  OP "bcc", REL,$90
  OP "bcs", REL,$B0
  OP "bra", REL,$80
  OP "bpl", REL,$10
  OP "bmi", REL,$30
  OP "bvc", REL,$50
  OP "bvs", REL,$70
  OP "cmp", IMM,$C9, ZP,$C5, ZPX,$D5, ABS,$CD, ABX,$DD, ABY,$D9, IZX,$C1, IZY,$D1, IZP,$D2
  OP "cpx", IMM,$E0, ZP,$E4, ABS,$EC
  OP "cpy", IMM,$C0, ZP,$C4, ABS,$CC
  OP "adc", IMM,$69, ZP,$65, ZPX,$75, ABS,$6D, ABX,$7D, ABY,$79, IZX,$61, IZY,$71, IZP,$72
  OP "sbc", IMM,$E9, ZP,$E5, ZPX,$F5, ABS,$ED, ABX,$FD, ABY,$F9, IZX,$E1, IZY,$F1, IZP,$F2
  OP "and", IMM,$29, ZP,$25, ZPX,$35, ABS,$2D, ABX,$3D, ABY,$39, IZX,$21, IZY,$31, IZP,$32
  OP "ora", IMM,$09, ZP,$05, ZPX,$15, ABS,$0D, ABX,$1D, ABY,$19, IZX,$01, IZY,$11, IZP,$12
  OP "eor", IMM,$49, ZP,$45, ZPX,$55, ABS,$4D, ABX,$5D, ABY,$59, IZX,$41, IZY,$51, IZP,$52
  OP "bit", IMM,$89, ZP,$24, ZPX,$34, ABS,$2C, ABX,$3C
  OP "inc", ACC,$1A, ZP,$E6, ZPX,$F6, ABS,$EE, ABX,$FE
  OP "dec", ACC,$3A, ZP,$C6, ZPX,$D6, ABS,$CE, ABX,$DE
  OP "asl", ACC,$0A, ZP,$06, ZPX,$16, ABS,$0E, ABX,$1E
  OP "lsr", ACC,$4A, ZP,$46, ZPX,$56, ABS,$4E, ABX,$5E
  OP "rol", ACC,$2A, ZP,$26, ZPX,$36, ABS,$2E, ABX,$3E
  OP "ror", ACC,$6A, ZP,$66, ZPX,$76, ABS,$6E, ABX,$7E
  OP "trb", ZP,$14, ABS,$1C
  OP "tsb", ZP,$04, ABS,$0C
  OP "inx", IMP,$E8
  OP "iny", IMP,$C8
  OP "dex", IMP,$CA
  OP "dey", IMP,$88
  OP "tax", IMP,$AA
  OP "tay", IMP,$A8
  OP "txa", IMP,$8A
  OP "tya", IMP,$98
  OP "tsx", IMP,$BA
  OP "txs", IMP,$9A
  OP "pha", IMP,$48
  OP "pla", IMP,$68
  OP "phx", IMP,$DA
  OP "plx", IMP,$FA
  OP "phy", IMP,$5A
  OP "ply", IMP,$7A
  OP "php", IMP,$08
  OP "plp", IMP,$28
  OP "clc", IMP,$18
  OP "sec", IMP,$38
  OP "cli", IMP,$58
  OP "sei", IMP,$78
  OP "cld", IMP,$D8
  OP "sed", IMP,$F8
  OP "clv", IMP,$B8
  OP "nop", IMP,$EA
  OP "brk", IMP,$00
  OP "wai", IMP,$CB
  OP "stp", IMP,$DB
  OP "rmb", ZP,$07
  OP "smb", ZP,$87
  OP "bbr", ZPR,$0F
  OP "bbs", ZPR,$8F
instructions_end:
