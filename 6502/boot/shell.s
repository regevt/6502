.setcpu "65C02"
; The shell: what the computer starts in. boot.s jumps to shell_start after a
; reset; the "mon" command starts Wozmon.

.macpack longbranch               ; jeq, jne...: branches that reach any distance
.export shell_start, shell_return
.import monitor                   ; Wozmon, in boot.s
; boot.s: names for the assembler (asm_names)
.import RESET, ECHO, PRBYTE, PRHEX, GETLINE, IN, irq, irq_vector, acia_delay
.import keyboard, VDP_BASE, ACIA_DATA, ACIA_STATUS, ACIA_COMMAND, ACIA_CONTROL
.import VIA_PORTA, VIA_PORTA_2, VIA_PORTB, VIA_DDRA, VIA_DDRB, VIA_SR, VIA_ACR, VIA_PCR, VIA_IFR, VIA_IER
.import VIA_T1C_L, VIA_T1C_H, VIA_T1L_L, VIA_T1L_H, VIA_T2C_L, VIA_T2C_H
.importzp HAS_KEY_DATA, kb_wptr, kb_rptr

.import OUTCH
.import sd_init, fat_mount, dir_open, dir_next, fat_find
.import fat_name, file_attr, file_cluster, file_size
.import print_inline, print_str, print_dec32, shell_newline
.importzp SD_END
.import get_char
.import name_check
.import dir_make, file_create, file_delete, file_save, file_save_prg, save_from, save_len
.import fat_move, fat_copy, dir_delete, move_folder
.importzp SD_ERR_NOT_FAT16, SD_ERR_EXISTS, SD_ERR_NOT_FOUND, SD_ERR_INSIDE, SD_ERR_FOLDER, SD_ERR_BAD_NAME
.import file_open, file_read, file_bytes, io_buffer
.import hex_print_byte

; Where "load" may put a file: up to the shell's own variables (boot.cfg).
LOAD_START = $0400
OTHER_CARD = 16                   ; an error of our own, after the SD library's
ASM_TEXT_MAX = 76             ; asm.prg's message must fit in the editor's bar
RUN_BACK = $A5
EDIT_MAX = $6000 - $100       ; the biggest file the editor takes, in bytes
; The screen has 80 columns and 30 rows; cat's last row is for its question.
SCREEN_COLUMNS = 80
PAGE_ROWS = 29
UP = $0B                      ; the arrow keys
DOWN = $0A
HISTORY_LINES = 4             ; how many commands the up arrow remembers
TAB_COMMANDS = 0
TAB_FILES = 1
TAB_FOLDERS = 2
TAB_ANY = 3                   ; files and folders
.import __RAM_START__
LOAD_END = __RAM_START__
.assert LOAD_END = $7A00, lderror, "change $7A00 in shell.s's messages too"

.segment "ZEROPAGE"
text_ptr: .res 2            ; load: where the next byte goes; help and Tab: a name

.segment "BSS"
shell_cmd_id: .res 1
shell_cmd_tmp: .res 1
shell_buffer_used: .res 1
shell_buffer: .res 64
cwd: .res 2                 ; first cluster of the current folder
card_ok: .res 1             ; 0: the card must be started first (see use_card)
name_arg: .res 2            ; where the command's file name is
hex_value: .res 2           ; the number get_hex found
hex_digits: .res 1
run_addr: .res 2            ; where the last file was loaded (0: none yet)
load_prg: .res 1            ; load: 2 for a .prg file (its first bytes are the address), else 0
load_given: .res 1          ; load: not 0: the command has an address
load_next: .res 2           ; load: where the next block goes
asm_line: .res 2            ; asm: the line with the mistake (0: none)
asm_used: .res 1            ; asm: characters in asm_text
asm_text: .res ASM_TEXT_MAX + 1   ; what asm.prg says
edit_args:                  ; what the editor gets (programs/edit.s):
edit_end: .res 2            ; where the text ends
edit_name: .res 2           ; the file's name
edit_place: .res 2          ; where the cursor goes: a position in the text
edit_line: .res 2           ; or a line, if it isn't 0
edit_note: .res 2           ; what the editor says first (0: nothing special)
edit_folder: .res 2         ; the folder the file is in
run_back: .res 1            ; RUN_BACK: go back to the editor after the program
back_name: .res 2           ; to this file (a name_arg)
back_folder: .res 2         ; in this folder
help_name: .res 1           ; help: where the command's name is in shell_buffer (0: cat)
help_start: .res 1          ; not 0: at the start of a line of help.txt
help_match: .res 1          ; not 0: in a line with "=": what to compare next
help_differs: .res 1        ; not 0: that line has another name
help_show: .res 1           ; not 0: in the page to print
cat_left: .res 2            ; cat: bytes of the block not printed yet
cat_char: .res 1            ; the character to print
cat_prev: .res 1            ; the one before it
cat_row: .res 1             ; rows of this page used so far
cat_column: .res 1          ; the column, 0-79
tab_start: .res 1           ; Tab: where the word to complete starts in shell_buffer
tab_used: .res 1            ; where it ends
tab_what: .res 1            ; what it can be: TAB_COMMANDS, TAB_FILES or TAB_FOLDERS
tab_list: .res 1            ; not 0: print the names that fit
tab_count: .res 1           ; how many names fit
tab_same: .res 1            ; how many characters they all start with
tab_name = asm_text         ; the first of them (64 bytes; not used at the same time)
run_name: .res 13           ; a program run by its name: "NAME.PRG"
history: .res HISTORY_LINES * 64 ; the last commands, newest first, zero-ended
history_sum: .res 2         ; history_check's result, if they're all right
history_at: .res 1          ; which one the line shows, from 1 (0: none)
path_folder: .res 2         ; mv: the folder a path leads to
path_name: .res 1           ; mv: where a name starts in shell_buffer

.code


; A program that ends comes back here. It may have used the card, or this
; memory, so the shell starts the card again when it next needs it.
shell_return:
  ldx #$ff
  txs
  cli
  cld
  stz card_ok
  jsr history_start
  jsr shell_newline
  lda run_back                    ; did the editor start it?
  cmp #RUN_BACK
  bne shell_next_command
  jmp back_to_editor

shell_start:
  ldx #$ff
  txs
  stz run_back
  stz card_ok
  stz run_addr
  stz run_addr + 1
  jsr history_start
  jsr print_inline
  .byte "SD card: ", 0
  jsr use_card                    ; says what's wrong if there's no card
  jsr print_inline
  .byte "ready", $0D, $0A, 0

shell_next_command:
  lda #0
  sta shell_buffer_used
  sta history_at
  ldx #0
@shell_prompt_char:
  lda shell_prompt, X
  beq @shell_prompt_done
  jsr OUTCH
  inx
  bra  @shell_prompt_char
@shell_prompt_done:

shell_next_char:
  ; receive char
  jsr get_char
  sta shell_cmd_tmp
  cmp #$0d      
  beq @run_command
  cmp #$09
  bne @not_tab
  jsr tab_complete
  bra shell_next_char
@not_tab:
  cmp #UP
  beq @arrow
  cmp #DOWN
  bne @not_arrow
@arrow:
  jsr history_show
  bra shell_next_char
@not_arrow:
  cmp #08
  bne  @not_backspace
  ldx shell_buffer_used
  beq shell_next_char           ; nothing to delete
  dex
  stx shell_buffer_used
  jmp @shell_next_char_skip
@not_backspace:
  ldx shell_buffer_used
  cpx #63                       ; full: the last byte is for the ending 0
  bcs shell_next_char
  cmp #' '                      ; an arrow key or another control code
  bcc shell_next_char
  sta shell_buffer, X
  inx
  stx shell_buffer_used
  ; print char
@shell_next_char_skip:
  jsr OUTCH
  bra shell_next_char
@run_command:
  jsr shell_newline
  ; set command ID to 0
  ldx shell_buffer_used
  cpx #0
  beq @no_command
  jsr history_add
  lda #0
  sta shell_cmd_id
@test_command_next:
  ldx shell_cmd_id              ; any more commands to compare?
  cpx built_in_count
  bcs @command_not_found        ; no more commands to compare
  jsr shell_command_test
  inc shell_cmd_id
  jmp @test_command_next
@no_command:                    ; pressed enter with nothing at the prompt
  jmp shell_next_command

@command_not_found:
  jsr run_by_name               ; a program? (only comes back if not)
  pha
  lda #<shell_not_found
  ldx #>shell_not_found
  jsr print_str
  jsr shell_newline
  pla
  cmp #SD_ERR_NOT_FOUND
  beq @no_command
  jmp card_error                ; the card can't be read: say so

; if command number shell_cmd_id is the one in shell_buffer then run it, oherwise return
shell_command_test:          
  ldx shell_cmd_id            ; id of this command
  lda built_in_cmd_offsets, X ; start character of this command name in built_in_cmd
  tax                         ; x is index for next character in built_in_cmd
  ldy #0                      ; y is index for next character in shell_buffer
@nextchar:
  tya                         ; check for end of shell command
  cmp shell_buffer_used
  bcs @shell_command_end
  lda shell_buffer, Y         ; next char in shell_buffer
  cmp #32                     ; check for separator between shell command and arg
  beq @shell_command_end
  cmp #'A'                    ; capitals count as small letters
  bcc @not_capital
  cmp #'Z' + 1
  bcs @not_capital
  ora #%00100000
@not_capital:
  sta shell_cmd_tmp           ; store to fixed addr for next computation
  lda built_in_cmd, X         ; next char in built_in_cmd
  cmp #0                      ; check for null
  beq @command_not_match      ; command we are checking has ended, user command has not
  cmp shell_cmd_tmp           ; check for char is equal
  bne @command_not_match
  inx
  iny
  jmp @nextchar
@shell_command_end:           ; user command ended
  lda built_in_cmd, X         ; next char of command we are checking against
  cmp #0                      ; if we read a null here it is a match
  beq @command_match          ; command we are checking also ended
@command_not_match:
  rts
@command_match:               ; run the command
  lda shell_cmd_id            ; Get command ID, multiply by 2, jump to it.
  asl                         ; Multiply by 2 - mem address is 2 bytes
  tax
  jmp (built_in_main, X) ; jump to this main method

shell_not_found: .asciiz "Command not found"
shell_prompt: .asciiz "# "

sys_exit:  ; Jump here to hand control back to shell
  ldx #$ff ; Discard stack
  txs
  cli
  jmp shell_next_command

;
; Built-in command table
;
CP = 15                         ; cp's number
built_in_count: .byte 18
built_in_cmd_offsets:
.byte 0
.byte 5
.byte 8
.byte 11
.byte 17
.byte 23
.byte 26
.byte 31
.byte 35
.byte 40
.byte 44
.byte 49
.byte 53
.byte 58
.byte 62
.byte 65
.byte 68
.byte 74

built_in_cmd:
.asciiz "echo"
.asciiz "ls"
.asciiz "cd"
.asciiz "mkdir"
.asciiz "touch"
.asciiz "rm"
.asciiz "save"
.asciiz "mon"
.asciiz "load"
.asciiz "run"
.asciiz "help"
.asciiz "cat"
.asciiz "edit"
.asciiz "asm"
.asciiz "mv"
.asciiz "cp"
.asciiz "rmdir"
.asciiz "basic"
; .asciiz "MEM" ; inspect memory

built_in_main:
.word shell_echo_main
.word shell_ls_main
.word change_directory
.word make_directory
.word touch_file
.word remove_file
.word save_memory
.word start_monitor
.word load_file
.word run_program
.word show_help
.word print_file
.word edit_file
.word assemble
.word move_file
.word move_file                 ; cp
.word remove_directory
.word start_basic

; What Tab completes after each command.
TAB_NOTHING = 4
tab_kinds:
.byte TAB_NOTHING               ; echo
.byte TAB_NOTHING               ; ls
.byte TAB_FOLDERS               ; cd
.byte TAB_NOTHING               ; mkdir
.byte TAB_NOTHING               ; touch
.byte TAB_FILES                 ; rm
.byte TAB_FILES                 ; save
.byte TAB_NOTHING               ; mon
.byte TAB_FILES                 ; load
.byte TAB_FILES                 ; run
.byte TAB_COMMANDS              ; help
.byte TAB_FILES                 ; cat
.byte TAB_FILES                 ; edit
.byte TAB_FILES                 ; asm
.byte TAB_ANY                   ; mv
.byte TAB_ANY                   ; cp
.byte TAB_FOLDERS               ; rmdir
.byte TAB_FILES                 ; basic

; -------- commands -------

shell_echo_main:
  ldx #5
  cpx shell_buffer_used         ; nothing after "echo"
  bcs @shell_echo_done
@shell_echo_char:
  lda shell_buffer, X
  jsr OUTCH
  inx
  cpx shell_buffer_used
  bcs @shell_echo_done
  jmp @shell_echo_char
@shell_echo_done:
  jsr shell_newline
  lda #0
  jmp sys_exit

shell_ls_main:
    jsr use_card            ; opens the folder from its start, every time
    stz cat_row

list_folder:
    jsr dir_next
    bcs @end
    lda cat_row             ; a page at a time (an empty line comes last)
    cmp #PAGE_ROWS - 1
    bcc @room
    jsr next_page
    bcs @stop
@room:
    inc cat_row
    lda #<fat_name
    ldx #>fat_name
    jsr print_str
    lda file_attr
    and #$10                        ; the folder bit
    beq @file
    jsr print_inline
    .byte "  <folder>", $0D, $0A, 0
    bra list_folder
@file:
    jsr print_inline
    .byte "  ", 0
    lda #<file_size
    ldx #>file_size
    jsr print_dec32
    jsr print_inline
    .byte " bytes", $0D, $0A, 0
    bra list_folder
@end:
    cmp #SD_END
    beq @done
    jmp card_error
@done:
    jsr shell_newline
@stop:
    jmp sys_exit


change_directory:
    jsr use_card            ; look in the current folder
    ldx shell_buffer_used
    stz shell_buffer, x     ; end the name with a 0
    cpx #4                  ; "cd" with no name: back to the top
    bcc @top
    lda #<(shell_buffer + 3)
    ldx #>(shell_buffer + 3)
    jsr fat_find            ; the name after "cd "
    bcs @bad
    lda file_attr
    and #$10
    beq @bad                ; it's a file
    lda file_cluster
    sta cwd
    lda file_cluster + 1
    sta cwd + 1
    jsr shell_newline
    jmp sys_exit
@top:
    stz cwd
    stz cwd + 1
    jsr shell_newline
    jmp sys_exit
@bad:
    jsr print_inline
    .byte "No such folder", $0D, $0A, 0
    jsr shell_newline
    jmp sys_exit

; mkdir NAME
make_directory:
  lda #6                          ; the name is after "mkdir "
  jsr get_name
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr dir_make
  bcs @error
  jmp sys_exit
@error:
  jmp card_error

; touch NAME
touch_file:
  lda #6                          ; after "touch "
  jsr get_name
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr file_create
  bcc @done
  cmp #SD_ERR_EXISTS              ; it's there already: that's fine
  beq @done
  jmp card_error
@done:
  jmp sys_exit

; rm NAME
remove_file:
  lda #3                          ; after "rm "
  jsr get_name
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr fat_find
  bcs @error
  jsr file_delete
  bcs @error
  jmp sys_exit
@error:
  jmp card_error

; rmdir NAME: delete an empty folder
remove_directory:
  lda #6                          ; after "rmdir "
  jsr get_name
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr fat_find
  bcs @error
  jsr dir_delete
  bcs @error
  jmp sys_exit
@error:
  jmp card_error

; cp NAME NEW-NAME, cp NAME FOLDER: copy a file. The same as mv, up to the end.
; mv NAME NEW-NAME, mv NAME FOLDER: rename or move a file or a folder. Both can
; be paths, like "games/a.prg", "../a.prg" or "/a.prg".
move_file:
  lda #3                          ; after "mv " or "cp "
  jsr get_name
  ldy #3
  jsr skip_spaces
  phy
  jsr end_name                    ; Y = the second name
  jcs @usage
  sty path_name
  jsr end_name                    ; and nothing after it
  jcc @usage
  jsr use_card

  ; Where to? A folder that's there: into it. Else the last part is the name.
  lda path_name
  jsr find_path
  bcs @error
  ldx #0                          ; keep the name
  lda (text_ptr)
  beq @into
  lda text_ptr
  ldx text_ptr + 1
  jsr fat_find
  bcs @new_name
  lda file_attr
  and #$10
  beq @file
  jsr into_folder
  ldx #0
  bra @into
@new_name:
  cmp #SD_ERR_NOT_FOUND
  bne @error
@file:
  ldx text_ptr + 1
@into:
  lda path_folder
  sta move_folder
  lda path_folder + 1
  sta move_folder + 1
  ply
  phx                             ; the new name, or 0
  lda text_ptr
  pha

  ; What? A "/" at its end says nothing new.
  tya
  tax
@end:
  inx
  lda shell_buffer, x
  bne @end
  lda shell_buffer - 1, x
  cmp #'/'
  bne @what
  stz shell_buffer - 1, x
@what:
  tya
  jsr find_path
  bcs @error
  lda (text_ptr)
  bne @name
  ldx shell_cmd_id                ; ".", ".." and "/" can't go anywhere
  lda #SD_ERR_INSIDE
  cpx #CP
  bne @error
  lda #SD_ERR_FOLDER
  bra @error
@name:
  lda text_ptr
  ldx text_ptr + 1
  jsr fat_find
  bcs @error
  pla
  plx
  ldy shell_cmd_id
  cpy #CP
  beq @copy
  jsr fat_move
  bra @finished
@copy:
  jsr fat_copy
@finished:
  bcs @error
  jmp sys_exit
@error:
  jmp card_error
@usage:
  lda shell_cmd_id
  cmp #CP
  beq @copy_usage
  jsr print_inline
  .byte "Use: mv NAME NEW-NAME, or mv NAME FOLDER", $0D, $0A, 0
  jmp sys_exit
@copy_usage:
  jsr print_inline
  .byte "Use: cp NAME NEW-NAME, or cp NAME FOLDER", $0D, $0A, 0
  jmp sys_exit

; Follow the path at position A of shell_buffer up to its last part. Out:
; path_folder = the folder that is in, and it's open; text_ptr = the last part
; (empty if the path is only folders). Carry set = failed (A = the error).
find_path:
  clc
  adc #<shell_buffer
  sta text_ptr
  lda #>shell_buffer
  adc #0
  sta text_ptr + 1
  lda cwd
  sta path_folder
  lda cwd + 1
  sta path_folder + 1
  lda (text_ptr)                  ; "/...": from the top folder
  cmp #'/'
  bne @part
  stz path_folder
  stz path_folder + 1
@slash:
  inc text_ptr                    ; (the line doesn't cross a page: see below)
@part:
  lda (text_ptr)
  cmp #'/'                        ; "//" is the same as "/"
  beq @slash
  jsr open_path
  ldy #$FF                        ; how long is this part?
@next:
  iny
  lda (text_ptr), y
  beq @last
  cmp #'/'
  bne @next
  lda #0                          ; a folder: go into it
  sta (text_ptr), y
  phy
  jsr @enter
  ply
  bcs @failed
  tya
  adc text_ptr                    ; (carry clear)
  sta text_ptr
  bra @slash

@last:
  cpy #0
  beq @ok
  cpy #3                          ; "." and ".." are folders, too
  bcs @ok
  lda (text_ptr)
  cmp #'.'
  bne @ok
  cpy #1
  beq @dots
  phy
  ldy #1
  lda (text_ptr), y
  ply
  cmp #'.'
  bne @ok
@dots:
  phy
  jsr @enter
  ply
  bcs @failed
  tya                             ; and nothing comes after them
  adc text_ptr
  sta text_ptr
  jmp open_path
@ok:
  clc
@failed:
  rts

@enter:
  lda path_folder                 ; the top folder has no "." and ".."
  ora path_folder + 1
  bne @find
  lda (text_ptr)
  cmp #'.'
  beq @ok
@find:
  lda text_ptr
  ldx text_ptr + 1
  jsr fat_find
  bcs @failed
  lda file_attr
  and #$10
  bne into_folder
  lda #SD_ERR_NOT_FOUND
  sec
  rts

; path_folder = the folder fat_find found. Carry clear.
into_folder:
  lda file_cluster
  sta path_folder
  lda file_cluster + 1
  sta path_folder + 1
  clc
  rts

open_path:
  lda path_folder
  ldx path_folder + 1
  jmp dir_open
.assert >shell_buffer = >(shell_buffer + 63), lderror, "find_path needs shell_buffer in one page"

; save NAME ADDRESS LENGTH: both in hex, like "save game.bin 0400 1F0"
save_memory:
  lda #5                          ; after "save "
  jsr get_name
  ldy #5
  jsr end_name
  bcs @usage                      ; nothing after the name
  jsr get_hex                     ; the address
  bcs @usage
  lda hex_value
  sta save_from
  lda hex_value + 1
  sta save_from + 1
  jsr get_hex                     ; the length
  bcs @usage
  lda hex_value
  sta save_len
  lda hex_value + 1
  sta save_len + 1
  jsr skip_spaces                 ; nothing may follow it
  beq @save
@usage:
  jsr print_inline
  .byte "Use: save NAME ADDRESS LENGTH (in hex)", $0D, $0A, 0
  jmp sys_exit
@save:
  jsr use_card
  lda name_arg
  jsr is_prg
  bcs @prg
  lda name_arg
  ldx name_arg + 1
  jsr file_save
  bra @saved
@prg:
  lda name_arg
  ldx name_arg + 1
  jsr file_save_prg
@saved:
  bcs @error
  jmp sys_exit
@error:
  jmp card_error

; mon: Wozmon. Q comes back to the shell.
start_monitor:
  ldx #$ff
  txs
  jmp monitor

; basic, basic NAME: go to BASIC, in the other half of the ROM. A GAL (../gal/romswitch.pld)
; switches the halves: a write to SELECT_SHELL or SELECT_BASIC, and a reset
; selects the shell. Without the GAL, this only starts the shell again.
;
; The ROM changes under the program that switches it, so these few instructions
; run in RAM, where BASIC leaves them alone: CALL 752 in BASIC runs the first
; ones, to come back here.
SELECT_SHELL = $9800
SELECT_BASIC = $9C00
SWITCH = $02F0                  ; 752, between BASIC's input buffer and irq_vector

; What BASIC gets, in RAM it leaves alone (basic/min_mon.s knows FILE_NAME):
BASIC_OK = $02C0                ; 2 bytes, BASIC_MARK: the rest is filled in
BASIC_FOLDER = $02C2            ; 2 bytes: the folder for SAVE and LOAD
FILE_NAME = $02C4               ; 18 bytes: a file's name (0: none)
BASIC_MARK = $5AB5
start_basic:
  stz FILE_NAME
  ldx shell_buffer_used
  stz shell_buffer, x             ; end the line with a 0
  ldy #5                          ; after "basic"
  jsr skip_spaces
  beq @folder                     ; no name
  tya
  jsr get_name
  jsr end_name
  bcc @usage                      ; something after the name
  jsr use_card
  lda name_arg
  sta text_ptr
  lda name_arg + 1
  sta text_ptr + 1
  ldx #0                          ; X = 4 after a dot: no ".BAS" to add
  ldy #0
@name:
  lda (text_ptr), y
  beq @ending
  cmp #'.'
  bne @char
  ldx #4
@char:
  sta FILE_NAME, y
  iny
  cpy #13                         ; too long for a file: it won't be found
  bne @name
@ending:
  cpx #4
  beq @named
  lda dot_bas, x
  sta FILE_NAME, y
  iny
  inx
  bra @ending
@named:
  lda #0
  sta FILE_NAME, y
  lda #<FILE_NAME                 ; say so here if it isn't there
  ldx #>FILE_NAME
  jsr fat_find
  bcs @error
  lda file_attr
  and #$10
  beq @folder
  lda #SD_ERR_FOLDER
@error:
  jmp card_error
@usage:
  jsr print_inline
  .byte "Use: basic, or basic NAME", $0D, $0A, 0
  jmp sys_exit

@folder:
  lda #<BASIC_MARK
  sta BASIC_OK
  lda #>BASIC_MARK
  sta BASIC_OK + 1
  stz BASIC_FOLDER
  stz BASIC_FOLDER + 1
  lda card_ok
  beq @switch
  lda cwd
  sta BASIC_FOLDER
  lda cwd + 1
  sta BASIC_FOLDER + 1
@switch:
  sei                           ; BASIC turns interrupts on when it's ready
  lda #$7F                      ; the VIA as after a reset: no interrupts,
  sta VIA_IER                   ; no timers, all pins inputs
  stz VIA_ACR
  stz VIA_DDRA
  stz VIA_DDRB
  stz VIA_PORTA
  ldx #switch_end - to_shell - 1
@copy:
  lda to_shell, x
  sta SWITCH, x
  dex
  bpl @copy
  jmp SWITCH + (to_basic - to_shell)

to_shell:                       ; (these run at SWITCH)
  sei
  sta SELECT_SHELL
  jmp ($FFFC)                   ; the shell's reset
to_basic:
  sta SELECT_BASIC
  jmp ($FFFC)                   ; BASIC's reset
switch_end:
.assert SWITCH + (switch_end - to_shell) <= $02FE, error, "the switch runs into irq_vector"
dot_bas: .byte ".BAS"

; basic_file: BASIC's SAVE and LOAD. BASIC calls this through the jump table,
; with the interrupts off (basic/min_mon.s: FILE_CALL). RAM from LOAD_END up is
; the shell's here too: BASIC keeps out of it. Its zero page is put back.
; In:  A = the job, FILE_NAME = the file
; Out: A = the answer
JOB_SAVE = 0
JOB_LOAD = 1
JOB_START = 2                   ; BASIC has just started: load FILE_NAME, if any
FILE_DONE = 0
FILE_LOADED = 1
FILE_FAILED = 2                 ; the message is printed
FILE_GONE = 3                   ; the same, and the program in memory is damaged
BASIC_START = $0301             ; where BASIC's program starts...
BASIC_END = $7B                 ; ...and its pointer to where it ends (Svarl)
SHELL_ZP = $10                  ; the shell's and the library's zero page
SHELL_ZP_SIZE = $14
.import __ZP_LAST__
.assert __ZP_LAST__ <= SHELL_ZP + SHELL_ZP_SIZE, lderror, "basic_file must save more of the zero page"
.segment "BSS"
basic_job: .res 1
basic_zp: .res SHELL_ZP_SIZE
.code
basic_file:
  sta basic_job
  ldx #SHELL_ZP_SIZE - 1
@keep:
  lda SHELL_ZP, x
  sta basic_zp, x
  dex
  bpl @keep
  jsr basic_file_job
  sta basic_job
  ldx #SHELL_ZP_SIZE - 1
@back:
  lda basic_zp, x
  sta SHELL_ZP, x
  dex
  bpl @back
  lda basic_job
  rts

basic_file_job:
  lda BASIC_OK                    ; did BASIC start from the shell?
  cmp #<BASIC_MARK
  bne @no_shell
  lda BASIC_OK + 1
  cmp #>BASIC_MARK
  beq @known
@no_shell:
  lda #<BASIC_MARK
  sta BASIC_OK
  lda #>BASIC_MARK
  sta BASIC_OK + 1
  stz BASIC_FOLDER
  stz BASIC_FOLDER + 1
  lda basic_job
  cmp #JOB_START
  bne @known
  stz FILE_NAME
@known:
  lda FILE_NAME
  bne @card
  lda #FILE_DONE                  ; just "basic"
  rts
@card:
  stz card_ok                     ; start the card every time: BASIC's POKEs can
  lda BASIC_FOLDER                ; reach its pins, and it may be another card
  sta edit_folder
  lda BASIC_FOLDER + 1
  sta edit_folder + 1
  jsr open_edit_folder
  bcs @error
  jsr @is_list                    ; "$" isn't a file: LOAD lists the folder
  lda basic_job
  jne @load

  lda #SD_ERR_BAD_NAME
  bcs @error
  sec                             ; SAVE: from BASIC_START to BASIC_END
  lda BASIC_END
  sbc #<BASIC_START
  sta save_len
  lda BASIC_END + 1
  sbc #>BASIC_START
  sta save_len + 1
  bne @save
  lda save_len
  cmp #3                          ; an empty one is 2 zeros
  bcs @save
  jsr print_inline
  .byte "There's no program to save", $0D, $0A, 0
  lda #FILE_FAILED
  rts
@save:
  lda #<BASIC_START
  sta save_from
  lda #>BASIC_START
  sta save_from + 1
  lda #<FILE_NAME
  ldx #>FILE_NAME
  jsr file_save_prg               ; its address first, like a .prg
  bcs @error
  lda #FILE_DONE
  rts

@error:
  ldx #FILE_FAILED
@say:
  phx
  jsr card_text
  jsr print_str
  jsr shell_newline
  pla
  rts
@not_basic:
  jsr print_inline
  .byte "That's not a BASIC program", $0D, $0A, 0
  lda #FILE_FAILED
  rts
@too_big:
  jsr print_inline
  .byte "That program is too big", $0D, $0A, 0
  lda #FILE_FAILED
  rts

@load:
  jcs @list
  lda #<FILE_NAME
  ldx #>FILE_NAME
  jsr fat_find
  bcs @error
  jsr file_open
  bcs @error
  jsr file_read
  bcc @first
  cmp #SD_END                     ; an empty file
  beq @not_basic
  bra @error
@first:
  lda io_buffer                   ; every saved program starts with its address
  cmp #<BASIC_START
  bne @not_basic
  lda io_buffer + 1
  cmp #>BASIC_START
  bne @not_basic
  lda file_size + 2
  ora file_size + 3
  bne @too_big
  lda file_size                   ; address + 2 zeros, or more
  cmp #4
  lda file_size + 1
  sbc #0
  jcc @not_basic
  lda file_size
  cmp #<(LOAD_END - BASIC_START + 3)
  lda file_size + 1
  sbc #>(LOAD_END - BASIC_START + 3)
  bcs @too_big
  lda #<(BASIC_START - 2)         ; the first block, without the address
  sta load_next
  lda #>(BASIC_START - 2)
  sta load_next + 1
  ldy #2
  jsr copy_rest
  jsr load_blocks
  ldx #FILE_GONE
  jcs @say

  lda #<BASIC_START               ; go through its lines, to be sure BASIC can
  sta text_ptr
  lda #>BASIC_START
  sta text_ptr + 1
@line:
  ldy #1
  lda (text_ptr), y               ; 0: the end of the program
  beq @end
  ldy #4                          ; after the pointer and the line number
@text:
  iny
  beq @damaged                    ; no line is that long
  lda (text_ptr), y
  bne @text
  tya
  sec                             ; past the 0 that ends the line
  adc text_ptr
  sta text_ptr
  bcc @inside
  inc text_ptr + 1
@inside:
  lda text_ptr
  cmp load_next
  lda text_ptr + 1
  sbc load_next + 1
  bcc @line
@damaged:
  jsr print_inline
  .byte "That program is damaged", $0D, $0A, 0
  lda #FILE_GONE
  rts
@end:
  clc                             ; the file must end here too
  lda text_ptr
  adc #2
  tax
  lda text_ptr + 1
  adc #0
  cmp load_next + 1
  bne @damaged
  cpx load_next
  bne @damaged
  stx BASIC_END
  sta BASIC_END + 1
  lda basic_job
  cmp #JOB_START
  bne @loaded
  lda #<fat_name
  ldx #>fat_name
  jsr print_str
  jsr print_inline
  .byte " is loaded", $0D, $0A, 0
@loaded:
  lda #FILE_LOADED
  rts

; The names in the folder, in 5 columns; a folder ends in "/". It doesn't stop
; after a page like ls: the keyboard is BASIC's now.
@list:
  lda edit_folder
  ldx edit_folder + 1
  jsr dir_open
  bcs @list_error
  stz cat_column
@entry:
  jsr dir_next
  bcs @list_end
  lda fat_name                    ; not "." and ".."
  cmp #'.'
  beq @entry
  lda #<fat_name
  ldx #>fat_name
  jsr print_str
  ldx #0
@length:
  lda fat_name, x
  beq @mark
  inx
  bra @length
@mark:
  phx
  lda file_attr
  and #$10
  beq @mark_file
  lda #'/'
  bra @marked
@mark_file:
  lda #' '
@marked:
  jsr OUTCH
  plx
  inc cat_column
  lda cat_column
  cmp #5
  bne @pad
  stz cat_column
  jsr shell_newline
  bra @entry
@pad:                             ; to 16 characters
  phx
  lda #' '
  jsr OUTCH
  plx
  inx
  cpx #15
  bcc @pad
  bra @entry
@list_end:
  cmp #SD_END
  bne @list_error
  lda cat_column                  ; end the last row
  beq @listed
  jsr shell_newline
@listed:
  lda #FILE_DONE
  rts
@list_error:
  jmp @error

@is_list:                         ; carry set = the name is "$" (BASIC has put
  lda FILE_NAME                   ; ".BAS" after it)
  cmp #'$'
  bne @a_file
  lda FILE_NAME + 1
  cmp #'.'
  beq @it_is                      ; (that sets the carry)
@a_file:
  clc
@it_is:
  rts

; cat NAME: print a file as text, a page at a time
print_file:
  lda #4                          ; after "cat "
  jsr get_name
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr fat_find
  bcc :+
  jmp card_error
:
  stz help_name                   ; print all of it
print_open:                       ; print the file that was found
  jsr file_open
  jcs @error
  lda #1
  sta help_start
  stz help_match
  stz help_show
  stz cat_row
  stz cat_column
  stz cat_prev
@block:
  jsr file_read                   ; the next 512 bytes or less
  bcs @end
  lda #<io_buffer
  sta text_ptr
  lda #>io_buffer
  sta text_ptr + 1
  lda file_bytes
  sta cat_left
  lda file_bytes + 1
  sta cat_left + 1
@char:
  lda cat_left                    ; all printed?
  ora cat_left + 1
  beq @block
  lda (text_ptr)
  ldx help_name
  bne @help
  jsr cat_print
  bra @printed
@help:
  jsr help_char
@printed:
  bcs @stop
  inc text_ptr
  bne @same_page
  inc text_ptr + 1
@same_page:
  lda cat_left                    ; cat_left = cat_left - 1
  bne @low_only
  dec cat_left + 1
@low_only:
  dec cat_left
  bra @char
@end:
  cmp #SD_END
  bne @error
  lda help_name
  beq @all
  lda help_show
  bne @all
  jsr print_inline
  .byte "No such command. Type help to list them", $0D, $0A, 0
@all:
  lda cat_column                  ; the prompt starts on a new line
  beq @stop
  jsr shell_newline
@stop:
  jmp sys_exit
@error:
  jmp card_error

; Print character A of a file. When the page is full, first ask whether to go
; on. Out: carry set = stop.
cat_print:
  sta cat_char
  cmp #$0A                        ; the end of a line can be $0D, $0A or both
  bne @print
  lda cat_prev
  cmp #$0D
  beq @done                       ; the $0D gave the new line already
@print:
  lda cat_row
  cmp #PAGE_ROWS
  bcc @room
  jsr next_page
  bcs @stop
@room:
  lda cat_char
  cmp #$0D
  beq @new_line
  cmp #$0A
  beq @new_line
  cmp #$09
  beq @tab
  cmp #$7F                        ; print a dot for other control codes: they
  beq @dot                        ; could upset the screen
  cmp #' '
  bcs @plain
@dot:
  lda #'.'
@plain:
  jsr cat_column_print
  bra @done
@tab:                             ; spaces up to the next multiple of 8
  lda #' '
  jsr cat_column_print
  lda cat_column
  and #%00000111
  bne @tab
  bra @done
@new_line:
  jsr shell_newline
  stz cat_column
  inc cat_row
@done:
  lda cat_char
  sta cat_prev
  clc
@stop:
  rts

; Print A and count the column. After the last one the screen goes on to the
; next row by itself.
cat_column_print:
  jsr OUTCH
  inc cat_column
  lda cat_column
  cmp #SCREEN_COLUMNS
  bcc @done
  stz cat_column
  inc cat_row
@done:
  rts

; Wait for Enter (carry clear: a new page) or q (carry set: stop).
next_page:
  jsr print_inline
  .byte "-- Enter: next page, q: stop --", 0
@key:
  jsr get_char
  cmp #$0D
  beq @go_on
  cmp #$03                        ; Ctrl+C stops too
  beq @answer
  jsr to_small
  cmp #'q'
  bne @key
  sec
  bra @answer
@go_on:
  stz cat_row
  clc
@answer:                          ; (CMP set the carry for Ctrl+C)
  php
  jsr print_inline                ; wipe the question
  .byte $0D, "                               ", $0D, 0
  plp
  rts

; edit NAME: change a text file, or write a new one, with edit.prg, from the
; card's bin folder (programs/edit.s)
edit_file:
  lda #5                          ; after "edit "
  jsr get_name
  ldx shell_buffer_used
  jsr trim_end
  lda #<LOAD_START                ; the cursor starts at the top
  sta edit_place
  lda #>LOAD_START
  sta edit_place + 1
  stz edit_line
  stz edit_line + 1
  stz edit_note + 1
open_editor:                      ; edit the file name_arg
  jsr use_card
  lda #<@edit_prg
  ldx #>@edit_prg
  jsr load_tool
  bcc @loaded
  cmp #SD_ERR_NOT_FOUND
  jne @error
  jsr print_inline
  .byte "Copy edit.prg to the card's bin folder first", $0D, $0A, 0
  jmp sys_exit
@loaded:
  lda #<LOAD_START                ; the text goes where programs go
  sta load_next
  lda #>LOAD_START
  sta load_next + 1
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr fat_find
  jcs @new
  jsr file_open
  jcs @error
  lda file_size + 2
  ora file_size + 3
  jne @too_big
  lda #<EDIT_MAX
  cmp file_size
  lda #>EDIT_MAX
  sbc file_size + 1
  jcc @too_big
  jsr load_blocks
  jcs @error
  ldx #0                          ; no message
  lda file_attr
  and #$01
  beq @edit
  lda #<@read_only
  ldx #>@read_only
@edit:
  ldy edit_note + 1               ; a message from the assembler goes first
  bne @start
  sta edit_note
  stx edit_note + 1
@start:
  lda load_next
  sta edit_end
  lda load_next + 1
  sta edit_end + 1
  lda name_arg
  sta edit_name
  lda name_arg + 1
  sta edit_name + 1
  lda cwd
  sta edit_folder
  lda cwd + 1
  sta edit_folder + 1
  jsr @editor
  stz run_addr                    ; only the shell can start it
  stz run_addr + 1
  cmp #EDIT_RUN
  beq @run                        ; Ctrl+R
  bcc @quit
  jsr print_inline
  .byte "This edit.prg is for another ROM", $0D, $0A, 0
@quit:
  jmp sys_exit
@editor:
  lda #<edit_table
  ldx #>edit_table
  jmp (run_addr)

@run:                             ; (the file is saved)
  jsr print_inline
  .byte "Assembling...", $0D, $0A, 0
  jsr asm_run
  bcs @mistake
  jsr print_str
  jsr shell_newline
  ldx #0                          ; "hello.prg  23 bytes...": keep the name
@name:
  inx
  lda asm_text - 1, x
  cmp #' '
  bne @name
  lda asm_text, x
  cmp #' '
  bne @name
  stz asm_text - 1, x
  lda name_arg
  sta back_name
  lda name_arg + 1
  sta back_name + 1
  lda cwd
  sta back_folder
  lda cwd + 1
  sta back_folder + 1
  lda #<asm_text
  sta name_arg
  lda #>asm_text
  sta name_arg + 1
  jsr use_card
  jsr asm_find
  bcs @error
  stz load_given
  sec                             ; a .prg
  jsr load_found
  lda #RUN_BACK
  sta run_back
  jmp start_program

@mistake:                         ; back to the editor, at that line
  sta edit_note
  stx edit_note + 1
  lda asm_line
  sta edit_line
  lda asm_line + 1
  sta edit_line + 1
  and asm_line                    ; $FFFF: it isn't about a line
  cmp #$FF
  jne open_editor
  stz edit_line
  stz edit_line + 1
  jmp open_editor
@new:
  cmp #SD_ERR_NOT_FOUND
  bne @error
  lda name_arg                    ; say so now if it can't be saved later
  ldx name_arg + 1
  jsr name_check
  bcs @error
  lda #<@new_file
  ldx #>@new_file
  jmp @edit
@error:
  jmp card_error
@too_big:
  jsr print_inline
  .byte "Too big: the editor takes files up to 24320 bytes", $0D, $0A, 0
  jmp sys_exit
@new_file:  .asciiz "New file"
@read_only: .asciiz "This file is read-only: you can't save changes"
@edit_prg:  .asciiz "edit.prg"

; What edit.prg uses. If this changes, change EDIT_VERSION here and in edit.s.
EDIT_VERSION = 1
EDIT_RUN = 1                      ; it returns this for Ctrl+R; 0 for Ctrl+Q
edit_table:
  .word EDIT_VERSION, edit_args, get_char, name_is_asm, edit_save

; Save the A/X bytes at LOAD_START to the file the editor has open. Carry set:
; it failed, and A/X = why, in words.
edit_save:
  sta save_len
  stx save_len + 1
  lda #<LOAD_START
  sta save_from
  lda #>LOAD_START
  sta save_from + 1
  jsr @write
  bcc @done
  jsr card_text
  sec
@done:
  rts

@write:
  jsr open_edit_folder
  bcs @done
  lda name_arg
  ldx name_arg + 1
  jmp file_save

; Get the card ready and open edit_folder. Carry set = A says why not.
open_edit_folder:
  jsr open_card
  bcs @done
  lda edit_folder                 ; the top folder is always there
  ora edit_folder + 1
  beq @opened
  lda edit_folder                 ; if the card was taken out in between, make
  ldx edit_folder + 1             ; sure our folder is still where it was: its
  jsr dir_open                    ; first entry is "." and gives its place
  jsr dir_next
  bcs @lost
  lda file_cluster
  cmp edit_folder
  bne @lost
  lda file_cluster + 1
  cmp edit_folder + 1
  bne @lost
  lda fat_name
  cmp #'.'
  bne @lost
  lda fat_name + 1
  bne @lost
  lda edit_folder
  sta cwd
  lda edit_folder + 1
  sta cwd + 1
@opened:
  clc
@done:
  rts
@lost:
  lda #OTHER_CARD
  sec
  rts

; Load the program A/X (asm.prg, edit.prg) from the card's bin folder. Carry
; set = it isn't there or the card can't be read (A = the error).
load_tool:
  stz run_addr
  stz run_addr + 1
  stz load_given
  jsr find_in_bin
  bcs @done
  sec                             ; it's a .prg
  jsr load_found
  jsr open_card                   ; back to the current folder
@done:
  rts

; Find the file A/X in the folder "bin" of the card's top folder: the shell's
; own files are there. Out: like fat_find. The folder bin stays open.
find_in_bin:
  pha
  phx
  lda #0
  tax
  jsr dir_open                    ; the top folder
  lda #<@bin
  ldx #>@bin
  jsr fat_find
  bcs @failed
  lda file_attr
  and #$10                        ; a file with that name?
  beq @not_there
  lda file_cluster
  ldx file_cluster + 1
  jsr dir_open
  plx
  pla
  jmp fat_find
@not_there:
  lda #SD_ERR_NOT_FOUND
@failed:
  plx
  ply
  sec
  rts
@bin: .asciiz "bin"

; The program that Ctrl+R started has ended.
back_to_editor:
  stz run_back
  jsr print_inline
  .byte "Press a key to go back to the editor", 0
  lda kb_wptr                     ; (forget the keys the program didn't read)
  sta kb_rptr
  jsr get_char
  lda back_name
  sta name_arg
  lda back_name + 1
  sta name_arg + 1
  stz edit_line
  stz edit_line + 1
  stz edit_note + 1
  jsr use_card
  lda back_folder
  sta cwd
  lda back_folder + 1
  sta cwd + 1
  jmp open_editor

; asm NAME: assemble a source file with asm.prg, from the card's bin folder
assemble:
  lda #4                          ; after "asm "
  jsr get_name
  ldx shell_buffer_used
  jsr trim_end
  jsr asm_run
  jsr print_str
  jsr shell_newline
  jmp sys_exit

; Assemble the file name_arg with asm.prg (programs/asm.s). Out: A/X = what it
; says, carry set = it failed: at line asm_line, if that isn't 0.
asm_run:
  stz asm_used
  stz asm_text
  lda #$FF                        ; asm.prg changes this if all is well
  sta asm_line
  sta asm_line + 1
  jsr open_card
  bcs @error
  jsr asm_find                    ; is the source there?
  bcs @error
  lda #<@asm
  ldx #>@asm
  jsr load_tool
  bcs @no_asm
  jsr @start
  stz run_addr                    ; it isn't there any more
  stz run_addr + 1
  bcs @error
  lda asm_line
  ora asm_line + 1
  cmp #1                          ; carry set if it isn't 0
  lda #<asm_text
  ldx #>asm_text
  rts
@start:                           ; A/X: where it finds what it needs
  lda #<asm_table
  ldx #>asm_table
  jmp (run_addr)
@no_asm:
  cmp #SD_ERR_NOT_FOUND
  bne @error
  lda #<@copy_it
  ldx #>@copy_it
  bra @failed
@error:
  jsr card_text
@failed:
  stz asm_line
  stz asm_line + 1
  sec
  rts
@asm:     .asciiz "asm.prg"
@copy_it: .asciiz "Copy asm.prg to the card's bin folder first"

; asm.prg prints with this: it goes in asm_text, without the line ends.
asm_print:
  cmp #' '
  bcc @done
  phx
  ldx asm_used
  cpx #ASM_TEXT_MAX
  bcs @full
  sta asm_text, x
  stz asm_text + 1, x
  inc asm_used
@full:
  plx
@done:
  rts

; What asm.prg uses. If this changes, change ASM_VERSION here and in asm.s.
ASM_VERSION = 2
asm_table:
  .word ASM_VERSION, LOAD_END, name_arg, io_buffer, file_bytes, save_from, save_len
  .word asm_names, asm_open, file_read, asm_save, asm_print, asm_line

; What a program gets that is started by its name or with run. Version 0: so
; asm.prg and edit.prg know that they have no file to work on.
run_table:
  .word 0, 0, 0, 0, 0, 0, 0
  .word 0, 0, 0, 0, OUTCH, 0
.assert * - run_table = run_table - asm_table, error, "run_table must be like asm_table"

; Open the source file, from its start.
asm_open:
  jsr open_card
  bcs asm_done
  jsr asm_find
  bcs asm_done
  jmp file_open
asm_find:
  lda name_arg
  ldx name_arg + 1
  jmp fat_find

; Save to the file A/X, in the current folder.
asm_save:
  pha
  phx
  jsr open_card
  plx
  ply                             ; (A may be an error)
  bcs asm_done
  tya
  jmp file_save
asm_done:
  rts

; load NAME [ADDRESS]: copy a file to memory, to $0400 if there's no address
load_file:
  lda #5                          ; after "load "
  jsr get_name
  ldy #5
  jsr load_program
  jsr print_inline
  .byte "Loaded ", 0
  lda #<file_size
  ldx #>file_size
  jsr print_dec32
  jsr print_inline
  .byte " bytes at ", 0
  lda run_addr + 1
  jsr hex_print_byte
  lda run_addr
  jsr hex_print_byte
  jsr shell_newline
  jmp sys_exit

; run NAME [ADDRESS]: load a program and start it
; run: start the last one loaded again
run_program:
  ldy #3                          ; just "run"?
  ldx shell_buffer_used
  stz shell_buffer, x
  jsr skip_spaces
  beq @start
  lda #4                          ; after "run "
  jsr get_name
  ldy #4
  jsr load_program
  bra @start
@nothing:
  jsr print_inline
  .byte "Nothing loaded. Use: run NAME", $0D, $0A, 0
  jmp sys_exit
@start:
  lda run_addr
  ora run_addr + 1
  beq @nothing
start_program:
  ldx #$ff                        ; the program's RTS comes back to the shell
  txs
  lda #>(shell_return - 1)
  pha
  lda #<(shell_return - 1)
  pha
  lda #<run_table                 ; for asm.prg and edit.prg: see there
  ldx #>run_table
  jmp (run_addr)

; Run the program that the first word on the line names, with or without its
; ".prg": from the current folder, or else from the card's bin folder. Comes
; back only if there's none: A = the error (SD_ERR_NOT_FOUND: no such program).
run_by_name:
  ldx shell_buffer_used
  stz shell_buffer, x             ; end the line with a 0
  ldx #0
@copy:
  lda shell_buffer, x
  beq @name_end
  cmp #' '
  beq @name_end
  cmp #'.'
  beq @name_end
  cpx #8                          ; too long for a name
  bcs @none
  sta run_name, x
  inx
  bra @copy
@name_end:
  stx shell_cmd_tmp               ; where ".prg" goes
  ldy #0
@ending:                          ; if it's there, it must be ".prg"
  lda shell_buffer, x
  beq @typed
  cmp #' '
  beq @typed
  jsr to_small
  cmp @prg, y
  bne @none
  inx
  iny
  bra @ending
@typed:
  tya
  beq @add
  cpy #4
  bne @none
@add:
  ldx shell_cmd_tmp
  beq @none
  ldy #0
@add_next:
  lda @prg, y
  sta run_name, x
  beq @look
  inx
  iny
  bra @add_next

@look:
  jsr open_card
  bcs @done
  lda #<run_name
  ldx #>run_name
  jsr fat_find
  bcc @found
  cmp #SD_ERR_NOT_FOUND
  bne @done
  lda #<run_name
  ldx #>run_name
  jsr find_in_bin
  bcs @done
@found:
  stz run_addr                    ; until it's all there
  stz run_addr + 1
  stz load_given
  sec                             ; it's a .prg
  jsr load_found
  jmp start_program
@none:
  lda #SD_ERR_NOT_FOUND
@done:
  rts
@prg: .asciiz ".prg"

; help: list the commands. help NAME: how to use that command
show_help:
  ldy #4
  ldx shell_buffer_used
  stz shell_buffer, x
  jsr skip_spaces
  bne @one

  stz shell_cmd_id                ; no name: a line for each command
@line:
  jsr print_summary
  inc shell_cmd_id
  lda shell_cmd_id
  cmp built_in_count
  bcc @line
  jsr print_inline
  .byte "Type help and a command to read more, like: help save", $0D, $0A, 0
  jmp sys_exit

@one:                             ; its page: from help.txt in the bin folder
  sty help_name
  jsr end_name
  jsr use_card
  lda #<@file
  ldx #>@file
  jsr find_in_bin
  jcc print_open
  cmp #SD_ERR_NOT_FOUND
  bne @error
  jsr print_inline
  .byte "Copy help.txt to the card's bin folder first", $0D, $0A, 0
  jmp sys_exit
@error:
  jmp card_error
@file: .asciiz "help.txt"

; The next character of help.txt: A. Print it if it's in the page of the
; command at position help_name of shell_buffer. A page starts after a line with
; "=" and the name, and ends at the next "=". Out: carry set = stop.
help_char:
  cmp #$0D                        ; (a file from Windows)
  beq @done
  ldx help_match
  beq @text
  cmp #$0A                        ; in the line with "=": does the name match?
  beq @name_end
  jsr to_small
  sta shell_cmd_tmp
  lda shell_buffer, x
  beq @differs
  jsr to_small
  cmp shell_cmd_tmp
  beq @same
@differs:
  lda #1
  sta help_differs
  bra @done
@same:
  inc help_match
  bra @done
@name_end:
  sta help_start
  stz help_match
  lda shell_buffer, x             ; all of it?
  ora help_differs
  bne @done
  inc help_show
@done:
  clc
@stop:
  rts
@text:
  ldx help_start
  stz help_start
  cmp #$0A
  bne @not_end
  sta help_start
@not_end:
  cpx #0
  beq @print
  cmp #'='
  bne @print
  ldx help_show                   ; the next page starts
  cpx #1
  bcs @stop
  ldx help_name
  stx help_match
  stz help_differs
  bra @done
@print:
  ldx help_show
  beq @done
  jmp cat_print

; Print command shell_cmd_id's name and what it does, on one line.
print_summary:
  ldx shell_cmd_id
  lda built_in_cmd_offsets, x
  tax
  ldy #8                          ; the name, in 8 columns
@name:
  lda built_in_cmd, x
  beq @pad
  jsr OUTCH
  inx
  dey
  bra @name
@pad:
  lda #' '
  jsr OUTCH
  dey
  bne @pad
  lda shell_cmd_id
  asl
  tay
  lda help_summaries, y
  ldx help_summaries + 1, y
  jsr print_str
  jmp shell_newline

; Z set if the name at text_ptr is command shell_cmd_id's.
is_command:
  ldx shell_cmd_id
  lda built_in_cmd_offsets, x
  tax
  ldy #0
@next:
  lda (text_ptr), y
  jsr to_small                    ; capitals count as small letters
  cmp built_in_cmd, x
  bne @done
  inx
  iny
  cmp #0                          ; both ended: the same
  bne @next
@done:
  rts

; -------- the up and down arrows -------

; Keep the line in shell_buffer as the newest command, unless it's the same as
; the one before it.
history_add:
  ldx shell_buffer_used
  stz shell_buffer, x             ; end the line with a 0
  ldx #$FF
@compare:
  inx
  lda shell_buffer, x
  cmp history, x
  bne @new
  cmp #0
  bne @compare
  rts
@new:
  ldx #(HISTORY_LINES - 1) * 64   ; the others move up, the oldest falls off
@move:
  lda history - 1, x
  sta history + 63, x
  dex
  bne @move
@copy:                            ; (X = 0)
  lda shell_buffer, x
  sta history, x
  inx
  cpx #64
  bcc @copy
  jsr history_check
  sta history_sum
  sty history_sum + 1
  rts
.assert HISTORY_LINES <= 4, error, "history_add counts to 256"

; Forget the commands if a program has used their memory, or the computer was
; just turned on.
history_start:
  jsr history_check
  cmp history_sum
  bne @clear
  cpy history_sum + 1
  beq @done
@clear:
  ldx #HISTORY_LINES - 1
@line:
  txa                             ; X * 64
  lsr
  ror
  ror
  tay
  lda #0
  sta history, y
  dex
  bpl @line
  jsr history_check
  sta history_sum
  sty history_sum + 1
@done:
  rts

; A and Y = a check number of all the lines.
history_check:
  lda #$5A
  sta shell_cmd_tmp
  ldy #0
  tya
  tax
@next:                            ; A = A + byte, shell_cmd_tmp = that + itself
  clc
  adc history, x
  tay
  clc
  adc shell_cmd_tmp
  sta shell_cmd_tmp
  tya
  inx
.if HISTORY_LINES < 4
  cpx #HISTORY_LINES * 64
.endif
  bne @next
  ldy shell_cmd_tmp
  rts

; A = UP or DOWN: put the command before or after this one on the line. Down
; from the newest one: an empty line.
history_show:
  ldx history_at
  cmp #UP
  beq @up
  dex
  bpl @show                       ; (0: there's nothing to go down to)
  rts
@up:
  cpx #HISTORY_LINES
  bcs @done
  jsr @first                      ; is there one?
  lda history, y
  beq @done
  inx
@show:
  stx history_at
@erase:
  lda shell_buffer_used
  beq @erased
  lda #$08
  jsr OUTCH
  dec shell_buffer_used
  bra @erase
@erased:
  dex
  bmi @done
  jsr @first
  ldx #0
@char:
  lda history, y
  beq @end
  sta shell_buffer, x
  jsr OUTCH
  iny
  inx
  bra @char
@end:
  stx shell_buffer_used
@done:
  rts
@first:                           ; Y = X * 64: where line X starts
  txa
  lsr
  ror
  ror
  tay
  rts

; -------- the Tab key -------

; Complete the word being typed: a command, or a file name after a command. If
; more than one name fits, complete what they share, or else list them.
tab_complete:
  jsr tab_word                    ; which word, and what can it be?
  jcs @done
  stz tab_list
  jsr tab_names
  lda tab_count
  beq @done                       ; nothing fits

  ldx tab_used                    ; type the rest of what they share
  lda tab_used
  sec
  sbc tab_start
  tay
  cpy tab_same
  bcs @nothing_new
@type:
  cpx #63                         ; the line is full
  bcs @done
  lda tab_name, y
  sta shell_buffer, x
  jsr OUTCH
  inx
  stx shell_buffer_used
  iny
  cpy tab_same
  bcc @type
  lda tab_count
  cmp #1
  bne @done
@complete:
  lda tab_what                    ; a whole command: a space too
  bne @done
  ldx shell_buffer_used
  cpx #63
  bcs @done
  lda #' '
  sta shell_buffer, x
  inc shell_buffer_used
  jmp OUTCH
@nothing_new:
  lda tab_count
  cmp #1
  beq @complete

  jsr shell_newline               ; list them, then print the line again
  inc tab_list
  jsr tab_names
  jsr shell_newline
  lda #<shell_prompt
  ldx #>shell_prompt
  jsr print_str
  ldx #0
@again:
  cpx shell_buffer_used
  bcs @done
  lda shell_buffer, x
  jsr OUTCH
  inx
  bra @again
@done:
  rts

; Find the last word on the line: tab_start, tab_used and tab_what.
; Carry set = there's nothing to complete here.
tab_word:
  lda shell_buffer_used
  sta tab_used
  ldy #0
@command:
  cpy tab_used
  bcs @is_command                 ; no space yet: still the first word
  lda shell_buffer, y
  iny
  cmp #' '
  bne @command

  sty tab_start                   ; the first word decides what comes next
  lda #0
  sta shell_buffer - 1, y         ; end it with a 0 to compare it
  lda #<shell_buffer
  sta text_ptr
  lda #>shell_buffer
  sta text_ptr + 1
  stz shell_cmd_id
@compare:
  jsr is_command
  beq @known
  inc shell_cmd_id
  lda shell_cmd_id
  cmp built_in_count
  bcc @compare
@known:
  ldy tab_start                   ; put the space back
  lda #' '
  sta shell_buffer - 1, y
@last:                            ; the word starts after the last space
  lda shell_buffer, y
  cpy tab_used
  bcs @start
  iny
  cmp #' '
  bne @last
  sty tab_start
  bra @last
@start:
  ldx shell_cmd_id
  cpx built_in_count              ; carry set: no such command
  bcs @done
  lda tab_kinds, x
  cmp #TAB_NOTHING
  bcs @done
  sta tab_what
@done:
  rts
@is_command:
  stz tab_start
  stz tab_what                    ; TAB_COMMANDS
  clc
  rts

; Go through all the names the word can be and pass each to tab_try.
tab_names:
  stz tab_count
  lda tab_what
  bne @files

  stz shell_cmd_id
@command:
  ldx shell_cmd_id
  lda built_in_cmd_offsets, x
  clc
  adc #<built_in_cmd
  sta text_ptr
  lda #>built_in_cmd
  adc #0
  sta text_ptr + 1
  jsr tab_try
  inc shell_cmd_id
  lda shell_cmd_id
  cmp built_in_count
  bcc @command
  rts

@files:
  jsr open_card
  bcs @failed
@file:
  jsr dir_next
  bcs @end
  lda file_attr
  and #$10                        ; a folder?
  beq @is_file
  lda tab_what
  cmp #TAB_FOLDERS                ; TAB_FOLDERS or TAB_ANY
  bcc @file
  lda fat_name                    ; leave out "." and ".."
  cmp #'.'
  bne @try
  lda fat_name + 1
  beq @file
  cmp #'.'
  bne @try
  lda fat_name + 2
  beq @file
  bra @try
@is_file:
  lda tab_what
  cmp #TAB_FOLDERS
  beq @file
@try:
  lda #<fat_name
  sta text_ptr
  lda #>fat_name
  sta text_ptr + 1
  jsr tab_try
  bra @file
@end:
  cmp #SD_END
  beq @done
@failed:                          ; no card, or it can't be read: nothing fits
  stz card_ok
  stz tab_count
@done:
  rts

; Does the name at text_ptr start with the word? Then count it, or print it if
; tab_list isn't 0.
tab_try:
  ldx tab_start
  ldy #0
@compare:
  cpx tab_used
  bcs @fits
  lda (text_ptr), y
  beq @no                         ; the name is shorter
  jsr to_small
  sta shell_cmd_tmp
  lda shell_buffer, x
  jsr to_small
  cmp shell_cmd_tmp
  bne @no
  inx
  iny
  bra @compare
@no:
  rts

@fits:
  lda tab_list
  bne @print
  inc tab_count
  bne @counted
  dec tab_count                   ; 255 is as far as it counts
@counted:
  lda tab_count
  cmp #1
  bne @share
  ldy #0                          ; the first one: keep it
@copy:
  lda (text_ptr), y
  beq @copied
  sta tab_name, y
  iny
  cpy #64                         ; (the line is shorter than that)
  bcc @copy
@copied:
  sty tab_same
  rts

@share:                           ; how much is the same as in the first one?
  ldy #0
@next:
  cpy tab_same
  bcs @no
  lda (text_ptr), y
  jsr to_small
  sta shell_cmd_tmp
  lda tab_name, y
  jsr to_small
  cmp shell_cmd_tmp
  bne @differs
  iny
  bra @next
@differs:
  sty tab_same
  rts

@print:
  lda text_ptr
  ldx text_ptr + 1
  jsr print_str
  jsr print_inline
  .byte "  ", 0
  rts

; -------- helpers for the commands -------

; A = A as a small letter, if it's a capital. Keeps X and Y.
to_small:
  cmp #'A'
  bcc @done
  cmp #'Z' + 1
  bcs @done
  ora #%00100000
@done:
  rts

; Load the file whose name is at position Y of shell_buffer. An address may
; follow the name; if not, it goes to LOAD_START.
; Out: run_addr = where it is. If it can't be loaded, prints why and goes back
; to the prompt.
load_program:
  stz run_addr                    ; until it's all there
  stz run_addr + 1
  stz load_given
  lda #<LOAD_START
  sta hex_value
  lda #>LOAD_START
  sta hex_value + 1
  jsr skip_spaces                 ; the name starts here
  tya
  jsr get_name
  jsr end_name
  bcs @find                       ; no address
  jsr get_hex
  bcs @not_found                  ; that's no address
  inc load_given
@find:
  jsr use_card
  lda name_arg
  ldx name_arg + 1
  jsr fat_find
  bcs @not_open
  jsr is_prg
  bra load_found
@not_found:
  lda #SD_ERR_NOT_FOUND
@not_open:
  jmp card_error

; Load the file fat_find found: a .prg if the carry is set. It goes to
; hex_value, or where a .prg says if load_given is 0.
load_found:
  lda #0
  bcc @kind
  lda #2
@kind:
  sta load_prg
  jsr file_open
  bcc @open
@not_open:
  jmp card_error
@open:
  lda load_prg
  beq @address
  jsr file_read                   ; the first block starts with the address
  jcs @first_failed
  sec                             ; the rest is the program
  lda file_size
  sbc #2
  sta file_size
  lda file_size + 1
  sbc #0
  sta file_size + 1
  bcc @empty                      ; (a 1-byte file; 64 KB has bits above this)
  lda load_given
  bne @address
  lda io_buffer
  sta hex_value
  lda io_buffer + 1
  sta hex_value + 1
@address:
  lda hex_value
  sta load_next
  lda hex_value + 1
  sta load_next + 1

  ; Does it fit? LOAD_START <= address, address + size <= LOAD_END
  lda load_next + 1
  cmp #>LOAD_START
  bcc @no_room
  lda file_size + 2               ; 64 KB or more
  ora file_size + 3
  bne @no_room
  lda file_size
  ora file_size + 1
  beq @empty
  clc
  lda load_next
  adc file_size
  tax                             ; X (low), Y (high) = where it ends
  lda load_next + 1
  adc file_size + 1
  bcs @no_room
  tay
  cpx #<(LOAD_END + 1)            ; carry set if the end is past LOAD_END
  sbc #>(LOAD_END + 1)
  bcs @no_room

  lda load_prg
  beq @blocks
  sec                             ; the block in io_buffer, without the 2 bytes
  lda load_next
  sbc #2
  sta load_next
  bcs @first
  dec load_next + 1
@first:
  ldy #2
  jsr copy_rest
@blocks:
  jsr load_blocks
  bcs @error
  lda hex_value
  sta run_addr
  lda hex_value + 1
  sta run_addr + 1
  rts

@error:
  jmp card_error
@first_failed:
  cmp #SD_END
  bne @error
@empty:
  jsr print_inline
  .byte "That file is empty", $0D, $0A, 0
  jmp sys_exit
@no_room:
  jsr print_inline
  .byte "It doesn't fit: use memory from 0400 to 79FF", $0D, $0A, 0
  jmp sys_exit

; Copy the open file to load_next, and move load_next past it.
; Carry set = failed (A = the error).
load_blocks:
  jsr file_read                   ; the next 512 bytes or less
  bcs @end
  jsr copy_block
  bra load_blocks
@end:
  cmp #SD_END
  bne @done                       ; (carry set)
  clc
@done:
  rts

; Copy file_bytes bytes (1 to 512) from io_buffer to load_next, and move
; load_next past them.
copy_block:
  ldy #0
copy_rest:                        ; the same, but skip the first Y bytes
  lda load_next
  sta text_ptr
  lda load_next + 1
  sta text_ptr + 1
  lda file_bytes + 1
  beq @last                       ; less than 256 bytes
@page:
  lda io_buffer, y
  sta (text_ptr), y
  iny
  bne @page
  inc text_ptr + 1
  lda file_bytes + 1
  cmp #2                          ; 512: another 256
  beq @page_2
@tail:                            ; 256-511: the rest
  cpy file_bytes
  beq @copied
  lda io_buffer + 256, y
  sta (text_ptr), y
  iny
  bra @tail
@page_2:
  lda io_buffer + 256, y
  sta (text_ptr), y
  iny
  bne @page_2
  bra @copied
@last:
  cpy file_bytes
  beq @copied
  lda io_buffer, y
  sta (text_ptr), y
  iny
  bra @last
@copied:
  clc
  lda load_next
  adc file_bytes
  sta load_next
  lda load_next + 1
  adc file_bytes + 1
  sta load_next + 1
  rts

; Carry set if the name at name_arg is an assembly source's: .s or .asm.
name_is_asm:
  ldx #ending_dot_s - endings
  jsr name_ends
  bcs name_done
  ldx #ending_dot_asm - endings
  bra name_ends
; Carry set if it ends in ".prg".
is_prg:
  ldx #ending_dot_prg - endings
name_ends:                        ; X = the last letter of the ending
  lda name_arg
  sta text_ptr
  lda name_arg + 1
  sta text_ptr + 1
  ldy #$FF
@end:
  iny
  lda (text_ptr), y
  bne @end
@compare:
  dey
  bmi name_no
  lda (text_ptr), y
  jsr to_small
  cmp endings, x
  bne name_no
  dex
  cmp #'.'                        ; back at the dot (carry set): yes
  bne @compare
name_done:
  rts
name_no:
  clc
  rts
endings: .byte ".pr"
ending_dot_prg: .byte "g."
ending_dot_s:   .byte "s.as"
ending_dot_asm: .byte "m"

; name_arg = the text at position A of shell_buffer, up to the end of the line.
; Prints a message and goes back to the prompt if there's nothing there.
get_name:
  ldx shell_buffer_used
  stz shell_buffer, x             ; end the line with a 0
  cmp shell_buffer_used
  bcs @missing
  adc #<shell_buffer              ; (carry clear)
  sta name_arg
  lda #>shell_buffer
  adc #0
  sta name_arg + 1
  rts
@missing:
  jsr print_inline
  .byte "Name missing", $0D, $0A, 0
  jmp sys_exit

; Y = the position of the next character that isn't a space.
; A = that character: 0 (and Z set) at the end of the line.
skip_spaces:
  lda shell_buffer, y
  cmp #' '
  bne @done
  iny
  bra skip_spaces
@done:
  cmp #0
  rts

; End the text before position X of shell_buffer with a 0, without the spaces
; at its end. X = where it ends now.
trim_end:
  stz shell_buffer, x
  lda shell_buffer - 1, x
  cmp #' '
  bne @done
  dex
  bra trim_end
@done:
  rts

; End the name that starts at position Y with a 0, and move Y on to what comes
; after it. Carry set = nothing comes after it.
end_name:
  lda shell_buffer, y
  beq @nothing
  iny
  cmp #' '
  bne end_name
  lda #0
  sta shell_buffer - 1, y
  jsr skip_spaces
  beq @nothing
  clc
  rts
@nothing:
  sec
  rts

; hex_value = the hex number at position Y of shell_buffer; Y moves past it.
; Carry set = there's no number there, or it has more than 4 digits.
get_hex:
  stz hex_value
  stz hex_value + 1
  stz hex_digits
  jsr skip_spaces
@digit:
  lda shell_buffer, y
  beq @end
  cmp #' '
  beq @end
  sec
  sbc #'0'                        ; "0"-"9" → 0-9
  bcc @bad
  cmp #10
  bcc @got_digit
  adc #'0' - 1                    ; back to the character (carry set)
  and #%11011111                  ; "a" → "A"
  sec
  sbc #'A' - 10                   ; "A"-"F" → 10-15
  cmp #10
  bcc @bad
  cmp #16
  bcs @bad
@got_digit:
  ldx #4                          ; hex_value = hex_value * 16 + digit
@shift:
  asl hex_value
  rol hex_value + 1
  dex
  bne @shift
  ora hex_value
  sta hex_value
  iny
  inc hex_digits
  bra @digit
@end:
  lda hex_digits                  ; 1 to 4 digits?
  beq @bad
  cmp #5                          ; carry set if 5 or more
  rts
@bad:
  sec
  rts

; Get the card ready if it isn't, and open the current folder from its start.
; If the card can't be used, prints why and goes back to the prompt.
use_card:
  jsr open_card
  bcs @error
  rts
@error:
  jmp card_error

; The same, but without a message: carry set = it can't be used (A = error).
open_card:
  lda card_ok
  bne @ready
  jsr sd_init
  bcs @error
  jsr fat_mount
  bcs @error
  stz cwd
  stz cwd + 1
  inc card_ok
@ready:
  lda cwd
  ldx cwd + 1
  jmp dir_open                    ; (leaves the carry clear)
@error:
  rts

; Print what error A of the SD card means and go back to the prompt.
card_error:
  jsr card_text
  jsr print_str
  jsr shell_newline
  jmp sys_exit

; A/X = the text for error A.
card_text:
  cmp #SD_ERR_NOT_FAT16 + 1       ; the card itself: start it again next time
  bcs @message
  stz card_ok
@message:
  asl                             ; 2 bytes per message
  tay
  lda card_messages, y
  ldx card_messages + 1, y
  rts

.segment "RODATA"
card_messages:                    ; by error number: see SD.s
  .word @m0, @m1, @m2, @m3, @m4, @m5, @m6, @m7, @m8, @m9, @m10, @m11, @m12, @m13, @m14, @m15, @m16
@m0:  .asciiz "Nothing more to read"
@m1:  .asciiz "No SD card"
@m2:  .asciiz "Can't read the card"
@m3:  .asciiz "Can't write to the card"
@m4:  .asciiz "The card isn't FAT16"
@m5:  .asciiz "No such file or folder"
@m6:  .asciiz "That's a folder"
@m7:  .asciiz "The card's file table is damaged"
@m8:  .asciiz "That name is already there"
@m9:  .asciiz "The card or the top folder is full"
@m10: .asciiz "Names are up to 8 letters, a dot and 3 more"
@m11: .asciiz "That file is read-only"
@m12: .asciiz "It's already there, with that name"
@m13: .asciiz "A folder can't go into itself"
@m14: .asciiz "Only an empty folder, and not the one you are in"
@m15: .asciiz "That's a file: use rm"
@m16: .asciiz "The file's folder isn't on this card. Put the first card back and try again"

; What "help" prints, in the order of built_in_cmd. Add a line here for every
; new command, and its page to ../programs/help.txt.
help_summaries:
  .word @s0, @s1, @s2, @s3, @s4, @s5, @s6, @s7, @s8, @s9, @s10, @s11, @s12, @s13, @s14, @s15, @s16, @s17
@s0:  .asciiz "Print text"
@s1:  .asciiz "List the files in this folder"
@s2:  .asciiz "Go to another folder"
@s3:  .asciiz "Make a folder"
@s4:  .asciiz "Make an empty file"
@s5:  .asciiz "Delete a file"
@s6:  .asciiz "Save memory to a file"
@s7:  .asciiz "Start the monitor, to see and change memory"
@s8:  .asciiz "Load a file into memory"
@s9:  .asciiz "Load a program and start it"
@s10: .asciiz "Show how to use a command"
@s11: .asciiz "Print a text file"
@s12: .asciiz "Write or change a text file"
@s13: .asciiz "Assemble a program"
@s14: .asciiz "Move or rename a file or folder"
@s15: .asciiz "Copy a file"
@s16: .asciiz "Delete an empty folder"
@s17: .asciiz "Start BASIC, or load a BASIC program"

; The ROM's routines for programs, at addresses that stay the same when the ROM
; changes, so that a .prg goes on working. asm and generated/rom_defs.s give
; programs these addresses. Never change the order or take one out: add new
; ones at the end (there's room for 30).
.segment "JUMPS"
.macro JUMP name
.ident(.concat("rom_", .string(name))):
  jmp name
.endmacro
  JUMP OUTCH         ; $FFA0
  JUMP ECHO          ; $FFA3
  JUMP PRBYTE        ; $FFA6
  JUMP PRHEX         ; $FFA9
  JUMP print_str     ; $FFAC
  JUMP print_inline  ; $FFAF
  JUMP shell_newline ; $FFB2
  JUMP get_char      ; $FFB5
  JUMP keyboard      ; $FFB8
  JUMP shell_return  ; $FFBB
  JUMP GETLINE       ; $FFBE
  rts                ; $FFC1: was speaker_beep. Older programs that call it just come back
  .res 2, $EA
  JUMP acia_delay    ; $FFC4
  JUMP irq           ; $FFC7
  JUMP RESET         ; $FFCA
  JUMP basic_file    ; $FFCD (BASIC looks for its JMP: basic/min_mon.s)
.assert * <= $FFFA, error, "too many jumps"

.segment "RODATA"
; The names a source file can use without defining them.
.macro ROM_NAME name
  .byte .strlen(.string(name)), .string(name)
  .word name
.endmacro
.macro ROM_ROUTINE name           ; the same, but its jump's address
  .byte .strlen(.string(name)), .string(name)
  .word .ident(.concat("rom_", .string(name)))
.endmacro
asm_names:
  ROM_ROUTINE OUTCH
  ROM_ROUTINE ECHO
  ROM_ROUTINE PRBYTE
  ROM_ROUTINE PRHEX
  ROM_ROUTINE print_str
  ROM_ROUTINE print_inline
  ROM_ROUTINE shell_newline
  ROM_ROUTINE get_char
  ROM_ROUTINE keyboard
  ROM_NAME HAS_KEY_DATA
  ROM_ROUTINE shell_return
  ROM_ROUTINE GETLINE
  ROM_ROUTINE acia_delay
  ROM_ROUTINE irq
  ROM_NAME irq_vector
  ROM_NAME IN
  ROM_NAME VDP_BASE
  ROM_NAME ACIA_DATA
  ROM_NAME ACIA_STATUS
  ROM_NAME ACIA_COMMAND
  ROM_NAME ACIA_CONTROL
  ROM_NAME VIA_PORTA
  ROM_NAME VIA_PORTA_2
  ROM_NAME VIA_PORTB
  ROM_NAME VIA_DDRA
  ROM_NAME VIA_DDRB
  ROM_NAME VIA_T1C_L
  ROM_NAME VIA_T1C_H
  ROM_NAME VIA_T1L_L
  ROM_NAME VIA_T1L_H
  ROM_NAME VIA_T2C_L
  ROM_NAME VIA_T2C_H
  ROM_NAME VIA_SR
  ROM_NAME VIA_ACR
  ROM_NAME VIA_PCR
  ROM_NAME VIA_IFR
  ROM_NAME VIA_IER
  .byte 0
