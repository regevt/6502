.setcpu "65C02"

.import OUTCH
.import sd_init, sd_read_single_block, sd_write_single_block
.import io_buffer, io_block_id, sd_is_sdhc
.import fat_mount, fat_fat_block, fat_root_block, fat_data_block, fat_spc
.import dir_open_root, dir_open_entry, dir_next, fat_find
.import file_open, file_read, dir_open
.import fat_name, file_attr, file_cluster, file_size
.import print_inline, print_str, print_dec32, print_io_text, print_io_buffer
.import hex_print_byte, shell_newline
.importzp SD_END, SD_ERR_NOT_FOUND, SD_ERR_WRITE
.import get_char, check_char
.importzp HAS_KEY_DATA


.code
  jmp reset

.segment "BSS"
shell_cmd_id: .res 1
shell_cmd_tmp: .res 1
shell_buffer_used: .res 1
shell_buffer: .res 64
cwd: .res 2                 ; first cluster of the current folder

.code


reset:
    jsr print_inline
    .byte "sd_init: ", 0
    jsr sd_init
    bcc @card_ready
    jmp failed
@card_ready:
    lda sd_is_sdhc
    beq @sdsc
    jsr print_inline
    .byte "SDHC card ready", $0D, $0A, 0
    jsr shell_newline
    bra @shell
@sdsc:
    jsr print_inline
    .byte "SDSC card ready", $0D, $0A, 0


@shell:
    jsr fat_mount
    bcc @mounted
    jmp failed
@mounted:
    stz cwd
    stz cwd + 1

shell_next_command:
  lda #0
  sta shell_buffer_used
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
  cmp #08
  bne  @not_backspace
  ldx shell_buffer_used
  dex
  stx shell_buffer_used
  jmp @shell_next_char_skip
@not_backspace:
  ldx shell_buffer_used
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
  ; Print not found message
  ldx #0
@shell_not_found_char:
  lda shell_not_found, X
  beq @shell_not_found_done
  jsr OUTCH
  inx
  jmp @shell_not_found_char
@shell_not_found_done:
  jsr shell_newline
  jmp shell_next_command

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
built_in_count: .byte 3
built_in_cmd_offsets:
.byte 0
.byte 5
.byte 8

built_in_cmd:
.asciiz "echo"
.asciiz "ls"
.asciiz "cd"
; .asciiz "MKDIR"
; .asciiz "CAT"
; .asciiz "LOAD"
; .asciiz "RUN"
; .asciiz "MEM" ; inspect memory

built_in_main:
.word shell_echo_main
.word shell_ls_main
.word change_directory

; -------- commands -------

shell_echo_main:
  ldx #5
  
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
    lda cwd
    ldx cwd + 1
    jsr dir_open            ; from its start, every time
    jmp list_folder

list_folder:
    jsr dir_next
    bcs @end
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
    bne @error
    clc
@error:
  jsr shell_newline
  lda #0
  jmp sys_exit


change_directory:
    ldx shell_buffer_used
    stz shell_buffer, x     ; end the name with a 0
    cpx #4                  ; "cd" with no name: back to the top
    bcc @top
    lda cwd
    ldx cwd + 1
    jsr dir_open            ; look in the current folder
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

failed:
    pha
    jsr print_inline
    .byte $0D, $0A, "FAILED, error ", 0
    pla
    jsr hex_print_byte
    jmp shell_newline