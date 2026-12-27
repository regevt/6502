.setcpu "65C02"
;==============================================================================
;  sd_test -- tries every routine of the SD card library (../boot/hardware/SD.s)
;==============================================================================
;
;  Each step prints what it tests and what it got. The first step that fails
;  prints "FAILED, error n" (n is one of the SD_... results listed in SD.s)
;  and the program returns to the monitor.
;
;  The names it looks for are at the bottom, under "Names to look for":
;  change them to try other files on your card.
;
;  WRITE_TEST = 1 also tries the routines that write. Step 10 reads the last
;  block of the root folder, writes it back unchanged and reads it again.
;  Step 11 makes, saves and deletes the file SDTEST.TMP in the top folder,
;  and step 12 makes the folder SDTEST, which stays on the card.

.ifndef WRITE_TEST
WRITE_TEST = 0
.endif

.import OUTCH
.import sd_init, sd_read_single_block, sd_write_single_block
.import io_buffer, io_block_id, sd_is_sdhc
.import fat_mount, fat_fat_block, fat_root_block, fat_data_block, fat_spc
.import dir_open_root, dir_open_entry, dir_next, fat_find
.import file_open, file_read
.import dir_make, file_create, file_save, file_delete, save_from, save_len
.import fat_name, file_attr, file_cluster, file_size
.import print_inline, print_str, print_dec32, print_io_text, print_io_buffer
.import hex_print_byte, shell_newline
.importzp SD_END, SD_ERR_NOT_FOUND, SD_ERR_WRITE, SD_ERR_EXISTS

.segment "BSS"
number: .res 4                    ; a number for print_dec32

.segment "CODE"

main:
  jsr print_inline
  .byte "SD card library test", $0D, $0A, $0D, $0A, 0

  ;----------------------------------------------------------------------------
  ; 1. sd_init: wake the card.
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "1. sd_init: ", 0
  jsr sd_init
  bcc @card_ready
  jmp failed
@card_ready:
  lda sd_is_sdhc
  beq @sdsc
  jsr print_inline
  .byte "SDHC card ready", $0D, $0A, 0
  bra @step2
@sdsc:
  jsr print_inline
  .byte "SDSC card ready", $0D, $0A, 0

  ;----------------------------------------------------------------------------
  ; 2. sd_read_single_block: block 0 ends with the signature $55 $AA.
  ;----------------------------------------------------------------------------
@step2:
;   jsr print_inline
;   .byte "2. sd_read_single_block 0: it ends with ", 0
;   stz io_block_id
;   stz io_block_id + 1
;   stz io_block_id + 2
;   stz io_block_id + 3
;   jsr sd_read_single_block
;   bcc @block_read
;   jmp failed
; @block_read:
;   lda io_buffer + $1FE
;   jsr hex_print_byte
;   lda #' '
;   jsr OUTCH
;   lda io_buffer + $1FF
;   jsr hex_print_byte
;   jsr shell_newline

  ;----------------------------------------------------------------------------
  ; 3. print_io_buffer: a hex dump of block 0 (32 lines).
  ;----------------------------------------------------------------------------
  ; jsr print_inline
  ; .byte "3. print_io_buffer:", $0D, $0A, 0
  ; jsr print_io_buffer

  ;----------------------------------------------------------------------------
  ; 4. fat_mount: find the FAT16 file system and show where its parts are.
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "4. fat_mount: FAT 1 at block ", 0
  jsr fat_mount
  bcc @mounted
  jmp failed
@mounted:
  lda #<fat_fat_block
  ldx #>fat_fat_block
  jsr print_dec32
  jsr print_inline
  .byte ", root folder at ", 0
  lda #<fat_root_block
  ldx #>fat_root_block
  jsr print_dec32
  jsr print_inline
  .byte ", data at ", 0
  lda #<fat_data_block
  ldx #>fat_data_block
  jsr print_dec32
  jsr print_inline
  .byte ", ", 0
  lda fat_spc                     ; a 1-byte number: make it 4 bytes
  sta number
  stz number + 1
  stz number + 2
  stz number + 3
  lda #<number
  ldx #>number
  jsr print_dec32
  jsr print_inline
  .byte " blocks per cluster", $0D, $0A, 0

  ;----------------------------------------------------------------------------
  ; 5. dir_open_root + dir_next: list the top folder.
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "5. the top folder:", $0D, $0A, 0
  jsr dir_open_root
  jsr list_folder
  bcc @listed
  jmp failed
@listed:

  ;----------------------------------------------------------------------------
  ; 6. fat_find + file_open + file_read + print_io_text: a file with an 8.3
  ;    name. 7: the same with another file.
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "6. print ", 0
  lda #<short_file
  ldx #>short_file
  jsr print_file
  bcc @printed_short
  jmp failed
@printed_short:

  jsr print_inline
  .byte "7. print ", 0
  lda #<second_file
  ldx #>second_file
  jsr print_file
  bcc @printed_second
  jmp failed
@printed_second:

  ;----------------------------------------------------------------------------
  ; 8. fat_find of a name that isn't there: carry set, A = SD_ERR_NOT_FOUND.
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "8. fat_find ", 0
  lda #<missing_file
  ldx #>missing_file
  jsr print_str
  jsr print_inline
  .byte ": ", 0
  lda #<missing_file
  ldx #>missing_file
  jsr fat_find
  bcs @not_found
  jsr print_inline
  .byte "found it, but it isn't on the card", 0
  lda #SD_ERR_NOT_FOUND
  jmp failed
@not_found:
  cmp #SD_ERR_NOT_FOUND
  beq @really_not_found
  jmp failed                      ; another error
@really_not_found:
  jsr print_inline
  .byte "not found, as it should be", $0D, $0A, 0

  ;----------------------------------------------------------------------------
  ; 9. dir_open_entry: go into a folder, list it, and come back with "..".
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "9. the folder ", 0
  lda #<folder_name
  ldx #>folder_name
  jsr print_str
  jsr print_inline
  .byte ":", $0D, $0A, 0
  lda #<folder_name
  ldx #>folder_name
  jsr fat_find
  bcc @folder_found
  jmp failed
@folder_found:
  jsr dir_open_entry              ; into the folder
  jsr list_folder
  bcc @folder_listed
  jmp failed
@folder_listed:
  lda #<up_name                   ; ".." is the folder above
  ldx #>up_name
  jsr fat_find
  bcc @up_found
  jmp failed
@up_found:
  jsr dir_open_entry              ; back up
  jsr print_inline
  .byte "   back with ..: ", 0
  lda #<short_file                ; the top folder's file is there again
  ldx #>short_file
  jsr fat_find
  bcc @back_home
  jmp failed
@back_home:
  lda #<fat_name
  ldx #>fat_name
  jsr print_str
  jsr print_inline
  .byte " is there again", $0D, $0A, 0

  ;----------------------------------------------------------------------------
  ; 10. sd_write_single_block (only with WRITE_TEST = 1).
  ;----------------------------------------------------------------------------
  jsr print_inline
  .byte "10. sd_write_single_block: ", 0
.if WRITE_TEST
  jsr write_test
  bcc @written
  jmp failed
@written:
  jsr write_files                 ; steps 11 and 12
  bcc @files_written
  jmp failed
@files_written:
.else
  jsr print_inline
  .byte "skipped (set WRITE_TEST = 1)", 0
.endif

  jsr print_inline
  .byte $0D, $0A, $0D, $0A, "All tests passed", $0D, $0A, 0
  rts


;------------------------------------------------------------------------------
; failed: print the error in A and go back to the monitor. JMP here from
; main only, so the RTS returns to the monitor.
;------------------------------------------------------------------------------
failed:
  pha
  jsr print_inline
  .byte $0D, $0A, "FAILED, error ", 0
  pla
  jsr hex_print_byte
  jmp shell_newline


;------------------------------------------------------------------------------
; list_folder: print every entry of the open folder: its name, then its size
; or <folder>.
; Out: carry clear = listed; carry set = failed (A = the error).
;------------------------------------------------------------------------------
list_folder:
  jsr dir_next
  bcs @end
  jsr print_inline
  .byte "   ", 0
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
  cmp #SD_END                     ; the end of the folder isn't an error
  bne @error
  clc
@error:
  rts


;------------------------------------------------------------------------------
; print_file: find a file by name (A/X) in the open folder and print it.
; Out: carry clear = printed; carry set = failed (A = the error).
;------------------------------------------------------------------------------
print_file:
  pha                             ; print the name we're looking for
  phx
  jsr print_str
  jsr print_inline
  .byte ":", $0D, $0A, 0
  plx
  pla
  jsr fat_find
  bcs @error
  jsr file_open
  bcs @error

  jsr print_inline
  .byte "   (", 0
  lda #<file_size
  ldx #>file_size
  jsr print_dec32
  jsr print_inline
  .byte " bytes, first cluster ", 0
  lda file_cluster + 1
  jsr hex_print_byte
  lda file_cluster
  jsr hex_print_byte
  jsr print_inline
  .byte ")", $0D, $0A, 0

@block:
  jsr file_read                   ; the next block → io_buffer
  bcs @end
  jsr print_io_text               ; print the file's part of it
  bra @block
@end:
  cmp #SD_END                     ; the whole file was read
  bne @error
  jsr shell_newline
  clc
@error:
  rts


.if WRITE_TEST
;------------------------------------------------------------------------------
; write_test: read the root folder's last block (the block just before the
; data area), write it back unchanged, read it again and compare.
; Out: carry clear = the same; carry set = failed (A = the error).
;------------------------------------------------------------------------------
write_test:
  sec                             ; io_block_id = fat_data_block - 1
  lda fat_data_block
  sbc #1
  sta io_block_id
  lda fat_data_block + 1
  sbc #0
  sta io_block_id + 1
  lda fat_data_block + 2
  sbc #0
  sta io_block_id + 2
  lda fat_data_block + 3
  sbc #0
  sta io_block_id + 3

  jsr sd_read_single_block
  bcs @error
  ldy #0                          ; keep a copy of it
@copy:
  lda io_buffer,y
  sta saved_block,y
  lda io_buffer + 256,y
  sta saved_block + 256,y
  iny
  bne @copy

  jsr sd_write_single_block       ; write it back
  bcs @error

  ldy #0                          ; spoil io_buffer, then read the block again
  lda #$5A
@spoil:
  sta io_buffer,y
  sta io_buffer + 256,y
  iny
  bne @spoil
  jsr sd_read_single_block
  bcs @error

  ldy #0                          ; compare it with the copy
@compare:
  lda io_buffer,y
  cmp saved_block,y
  bne @different
  lda io_buffer + 256,y
  cmp saved_block + 256,y
  bne @different
  iny
  bne @compare
  jsr print_inline
  .byte "written and read back the same", 0
  clc
  rts
@different:
  lda #SD_ERR_WRITE
  sec
@error:
  rts

;------------------------------------------------------------------------------
; write_files: make, fill and delete a file, then make a folder.
; Out: carry clear = worked; carry set = failed (A = the error).
;------------------------------------------------------------------------------
write_files:
  ; 11. file_create, file_save, file_delete: an empty file, filled with this
  ;     program's first 1000 bytes, its size printed, deleted.
  jsr print_inline
  .byte $0D, $0A, "11. file_create, ", 0
  jsr dir_open_root
  lda #<temp_file
  ldx #>temp_file
  jsr file_create
  bcc @made
  rts
@made:
  jsr print_inline
  .byte "file_save, ", 0
  lda #<main
  sta save_from
  lda #>main
  sta save_from + 1
  lda #<1000
  sta save_len
  lda #>1000
  sta save_len + 1
  lda #<temp_file
  ldx #>temp_file
  jsr file_save
  bcs @error
  lda #<temp_file                 ; is it there, with that size?
  ldx #>temp_file
  jsr fat_find
  bcs @error
  lda #<file_size
  ldx #>file_size
  jsr print_dec32
  jsr print_inline
  .byte " bytes, file_delete: ", 0
  jsr file_delete
  bcs @error
  jsr print_inline
  .byte "done", $0D, $0A, "12. dir_make: ", 0

  ; 12. dir_make: a folder. It's there already the second time.
  lda #<temp_folder
  ldx #>temp_folder
  jsr dir_make
  bcc @folder_made
  cmp #SD_ERR_EXISTS
  bne @bad
@folder_made:
  jsr print_inline
  .byte "the folder is there", 0
  clc
  rts
@bad:
  sec
@error:
  rts

.segment "BSS"
saved_block: .res 512
.segment "CODE"
.endif


.segment "RODATA"
;------------------------------------------------------------------------------
; Names to look for (capitals and small letters count the same)
;------------------------------------------------------------------------------
short_file:   .asciiz "waz.txt"
second_file:  .asciiz "readme.md"
missing_file: .asciiz "nothere.txt"
folder_name:  .asciiz "test"
up_name:      .asciiz ".."
.if WRITE_TEST
temp_file:    .asciiz "sdtest.tmp"
temp_folder:  .asciiz "sdtest"
.endif
