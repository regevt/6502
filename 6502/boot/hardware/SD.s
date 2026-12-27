.setcpu "65C02"
;==============================================================================
;  SD.s -- SD card and FAT16 library
;==============================================================================
;
;  Reads and writes an SD card on VIA port A: single blocks, and the files and
;  folders of a FAT16 card. Assembled on its own into hardware.lib
;  (programs/Makefile): a program gets this library by importing its names.
;
;  A program that prints a file:
;
;      jsr sd_init             ; wake the card
;      bcs failed
;      jsr fat_mount           ; find the FAT16 file system on it
;      bcs failed
;      jsr dir_open_root       ; look in the top folder
;      lda #<name
;      ldx #>name
;      jsr fat_find            ; find the file by name
;      bcs failed
;      jsr file_open           ; open it
;      bcs failed
;  next:
;      jsr file_read           ; next block of the file → io_buffer
;      bcs done                ; carry set: no more
;      jsr print_io_text       ; print it
;      bra next
;  name: .asciiz "waz.txt"
;
;  A program that saves $5000-$50FF to a file (after sd_init, fat_mount and
;  dir_open_root, as above):
;
;      stz save_from           ; from $5000
;      lda #$50
;      sta save_from + 1
;      stz save_len            ; 256 = $0100 bytes
;      lda #$01
;      sta save_len + 1
;      lda #<name
;      ldx #>name
;      jsr file_save
;      bcs failed
;
;------------------------------------------------------------------------------
;  How every routine reports back
;------------------------------------------------------------------------------
;
;  Carry clear: it worked.
;  Carry set:   it didn't, and A says why:
;
;      SD_END             0   no more: end of the folder or of the file
;      SD_ERR_NO_CARD     1   the card didn't answer (no card, or bad wiring)
;      SD_ERR_READ        2   reading a block failed
;      SD_ERR_WRITE       3   writing a block failed
;      SD_ERR_NOT_FAT16   4   the card isn't formatted FAT16
;      SD_ERR_NOT_FOUND   5   fat_find: no file or folder with that name
;      SD_ERR_FOLDER      6   file_open: that's a folder (use dir_open_entry)
;      SD_ERR_BAD_CLUSTER 7   the FAT points somewhere impossible
;      SD_ERR_EXISTS      8   there's a file or folder with that name already
;      SD_ERR_FULL        9   the card is full, or the top folder is
;      SD_ERR_BAD_NAME    10  a new name must be 8.3: "NAME.EXT"
;      SD_ERR_READ_ONLY   11  the file is marked read-only
;      SD_ERR_SAME        12  fat_move: it's there already, with that name
;      SD_ERR_INSIDE      13  fat_move: a folder can't go into itself
;      SD_ERR_NOT_EMPTY   14  dir_delete: there's something in that folder
;      SD_ERR_NOT_FOLDER  15  dir_delete: that's a file (use file_delete)
;
;  All routines change A, X and Y unless their notes say otherwise.
;
;------------------------------------------------------------------------------
;  Routines
;------------------------------------------------------------------------------
;
;  The card, block by block (a block is 512 bytes):
;    sd_init                 via_setup + sd_reset
;    via_setup               set the SD pins on VIA port A
;    sd_reset                wake the card and put it in SPI mode
;    sd_read_single_block    read block io_block_id into io_buffer
;    sd_write_single_block   write io_buffer to block io_block_id
;
;  FAT16 files and folders:
;    fat_mount               find the file system (call once, after sd_init)
;    dir_open_root           start reading the top folder
;    dir_open                start reading a folder: A/X = its first cluster
;    dir_open_entry          start reading the folder dir_next/fat_find found
;    dir_next                the next file or folder in it → the entry below
;    fat_find                find a name in the open folder: A/X = the name
;    file_open               open the file dir_next/fat_find found
;    file_read               read its next block into io_buffer
;
;  Changing them (in the open folder; new names are 8.3, stored in capitals):
;    dir_make                make a folder: A/X = its name
;    file_create             make an empty file: A/X = its name
;    name_check              can a new file have this name? A/X = the name
;    file_save               save memory to a file: A/X = its name,
;                            save_from = the address, save_len = the bytes
;    file_save_prg           the same, as a .prg file: the address goes in
;                            front of the data, 2 bytes, low byte first
;    file_delete             delete the file dir_next/fat_find found
;    fat_move                move and/or rename the file or folder
;                            dir_next/fat_find found: move_folder = the folder
;                            it goes to, A/X = its new name (X = 0: the same)
;    fat_copy                copy the file dir_next/fat_find found: move_folder
;                            and A/X as for fat_move
;    dir_delete              delete the empty folder dir_next/fat_find found
;
;  Printing io_buffer (with the routines of ../utils/console.s):
;    print_io_text           print the file_bytes bytes of io_buffer as text
;    print_io_buffer         hex dump of all 512 bytes of io_buffer
;
;  For printing anything else (strings, numbers in decimal or hex), import
;  the routines of ../utils/console.s.
;
;------------------------------------------------------------------------------
;  What the routines leave for you
;------------------------------------------------------------------------------
;
;  io_buffer      512 bytes   the block just read (or to write)
;  io_block_id    4 bytes     the block number, low byte first
;  sd_is_sdhc     1 byte      not 0: SDHC/SDXC card; 0: old SDSC card
;
;  After fat_mount, where the parts of the card are (4-byte block numbers):
;  fat_fat_block   first block of FAT 1
;  fat_root_block  first block of the root folder
;  fat_data_block  first block of the data area (cluster 2)
;  fat_spc         1 byte: blocks per cluster
;
;  After dir_next or fat_find, the entry it found:
;  fat_name       13 bytes    its name, zero-ended: "NAME.EXT". A long name
;                             made on a PC isn't used: its short form is
;                             ("LONGNA~1.TXT")
;  dir_entry      32 bytes    the whole directory entry (table below)
;  file_attr      1 byte      its attributes (dir_entry + 11)
;  file_cluster   2 bytes     its first cluster (dir_entry + 26)
;  file_size      4 bytes     its size in bytes, low byte first (dir_entry + 28)
;
;  After file_read:
;  file_bytes     2 bytes     how many bytes of io_buffer belong to the file:
;                             512, or less in the file's last block
;
;  The file and folder routines keep the last block they read in io_buffer and don't read
;  it again if they need it next, so don't change io_buffer between calls to
;  them (change a copy instead).
;
;==============================================================================
;  FAT16 reference
;==============================================================================
;
;  The card, from block 0:
;
;    [boot sector][reserved][FAT 1][FAT 2][root folder][data: clusters 2, 3...]
;
;  Some cards start with a partition table (MBR) in block 0 instead; the
;  boot sector is then at the first partition's start (fat_mount checks).
;
;  Boot sector (the numbers fat_mount reads):
;  Offset  Size  Meaning
;  $0B     2     Bytes per block: must be 512
;  $0D     1     Blocks per cluster (1, 2, 4 ... 128)
;  $0E     2     Reserved blocks, from the boot sector to FAT 1
;  $10     1     Number of FATs (usually 2)
;  $11     2     Number of entries in the root folder (usually 512)
;  $16     2     Blocks per FAT (0 on FAT32)
;  $36     8     "FAT12   " or "FAT16   " (a label only)
;  $1FE    2     $55 $AA: the boot sector's signature
;
;  Where things are (all in blocks):
;    FAT 1        = partition start + reserved
;    root folder  = FAT 1 + number of FATs * blocks per FAT
;    data         = root folder + root entries * 32 / 512
;    cluster N    = data + (N - 2) * blocks per cluster
;
;  The FAT: 2 bytes per cluster, low byte first, 256 to a block.
;    The entry for cluster N is in block  FAT 1 + N / 256,
;                               at byte   (N mod 256) * 2.
;    It holds the file's next cluster, or $FFF8-$FFFF on its last one.
;
;  A folder is a list of 32-byte entries, 16 to a block:
;
;  Directory entry (file metadata)
;  Offset  Size  Meaning
;  0-7     8     Name, padded with spaces
;  8-10    3     Extension (TXT); there's no dot stored
;  11      1     Attributes (below)
;  12      1     Windows/Linux: bit 3 = name in lower case, bit 4 = extension
;  13      1     Creation time, extra hundredths of a second (0-199, in 10 ms steps)
;  14-15   2     Creation time
;  16-17   2     Creation date
;  18-19   2     Last access date (date only, no time)
;  20-21   2     High 16 bits of the first cluster: always 0 on FAT16, used only by FAT32
;  22-23   2     Last modified time
;  24-25   2     Last modified date
;  26-27   2     First cluster, where the file's data starts
;  28-31   4     File size in bytes
;
;  Byte 0 of the name: $00 = end of the folder; $E5 = deleted entry.
;
;  Attributes
;  Value  Meaning
;  $01    Read-only
;  $02    Hidden
;  $04    System
;  $08    Volume label (the card's name, not a file)
;  $0F    Long file name piece (the exact value, not a bit)
;  $10    Folder
;  $20    Archive ("changed since the last backup")
;
;  Long names: stored in pieces of 13 characters, in entries with attribute
;  $0F just before the file's normal (8.3) entry, last piece first.
;  Long-name piece
;  Offset  Size  Meaning
;  0       1     Piece number 1, 2, 3...; $40 added on the last piece
;  1-10    10    Characters 1-5   (2 bytes each, second byte 0 for plain letters)
;  11      1     $0F
;  13      1     Checksum of the short name
;  14-25   12    Characters 6-11
;  28-31   4     Characters 12-13
;  The name ends with $0000, then $FFFF fills the rest of the piece.
;
;==============================================================================

.macpack longbranch               ; jeq, jne...: branches that reach any distance
.import VIA_DDRA, VIA_PORTA_2     ; (not VIA_PORTA: hardware/ps2.s says why)
.import print_text, text_len, print_hex_dump   ; ../utils/console.s

; The card, block by block
.export sd_init, via_setup, sd_reset
.export sd_read_single_block, sd_write_single_block
.export io_buffer, io_block_id, sd_is_sdhc

; FAT16 files and folders
.export fat_mount, fat_fat_block, fat_root_block, fat_data_block, fat_spc
.export dir_open_root, dir_open, dir_open_entry, dir_next, fat_find
.export file_open, file_read
.export fat_name, dir_entry
.export file_attr, file_cluster, file_size, file_bytes
.export name_check
.export dir_make, file_create, file_delete, file_save, file_save_prg, save_from, save_len
.export fat_move, fat_copy, dir_delete, move_folder

; Printing io_buffer
.export print_io_text, print_io_buffer

; Results (see the table at the top)
.exportzp SD_END, SD_ERR_NO_CARD, SD_ERR_READ, SD_ERR_WRITE
.exportzp SD_ERR_NOT_FAT16, SD_ERR_NOT_FOUND, SD_ERR_FOLDER, SD_ERR_BAD_CLUSTER
.exportzp SD_ERR_EXISTS, SD_ERR_FULL, SD_ERR_BAD_NAME, SD_ERR_READ_ONLY
.exportzp SD_ERR_SAME, SD_ERR_INSIDE, SD_ERR_NOT_EMPTY, SD_ERR_NOT_FOLDER

SD_END             = 0
SD_ERR_NO_CARD     = 1
SD_ERR_READ        = 2
SD_ERR_WRITE       = 3
SD_ERR_NOT_FAT16   = 4
SD_ERR_NOT_FOUND   = 5
SD_ERR_FOLDER      = 6
SD_ERR_BAD_CLUSTER = 7
SD_ERR_EXISTS      = 8
SD_ERR_FULL        = 9
SD_ERR_BAD_NAME    = 10
SD_ERR_READ_ONLY   = 11
SD_ERR_SAME        = 12
SD_ERR_INSIDE      = 13
SD_ERR_NOT_EMPTY   = 14
SD_ERR_NOT_FOLDER  = 15

; The date of new files and folders, as there's no clock: 1 January 2026.
; (year - 1980) * 512 + month * 32 + day
NEW_DATE = (2026 - 1980) * 512 + 1 * 32 + 1

; The SD card's pins on VIA port A
SD_CLK  = %00000100     ; PA2  clock, from us
SD_CS   = %00001000     ; PA3  chip select, from us: low = card listens
SD_MISO = %00010000     ; PA4  data from the card
SD_MOSI = %00100000     ; PA5  data to the card


;------------------------------------------------------------------------------
;  Variables
;------------------------------------------------------------------------------

.segment "ZEROPAGE"
sd_ptr:       .res 2    ; inside the library: a pointer into io_buffer
name_ptr:     .res 2    ; fat_find: the name to look for
out_tmp:      .res 1    ; spi_byte: the bits still to send
in_tmp:       .res 1    ; spi_byte: the bits received so far
mem_ptr:      .res 2    ; file_save: the next byte to save

.segment "BSS"
; The card
io_buffer:        .res 512  ; one block
io_block_id:      .res 4    ; block number, low byte first
io_loaded:        .res 4    ; the block io_buffer holds now...
io_loaded_ok:     .res 1    ; ...if this isn't 0
sd_is_sdhc:       .res 1    ; not 0: block addresses (SDHC); 0: byte addresses (SDSC)
sd_cmd:           .res 1    ; sd_command: the command number
sd_crc:           .res 1    ; sd_command: its check byte
sd_arg:           .res 4    ; sd_command: its argument, highest byte first (as sent)
sd_resp:          .res 4    ; the 4 bytes after R1 in some answers (OCR, R7)
sd_r1:            .res 1    ; the card's first answer byte (R1)
sd_tries:         .res 1    ; counts down while waiting for the card

; The file system (block numbers are 4 bytes, low byte first)
fat_fat_block:    .res 4    ; first block of FAT 1
fat_root_block:   .res 4    ; first block of the root folder
fat_root_blocks:  .res 2    ; how many blocks the root folder has
fat_data_block:   .res 4    ; first block of cluster 2
fat_spc:          .res 1    ; blocks per cluster
fat_spc_shift:    .res 1    ; the same as a power of 2: spc = 1 << shift
fat_cluster:      .res 2    ; the cluster the fat_ and cluster_ routines work on
fat_value:        .res 2    ; fat_set: what to put in its FAT entry
fat_end:          .res 2    ; the last cluster + 1
fat_size:         .res 2    ; blocks per FAT
fat_copies:       .res 1    ; how many FATs there are
fat_free_from:    .res 2    ; all clusters before this one are in use
fat_dirty:        .res 1    ; not 0: io_buffer holds a changed FAT block, not written yet
flush_id:         .res 4    ; fat_flush: io_block_id, to put back
flush_block:      .res 4    ; fat_flush: the block in FAT 1
flush_left:       .res 1    ; fat_flush: copies left to write
clear_left:       .res 1    ; cluster_clear: blocks left to write

; The open folder
dir_start:        .res 2    ; its first cluster (0: the root folder)
dir_pos:                    ; where we are in it (these four stay together):
dir_cluster:      .res 2    ; the cluster being read (0: the root folder)
dir_block:        .res 4    ; the block being read
dir_left:         .res 2    ; blocks left in this cluster (or in the root folder)
dir_index:        .res 1    ; the next entry in the block, 0-15
DIR_POS_SIZE = * - dir_pos
dir_done:         .res 1    ; not 0: the end of the folder was reached

; The entry dir_next found
dir_entry:        .res 32   ; a copy of it
fat_name:         .res 13   ; its name, zero-ended
lfn_ok:           .res 1    ; not 0: long-name pieces came before the next entry
lower_flag:       .res 1    ; make_short_name: not 0 = show in lower case
name_char:        .res 1    ; names_match: the character to compare

first_pos:        .res DIR_POS_SIZE ; dir_pos at its first long-name piece, or at the entry

file_attr    = dir_entry + 11
file_cluster = dir_entry + 26
file_size    = dir_entry + 28

; The open file
file_now:         .res 2    ; the cluster being read
file_bic:         .res 1    ; the next block in that cluster, 0 to spc - 1
file_left:        .res 4    ; bytes not read yet
file_bytes:       .res 2    ; bytes in io_buffer after file_read

; Making files and folders
new_entry:        .res 32   ; the entry to add
save_from:        .res 2    ; file_save: the first address to save
save_len:         .res 2    ; file_save: how many bytes
save_left:        .res 2    ; bytes not written yet
save_header:   .res 1              ; file_save_prg: address bytes still to write
save_blocks:      .res 1    ; blocks left in this cluster
save_size:        .res 4    ; the file's size, to find room for
save_need:        .res 3    ; blocks to find room for
save_first:       .res 2    ; the file's first new cluster
save_last:        .res 2    ; the last one found so far
save_old:         .res 2    ; the first cluster of the file it replaces
save_replace:     .res 1    ; not 0: it replaces a file

; Moving and renaming
move_folder:      .res 2    ; the folder it goes to: its first cluster (0: root)
move_entry:       .res 32   ; the entry of what is moved
move_from:        .res DIR_POS_SIZE ; where that starts, with its long-name pieces
move_name:        .res 13   ; its name
move_new:         .res 1    ; not 0: it gets a new name
move_steps:       .res 1    ; folders to go up at most

copy_cluster:     .res 2    ; fat_copy: the new file's cluster being written
copy_bic:         .res 1    ; the next block in it


;------------------------------------------------------------------------------
;  Macros for 4-byte numbers (low byte first)
;------------------------------------------------------------------------------

; to = from
.macro COPY32 from, to
  .repeat 4, i
    lda from + i
    sta to + i
  .endrepeat
.endmacro

; to = to + value (both 4 bytes)
.macro ADD32 to, value
  clc
  .repeat 4, i
    lda to + i
    adc value + i
    sta to + i
  .endrepeat
.endmacro

; to = to + value (value is 2 bytes)
.macro ADD32_16 to, value
  clc
  lda to
  adc value
  sta to
  lda to + 1
  adc value + 1
  sta to + 1
  lda to + 2
  adc #0
  sta to + 2
  lda to + 3
  adc #0
  sta to + 3
.endmacro

; to = to + A (A is 1 byte)
.macro ADD32_A to
  clc
  adc to
  sta to
  lda to + 1
  adc #0
  sta to + 1
  lda to + 2
  adc #0
  sta to + 2
  lda to + 3
  adc #0
  sta to + 3
.endmacro


.segment "CODE"

;==============================================================================
;  The card, block by block
;==============================================================================

;------------------------------------------------------------------------------
; sd_init: get the card ready (via_setup, then sd_reset).
; Out: carry clear = ready; carry set = no card (A = SD_ERR_NO_CARD).
;------------------------------------------------------------------------------
sd_init:
  jsr via_setup
  jmp sd_reset

;------------------------------------------------------------------------------
; via_setup: make the SD pins outputs or inputs, card not selected.
;------------------------------------------------------------------------------
via_setup:
  lda #(SD_CS | SD_MOSI)          ; card not selected, data line high
  sta VIA_PORTA_2
  lda VIA_DDRA                    ; our three pins are outputs, MISO an input;
  ora #(SD_CS | SD_MOSI | SD_CLK) ; the other pins (the speaker on PA0) stay
  and #<~SD_MISO                  ; as they were
  sta VIA_DDRA
  stz io_loaded_ok                ; io_buffer holds nothing yet
  stz fat_dirty
  rts

;------------------------------------------------------------------------------
; sd_reset: wake the card and put it in SPI mode.
; Out: carry clear = ready; carry set = no card (A = SD_ERR_NO_CARD).
;      sd_is_sdhc says how the card counts its blocks.
;------------------------------------------------------------------------------
sd_reset:
  ; 1. At least 74 clock pulses with the card not selected: 10 bytes = 80.
  ldy #10
@wake:
  jsr spi_idle_byte
  dey
  bne @wake

  ; 2. CMD0, "go idle": the card answers 1 (idle) when it's in SPI mode.
  jsr sd_arg_zero
  lda #0
  ldx #$95                        ; CMD0 needs a correct check byte
  jsr sd_command
  pha
  jsr sd_command_end
  pla
  cmp #$01
  bne @no_card

  ; 3. CMD8, "send interface condition": 3.3 V, check pattern $AA.
  ;    Version 2 cards (all SDHC) answer 1; this library needs one.
  lda #$01
  sta sd_arg + 2                  ; 2.7-3.6 V
  lda #$AA
  sta sd_arg + 3                  ; check pattern, sent back to us
  lda #8
  ldx #$87                        ; CMD8 needs a correct check byte
  jsr sd_command
  sta sd_r1
  jsr sd_read_resp                ; 4 more bytes (ignored)
  jsr sd_command_end
  lda sd_r1
  cmp #$01
  bne @no_card

  ; 4. ACMD41, "start initialisation", until the card says it's done (0).
  lda #255                        ; up to 255 tries
  sta sd_tries
@init:
  jsr sd_acmd41
  cmp #$00                        ; 0: ready
  beq @ready
  cmp #$01                        ; 1: still busy, ask again
  bne @no_card
  dec sd_tries
  bne @init
  bra @no_card

  ; 5. CMD58, "read OCR": bit 6 of its first byte (CCS) is 1 on SDHC cards,
  ;    which count in blocks; SDSC cards count in bytes.
@ready:
  jsr sd_read_ocr
  lda sd_resp
  and #%01000000
  sta sd_is_sdhc
  clc
  rts

@no_card:
  lda #SD_ERR_NO_CARD
  sec
  rts

;------------------------------------------------------------------------------
; sd_read_single_block: read block io_block_id into io_buffer (CMD17).
; Out: carry clear = read; carry set = failed (A = SD_ERR_READ).
;------------------------------------------------------------------------------
sd_read_single_block:
  jsr sd_set_address
  lda #17
  ldx #$FF
  jsr sd_command
  cmp #$00                        ; 0: OK, the block is coming
  bne @failed
  jsr sd_wait_data
  cmp #$FE                        ; $FE: the block starts here
  bne @failed

  ldy #0                          ; 512 bytes: two runs of 256
@first_half:
  lda #$FF
  jsr spi_byte
  sta io_buffer,y
  iny
  bne @first_half
@second_half:
  lda #$FF
  jsr spi_byte
  sta io_buffer + 256,y
  iny
  bne @second_half

  lda #$FF                        ; 2 check bytes (ignored)
  jsr spi_byte
  lda #$FF
  jsr spi_byte
  jsr sd_command_end
  jmp remember_block

@failed:
  jsr sd_command_end
  stz io_loaded_ok
  lda #SD_ERR_READ
  sec
  rts

;------------------------------------------------------------------------------
; sd_write_single_block: write io_buffer to block io_block_id (CMD24).
; Out: carry clear = written; carry set = failed (A = SD_ERR_WRITE).
;------------------------------------------------------------------------------
sd_write_single_block:
  jsr sd_set_address
  lda #24
  ldx #$FF
  jsr sd_command
  cmp #$00                        ; 0: OK, send the block
  bne @failed

  lda #$FF                        ; one byte gap
  jsr spi_byte
  lda #$FE                        ; $FE: the block starts here
  jsr spi_byte

  ldy #0                          ; 512 bytes: two runs of 256
@first_half:
  lda io_buffer,y
  jsr spi_byte
  iny
  bne @first_half
@second_half:
  lda io_buffer + 256,y
  jsr spi_byte
  iny
  bne @second_half

  lda #$FF                        ; 2 check bytes (not checked by the card)
  jsr spi_byte
  lda #$FF
  jsr spi_byte

  lda #$FF                        ; the card's verdict: xxx00101 = accepted
  jsr spi_byte
  and #%00011111
  cmp #%00000101
  bne @failed

  ; The card holds its data line at 0 while it writes: wait until it lets go.
  lda #0
  sta sd_tries                    ; 256 x 256 tries
@busy:
  ldy #0
@busy_inner:
  lda #$FF
  jsr spi_byte
  cmp #$00
  bne @written
  dey
  bne @busy_inner
  dec sd_tries
  bne @busy
  bra @failed

@written:
  jsr sd_command_end
  jmp remember_block              ; io_buffer now matches the block

@failed:
  jsr sd_command_end
  stz io_loaded_ok
  lda #SD_ERR_WRITE
  sec
  rts

; io_buffer holds block io_block_id now. Returns carry clear.
remember_block:
  COPY32 io_block_id, io_loaded
  lda #1
  sta io_loaded_ok
  clc
  rts

;------------------------------------------------------------------------------
; Card commands, used by the routines above.
;------------------------------------------------------------------------------

; sd_command: send command A with argument sd_arg and check byte X.
; Out: A = the card's first answer byte (R1). The card stays selected:
;      read any more answer bytes, then call sd_command_end.
sd_command:
  sta sd_cmd
  stx sd_crc
  jsr sd_command_start
  lda sd_cmd
  ora #%01000000                  ; every command byte starts with bits 01
  jsr spi_byte
  lda sd_arg
  jsr spi_byte
  lda sd_arg + 1
  jsr spi_byte
  lda sd_arg + 2
  jsr spi_byte
  lda sd_arg + 3
  jsr spi_byte
  lda sd_crc
  jsr spi_byte
  jmp sd_wait_response

; CMD55 then ACMD41 ("app command", "start initialisation", for SDHC).
; Out: A = R1 of ACMD41.
sd_acmd41:
  jsr sd_arg_zero
  lda #55
  ldx #$FF
  jsr sd_command
  jsr sd_command_end
  lda #%01000000                  ; HCS: we can handle SDHC cards
  sta sd_arg
  lda #41
  ldx #$FF
  jsr sd_command
  pha
  jsr sd_command_end
  pla
  rts

; CMD58, "read OCR". Out: A = R1, sd_resp = the 4 OCR bytes.
sd_read_ocr:
  jsr sd_arg_zero
  lda #58
  ldx #$75
  jsr sd_command
  sta sd_r1
  jsr sd_read_resp
  jsr sd_command_end
  lda sd_r1
  rts

; sd_arg = 0
sd_arg_zero:
  stz sd_arg
  stz sd_arg + 1
  stz sd_arg + 2
  stz sd_arg + 3
  rts

; Read the 4 answer bytes after R1 into sd_resp.
sd_read_resp:
  ldy #0
@next:
  lda #$FF
  jsr spi_byte
  sta sd_resp,y
  iny
  cpy #4
  bne @next
  rts

; sd_arg = the address of block io_block_id, as the card wants it:
; SDHC cards count in blocks, SDSC cards in bytes (block * 512).
sd_set_address:
  lda io_block_id + 3             ; highest byte first
  sta sd_arg
  lda io_block_id + 2
  sta sd_arg + 1
  lda io_block_id + 1
  sta sd_arg + 2
  lda io_block_id
  sta sd_arg + 3
  lda sd_is_sdhc
  bne @done
  lda sd_arg + 1                  ; SDSC: * 256 (move up one byte)...
  sta sd_arg
  lda sd_arg + 2
  sta sd_arg + 1
  lda sd_arg + 3
  sta sd_arg + 2
  stz sd_arg + 3
  asl sd_arg + 3                  ; ...then * 2
  rol sd_arg + 2
  rol sd_arg + 1
  rol sd_arg
@done:
  rts

; Wait for the card's answer: send $FF until a byte that isn't $FF comes
; back (at most 256 times). Out: A = that byte ($FF: no answer).
sd_wait_response:
  ldy #0
@try:
  lda #$FF
  jsr spi_byte
  cmp #$FF
  bne @got
  dey
  bne @try
@got:
  rts

; Like sd_wait_response, but 16 times longer: a block can take a while.
sd_wait_data:
  lda #16
  sta sd_tries
@again:
  jsr sd_wait_response
  cmp #$FF
  bne @got
  dec sd_tries
  bne @again
@got:
  rts

; Before a command: a byte with the card not selected, then one selected.
sd_command_start:
  jsr spi_idle_byte
  lda #$FF
  jmp spi_byte

; After a command: a byte selected, then one with the card not selected.
sd_command_end:
  lda #$FF
  jsr spi_byte
  jmp spi_idle_byte

;------------------------------------------------------------------------------
; SPI: the wires, one bit at a time.
;------------------------------------------------------------------------------

; spi_idle_byte: 8 clock pulses with the card not selected. Changes A, X.
spi_idle_byte:
  ldx #8
@bit:
  lda #(SD_CS | SD_MOSI)          ; clock low
  sta VIA_PORTA_2
  lda #(SD_CS | SD_MOSI | SD_CLK) ; clock high
  sta VIA_PORTA_2
  dex
  bne @bit
  rts

; spi_byte: send A to the selected card and receive a byte at the same time.
; Out: A = the byte received. Changes A, X (keeps Y).
spi_byte:
  sta out_tmp
  ldx #8
@bit:
  asl out_tmp                     ; next bit to send, highest first → carry
  lda #0
  bcc @put
  lda #SD_MOSI
@put:
  sta VIA_PORTA_2                 ; the bit on MOSI, clock low, card selected
  ora #SD_CLK
  sta VIA_PORTA_2                 ; clock high: the card takes our bit...
  lda VIA_PORTA_2                 ; ...and we take its bit from MISO
  and #SD_MISO
  cmp #SD_MISO                    ; carry = the bit received
  rol in_tmp
  dex
  bne @bit
  lda in_tmp
  rts


;==============================================================================
;  FAT16 files and folders
;==============================================================================

;------------------------------------------------------------------------------
; fat_mount: find the FAT16 file system and remember where its parts are.
; Out: carry clear = found; carry set = A is SD_ERR_READ or SD_ERR_NOT_FAT16.
;------------------------------------------------------------------------------
fat_mount:
  stz fat_dirty
  stz io_block_id                 ; block 0
  stz io_block_id + 1
  stz io_block_id + 2
  stz io_block_id + 3
  jsr sd_read_single_block
  bcs @failed
  jsr check_signature
  bcs @not_fat16

  ; Block 0 is either the boot sector (it starts with a jump: $EB or $E9)
  ; or a partition table, which says where partition 1 starts.
  lda io_buffer
  cmp #$EB
  beq @boot_sector
  cmp #$E9
  beq @boot_sector
  lda io_buffer + $1C2            ; partition 1's type: 0 = no partition
  beq @not_fat16
  COPY32 io_buffer + $1C6, io_block_id
  jsr sd_read_single_block        ; its first block: the boot sector
  bcs @failed
  jsr check_signature
  bcs @not_fat16

@boot_sector:
  ; The partition starts at io_block_id. Check it's FAT16 with 512-byte blocks.
  lda io_buffer + $0B             ; bytes per block = $0200
  bne @not_fat16
  lda io_buffer + $0C
  cmp #$02
  bne @not_fat16
  lda io_buffer + $16             ; blocks per FAT: 0 means FAT32
  ora io_buffer + $17
  beq @not_fat16
  lda io_buffer + $3A             ; label "FAT12": FAT12 has 12-bit entries
  cmp #'2'
  bne @blocks_per_cluster
  lda io_buffer + $39
  cmp #'1'
  beq @not_fat16
@blocks_per_cluster:
  jmp fat_layout

@not_fat16:
  lda #SD_ERR_NOT_FAT16
  sec
@failed:
  rts

; fat_layout: io_buffer holds the boot sector of the partition that starts at
; block io_block_id. Work out where the FATs, the root folder and the data are.
fat_layout:
  lda io_buffer + $0D
  sta fat_spc
  ldx #0                          ; shift = log2(spc): count the halvings
@halve:
  lsr
  beq @shift_found
  inx
  bra @halve
@shift_found:
  stx fat_spc_shift

  ; FAT 1 = partition start + reserved blocks
  COPY32 io_block_id, fat_fat_block
  ADD32_16 fat_fat_block, io_buffer + $0E

  ; root folder = FAT 1 + number of FATs * blocks per FAT
  COPY32 fat_fat_block, fat_root_block
  ldx io_buffer + $10
  beq @root_found
@add_fat:
  ADD32_16 fat_root_block, io_buffer + $16
  dex
  bne @add_fat
@root_found:

  ; root folder blocks = root entries / 16 (16 entries a block)
  lda io_buffer + $11
  sta fat_root_blocks
  lda io_buffer + $12
  sta fat_root_blocks + 1
  ldx #4
@div16:
  lsr fat_root_blocks + 1
  ror fat_root_blocks
  dex
  bne @div16

  ; data (cluster 2) = root folder + root folder blocks
  COPY32 fat_root_block, fat_data_block
  ADD32_16 fat_data_block, fat_root_blocks

  jsr fat_layout_end
  jmp dir_open_root

; fat_layout_end: the rest of fat_layout, needed for writing.
;   clusters = (partition start + total blocks - data) / blocks per cluster
fat_layout_end:
  lda io_buffer + $16
  sta fat_size
  lda io_buffer + $17
  sta fat_size + 1
  lda io_buffer + $10
  sta fat_copies
  lda #2                          ; look for free clusters from the first one
  sta fat_free_from
  stz fat_free_from + 1

  lda io_buffer + $13             ; total blocks: 2 bytes at $13...
  ora io_buffer + $14
  beq @big
  ADD32_16 io_block_id, io_buffer + $13
  bra @subtract
@big:                             ; ...or, if they're 0, 4 bytes at $20
  ADD32 io_block_id, io_buffer + $20
@subtract:
  sec
  ldx #0
  ldy #4
@byte:
  lda io_block_id,x
  sbc fat_data_block,x
  sta io_block_id,x
  inx
  dey                             ; (CPX would change the carry)
  bne @byte
  ldx fat_spc_shift
  beq @count
@halve:
  lsr io_block_id + 3
  ror io_block_id + 2
  ror io_block_id + 1
  ror io_block_id
  dex
  bne @halve
@count:
  clc                             ; they are numbered from 2
  lda io_block_id
  adc #2
  sta fat_end
  lda io_block_id + 1
  adc #0
  sta fat_end + 1
  rts

; Carry clear if io_buffer ends with the signature $55 $AA.
check_signature:
  lda io_buffer + $1FE
  cmp #$55
  bne @bad
  lda io_buffer + $1FF
  cmp #$AA
  bne @bad
  clc
  rts
@bad:
  sec
  rts

;------------------------------------------------------------------------------
; cluster_to_block: io_block_id = the first block of cluster fat_cluster.
;   block = data + (cluster - 2) * blocks per cluster
;------------------------------------------------------------------------------
cluster_to_block:
  sec
  lda fat_cluster
  sbc #2
  sta io_block_id
  lda fat_cluster + 1
  sbc #0
  sta io_block_id + 1
  stz io_block_id + 2
  stz io_block_id + 3
  ldx fat_spc_shift               ; * blocks per cluster: shift left
  beq @add_data
@shift:
  asl io_block_id
  rol io_block_id + 1
  rol io_block_id + 2
  rol io_block_id + 3
  dex
  bne @shift
@add_data:
  ADD32 io_block_id, fat_data_block
  rts

;------------------------------------------------------------------------------
; fat_next_cluster: fat_cluster = the cluster after fat_cluster, from the FAT.
; Out: carry clear = there is one; carry set = A is SD_END (that was the
;      last cluster), SD_ERR_BAD_CLUSTER or SD_ERR_READ.
;------------------------------------------------------------------------------
fat_next_cluster:
  jsr fat_entry
  bcs @done
  lda (sd_ptr)
  sta fat_cluster
  ldy #1
  lda (sd_ptr),y
  sta fat_cluster + 1

  lda fat_cluster + 1             ; $FFF8-$FFFF: the end of the chain
  cmp #$FF
  bne @not_end
  lda fat_cluster
  cmp #$F8
  bcs @end
  cmp #$F7                        ; $FFF7: a cluster marked bad
  beq @bad
@not_end:
  lda fat_cluster + 1             ; 0 and 1 aren't data clusters
  bne @ok
  lda fat_cluster
  cmp #2
  bcc @bad
@ok:
  clc
@done:
  rts
@end:
  lda #SD_END
  sec
  rts
@bad:
  lda #SD_ERR_BAD_CLUSTER
  sec
  rts

; fat_entry: load the FAT block with cluster fat_cluster's entry and point
; sd_ptr at the entry. Out: carry as load_block.
fat_entry:
  ; It's in block FAT 1 + cluster / 256 ...
  COPY32 fat_fat_block, io_block_id
  lda fat_cluster + 1
  ADD32_A io_block_id
  jsr load_block
  bcs @done
  ; ... at byte (cluster mod 256) * 2.
  lda fat_cluster
  asl
  tay
  lda #0
  rol                             ; high byte: 1 for the second half
  sta sd_ptr + 1
  tya
  clc
  adc #<io_buffer
  sta sd_ptr
  lda sd_ptr + 1
  adc #>io_buffer
  sta sd_ptr + 1
  clc
@done:
  rts

; load_block: make io_buffer hold block io_block_id, reading it only if it
; doesn't already. Out: carry as sd_read_single_block.
load_block:
  lda io_loaded_ok
  beq @read
  ldx #3
@compare:
  lda io_block_id,x
  cmp io_loaded,x
  bne @read
  dex
  bpl @compare
  clc                             ; it's already there
  rts
@read:
  jsr fat_flush                   ; write a changed FAT block first
  bcs @failed
  jmp sd_read_single_block
@failed:
  rts

;------------------------------------------------------------------------------
; dir_open_root: start reading the top (root) folder.
; dir_open:      start reading the folder whose first cluster is A (low), X (high).
;                0 means the root folder (as in a ".." entry).
; dir_open_entry: start reading the folder dir_next or fat_find just found.
; Out: carry clear.
;------------------------------------------------------------------------------
dir_open_entry:
  lda file_cluster
  ldx file_cluster + 1
  bra dir_open

dir_open_root:
  lda #0
  tax
dir_open:
  sta dir_start
  stx dir_start + 1
  ; falls through

; dir_rewind: go back to the start of the open folder.
dir_rewind:
  stz dir_index
  stz dir_done
  stz lfn_ok
  lda dir_start
  ora dir_start + 1
  bne @subfolder

  ; The root folder: a fixed run of blocks after the FATs.
  stz dir_cluster
  stz dir_cluster + 1
  COPY32 fat_root_block, dir_block
  lda fat_root_blocks
  sta dir_left
  lda fat_root_blocks + 1
  sta dir_left + 1
  clc
  rts

  ; Any other folder: a chain of clusters, like a file.
@subfolder:
  lda dir_start
  sta dir_cluster
  sta fat_cluster
  lda dir_start + 1
  sta dir_cluster + 1
  sta fat_cluster + 1
  jsr cluster_to_block
  COPY32 io_block_id, dir_block
  lda fat_spc
  sta dir_left
  stz dir_left + 1
  clc
  rts

;------------------------------------------------------------------------------
; dir_next: the next file or folder in the open folder.
; Skips deleted entries, the volume label and long-name pieces.
; Out: carry clear = found one: dir_entry, fat_name, file_attr,
;      file_cluster and file_size describe it.
;      Carry set = A is SD_END (no more) or SD_ERR_READ.
;      In a folder other than the root, the first two are "." (the folder
;      itself) and ".." (the folder above).
;------------------------------------------------------------------------------
dir_next:
  lda dir_done
  beq @next_entry
  lda #SD_END
  sec
  rts

@next_entry:
  jsr dir_step
  bcs @stop
  ldy #0
  lda (sd_ptr),y                  ; first byte of the name
  beq @end_of_folder              ; $00: no entries after this one
  cmp #$E5
  beq @skip                       ; $E5: deleted
  ldy #11
  lda (sd_ptr),y                  ; attributes
  cmp #$0F
  beq @long_name_piece            ; exactly $0F: a long-name piece
  and #$08
  bne @skip                       ; the volume label

  jsr entry_found                 ; a file or a folder
  clc
  rts

@long_name_piece:                 ; only remember where they start, to delete
  lda (sd_ptr)                    ; them with the file
  and #$40                        ; the last piece is stored first
  beq @next_entry
  jsr first_here
  lda #1
  sta lfn_ok
  bra @next_entry

@skip:
  stz lfn_ok                      ; any pieces before it weren't a name
  bra @next_entry

@end_of_folder:
  lda #SD_END
@stop:
  pha
  lda #1
  sta dir_done
  pla
  sec
  rts

; dir_step: the next 32 bytes of the open folder, whatever they are.
; Out: carry clear = sd_ptr points at them in io_buffer (io_block_id is their
;      block); carry set = no more blocks (A = SD_END) or an error.
dir_step:
  lda dir_index                   ; used all 16 entries of this block?
  cmp #16
  bcc @this_block
  jsr dir_next_block
  bcs @done
@this_block:
  COPY32 dir_block, io_block_id
  jsr load_block
  bcs @done
  lda dir_index
  inc dir_index
  bra entry_ptr
@done:
  rts

; entry_ptr: sd_ptr = io_buffer + A * 32. Out: carry clear.
entry_ptr:
  tay
  lsr                             ; high byte of A * 32: 0 for entries 0-7,
  lsr                             ; 1 for 8-15 (first, as LSR changes the
  lsr                             ; carry)
  sta sd_ptr + 1
  tya                             ; low byte of A * 32
  and #%00000111
  asl
  asl
  asl
  asl
  asl
  clc
  adc #<io_buffer
  sta sd_ptr
  lda sd_ptr + 1                  ; + the carry from the low byte
  adc #>io_buffer
  sta sd_ptr + 1
  clc
  rts

; first_here: first_pos = the entry dir_step just gave. Changes A and X.
first_here:
  ldx #DIR_POS_SIZE - 1
@copy:
  lda dir_pos,x
  sta first_pos,x
  dex
  bpl @copy
  dec first_pos + DIR_POS_SIZE - 1  ; dir_index is one further already
  rts

; dir_next_block: move dir_block on to the folder's next block.
; Out: carry set = no more blocks (A = SD_END) or an error.
dir_next_block:
  stz dir_index
  lda dir_block                   ; dir_block = dir_block + 1
  clc
  adc #1
  sta dir_block
  lda dir_block + 1
  adc #0
  sta dir_block + 1
  lda dir_block + 2
  adc #0
  sta dir_block + 2
  lda dir_block + 3
  adc #0
  sta dir_block + 3

  lda dir_left                    ; dir_left = dir_left - 1
  bne @low_only
  dec dir_left + 1
@low_only:
  dec dir_left
  lda dir_left
  ora dir_left + 1
  bne @ok                         ; still blocks left here

  lda dir_cluster                 ; the root folder is a fixed size: the end
  ora dir_cluster + 1
  beq @end

  lda dir_cluster                 ; a subfolder: on to its next cluster
  sta fat_cluster
  lda dir_cluster + 1
  sta fat_cluster + 1
  jsr fat_next_cluster
  bcs @done
  lda fat_cluster
  sta dir_cluster
  lda fat_cluster + 1
  sta dir_cluster + 1
  jsr cluster_to_block
  COPY32 io_block_id, dir_block
  lda fat_spc
  sta dir_left
  stz dir_left + 1
@ok:
  clc
@done:
  rts
@end:
  lda #SD_END
  sec
  rts

; entry_found: sd_ptr points at a file's or folder's entry. Copy it to
; dir_entry and fill in fat_name.
entry_found:
  lda lfn_ok                      ; no long name: it starts here
  bne @copy_entry
  jsr first_here
@copy_entry:
  stz lfn_ok                      ; used up: the next entry starts afresh
  ldy #31
@copy:
  lda (sd_ptr),y
  sta dir_entry,y
  dey
  bpl @copy

  ; falls through

; make_short_name: fat_name = "NAME.EXT" from dir_entry, without the
; padding spaces, and no dot if there's no extension.
make_short_name:
  ldx #0                          ; X = position in fat_name
  lda dir_entry + 12              ; bit 3: show the name in lower case
  and #%00001000
  sta lower_flag
  ldy #0                          ; the name: bytes 0-7
@name:
  lda dir_entry,y
  cmp #' '
  beq @name_done
  jsr short_char
  iny
  cpy #8
  bne @name
@name_done:
  lda dir_entry + 8               ; no extension: no dot
  cmp #' '
  beq @done
  lda #'.'
  sta fat_name,x
  inx
  lda dir_entry + 12              ; bit 4: show the extension in lower case
  and #%00010000
  sta lower_flag
  ldy #8                          ; the extension: bytes 8-10
@extension:
  lda dir_entry,y
  cmp #' '
  beq @done
  jsr short_char
  iny
  cpy #11
  bne @extension
@done:
  stz fat_name,x
  rts

; Put character A in fat_name at X (in lower case if lower_flag), X + 1.
short_char:
  pha
  lda lower_flag
  beq @as_is
  pla
  cmp #'A'
  bcc @put
  cmp #'Z' + 1
  bcs @put
  ora #%00100000                  ; 'A'-'Z' → 'a'-'z'
  bra @put
@as_is:
  pla
@put:
  sta fat_name,x
  inx
  rts

;------------------------------------------------------------------------------
; fat_find: find a file or folder by name in the open folder, from its start.
; In:  A/X = the name, zero-ended (low byte in A), like "NAME.EXT". Capitals
;      and small letters count the same.
; Out: carry clear = found: as after dir_next.
;      Carry set = A is SD_ERR_NOT_FOUND or SD_ERR_READ.
;------------------------------------------------------------------------------
fat_find:
  sta name_ptr
  stx name_ptr + 1
  jsr dir_rewind
@next:
  jsr dir_next
  bcs @not_there
  lda #<fat_name
  sta sd_ptr
  lda #>fat_name
  sta sd_ptr + 1
  jsr names_match
  bcs @next
  rts
@not_there:
  cmp #SD_END                     ; the end of the folder: not found
  bne @error
  lda #SD_ERR_NOT_FOUND
@error:
  sec
  rts

; Carry clear if the strings at name_ptr and sd_ptr are the same,
; capitals and small letters counting the same.
names_match:
  ldy #0
@next:
  lda (sd_ptr),y
  jsr to_upper
  sta name_char
  lda (name_ptr),y
  jsr to_upper
  cmp name_char
  bne @different
  cmp #0                          ; both ended together: the same
  beq @same
  iny
  bne @next
@different:
  sec
  rts
@same:
  clc
  rts

; A = A in capitals ('a'-'z' → 'A'-'Z').
to_upper:
  cmp #'a'
  bcc @done
  cmp #'z' + 1
  bcs @done
  and #%11011111
@done:
  rts

;------------------------------------------------------------------------------
; file_open: open the file dir_next or fat_find just found, from its start.
; Out: carry clear = open; carry set = it's a folder (A = SD_ERR_FOLDER).
;------------------------------------------------------------------------------
file_open:
  lda file_attr
  and #$10
  bne @folder
  lda file_cluster
  sta file_now
  lda file_cluster + 1
  sta file_now + 1
  COPY32 file_size, file_left
  stz file_bic
  stz file_bytes
  stz file_bytes + 1
  clc
  rts
@folder:
  lda #SD_ERR_FOLDER
  sec
  rts

;------------------------------------------------------------------------------
; file_read: read the open file's next block into io_buffer.
; Out: carry clear = read: file_bytes says how much of io_buffer is the file
;      (512, or less in its last block).
;      Carry set = A is SD_END (the whole file has been read),
;      SD_ERR_READ or SD_ERR_BAD_CLUSTER.
;------------------------------------------------------------------------------
file_read:
  lda file_left                   ; nothing left: the end
  ora file_left + 1
  ora file_left + 2
  ora file_left + 3
  bne @more
  lda #SD_END
  sec
@stop:
  rts

@more:
  lda file_bic                    ; used every block of this cluster?
  cmp fat_spc
  bcc @this_cluster
  lda file_now                    ; on to the next cluster, from the FAT
  sta fat_cluster
  lda file_now + 1
  sta fat_cluster + 1
  jsr fat_next_cluster
  bcs @stop
  lda fat_cluster
  sta file_now
  lda fat_cluster + 1
  sta file_now + 1
  stz file_bic

@this_cluster:
  lda file_now                    ; io_block_id = the cluster's first block
  sta fat_cluster
  lda file_now + 1
  sta fat_cluster + 1
  jsr cluster_to_block
  lda file_bic                    ; + the block number inside it
  ADD32_A io_block_id
  jsr load_block
  bcs @done
  inc file_bic

  ; file_bytes = 512, or what's left if that's less
  lda file_left + 1
  and #%11111110                  ; 512 ($200) or more left?
  ora file_left + 2
  ora file_left + 3
  beq @last_block
  stz file_bytes                  ; 512 = $0200
  lda #$02
  sta file_bytes + 1
  sec                             ; file_left = file_left - 512
  lda file_left + 1
  sbc #$02
  sta file_left + 1
  lda file_left + 2
  sbc #0
  sta file_left + 2
  lda file_left + 3
  sbc #0
  sta file_left + 3
  clc
  rts

@last_block:
  lda file_left
  sta file_bytes
  lda file_left + 1
  sta file_bytes + 1
  stz file_left
  stz file_left + 1
  clc
@done:
  rts


;==============================================================================
;  Writing FAT16 files and folders
;==============================================================================
;
;  Each routine writes in this order, so that losing power halfway can lose
;  some free space but never damages another file:
;    1. the FAT: clusters for the new data   2. the data
;    3. the folder entry                     4. the FAT: clusters given back

;------------------------------------------------------------------------------
; dir_make: make a folder in the open folder.
; In:  A/X = its name, zero-ended (low byte in A): 8.3, stored in capitals.
; Out: carry clear = made; it's the found entry now (dir_open_entry opens it).
;      Carry set = A is SD_ERR_EXISTS, SD_ERR_BAD_NAME, SD_ERR_FULL,
;      SD_ERR_READ, SD_ERR_WRITE or SD_ERR_BAD_CLUSTER.
;------------------------------------------------------------------------------
dir_make:
  jsr new_name
  bcs @done
  lda #$10                        ; a folder
  sta new_entry + 11

  jsr fat_alloc                   ; one cluster for its entries
  bcs @done
  lda fat_cluster
  sta new_entry + 26
  lda fat_cluster + 1
  sta new_entry + 27
  jsr fat_flush
  bcs @undo
  jsr cluster_clear               ; no entries yet
  bcs @undo

  ; Its first two entries: "." is the folder itself, ".." the open folder.
  stz io_loaded_ok
  ldx #31
@dots:
  lda new_entry,x
  sta io_buffer,x
  sta io_buffer + 32,x
  dex
  bpl @dots
  ldx #10
  lda #' '
@spaces:
  sta io_buffer,x
  sta io_buffer + 32,x
  dex
  bpl @spaces
  lda #'.'
  sta io_buffer
  sta io_buffer + 32
  sta io_buffer + 33
  lda dir_start                   ; 0 when the open folder is the root
  sta io_buffer + 32 + 26
  lda dir_start + 1
  sta io_buffer + 32 + 27
  jsr cluster_to_block
  jsr sd_write_single_block
  bcs @undo

  jsr dir_add_entry
  bcs @undo
@done:
  rts
@undo:
  jmp undo_new_entry

;------------------------------------------------------------------------------
; file_create: make an empty file in the open folder.
; In:  A/X = its name, zero-ended (low byte in A): 8.3, stored in capitals.
; Out: carry clear = made; it's the found entry now.
;      Carry set = A is SD_ERR_EXISTS (that one is the found entry now),
;      SD_ERR_BAD_NAME, SD_ERR_FULL, SD_ERR_READ, SD_ERR_WRITE or
;      SD_ERR_BAD_CLUSTER.
;------------------------------------------------------------------------------
file_create:
  jsr new_name
  bcs @done
  lda #$20                        ; a file, not backed up yet
  sta new_entry + 11
  jsr dir_add_entry               ; size 0, no clusters
@done:
  rts

;------------------------------------------------------------------------------
; file_delete: delete the file dir_next or fat_find just found (call it before
; anything else looks in a folder).
; Out: carry clear = deleted; carry set = A is SD_ERR_FOLDER,
;      SD_ERR_READ_ONLY, SD_ERR_READ, SD_ERR_WRITE or SD_ERR_BAD_CLUSTER.
;------------------------------------------------------------------------------
file_delete:
  jsr check_writable
  bcs @done
  jsr entry_delete                ; first the name...
  bcs @done
  lda file_cluster                ; ...then its clusters
  sta fat_cluster
  lda file_cluster + 1
  sta fat_cluster + 1
  jmp fat_free_chain
@done:
  rts

;------------------------------------------------------------------------------
; file_save: save memory to a file in the open folder. If there's a file with
; that name already, it is replaced.
; In:  A/X = its name, zero-ended (low byte in A). A new file's name is 8.3.
;      save_from = the first address (2 bytes), save_len = how many bytes (2).
; Out: carry clear = saved; it's the found entry now.
;      Carry set = A is SD_ERR_FOLDER, SD_ERR_READ_ONLY, SD_ERR_BAD_NAME,
;      SD_ERR_FULL, SD_ERR_READ, SD_ERR_WRITE or SD_ERR_BAD_CLUSTER. A file
;      that was there already is still as it was.
;------------------------------------------------------------------------------
file_save:
  stz save_header
  bra save_file
file_save_prg:
  tay
  clc                             ; 2 more bytes
  lda save_len
  adc #2
  sta save_len
  bcc @length
  inc save_len + 1
  bne @length
  lda #SD_ERR_FULL                ; over 64 KB
  sec
  rts
@length:
  lda #2
  sta save_header
  tya
save_file:
  sta name_ptr
  stx name_ptr + 1
  stz save_replace
  jsr fat_find
  bcs @new
  jsr check_writable
  bcs @stop
  inc save_replace
  bra @data
@new:
  cmp #SD_ERR_NOT_FOUND
  bne @failed
  jsr make_new_entry
  bcs @stop
  lda #$20                        ; a file, not backed up yet
  sta new_entry + 11

@data:
  lda save_len
  sta save_size
  lda save_len + 1
  sta save_size + 1
  stz save_size + 2
  stz save_size + 3
  jsr save_get_clusters           ; room on the card → save_first
  bcs @undo
  jsr save_write_data
  bcs @undo
  lda save_replace
  bne save_over

  ldx #1                          ; a new file: a new entry
@cluster:
  lda save_first,x
  sta new_entry + 26,x
  lda save_len,x
  sta new_entry + 28,x
  dex
  bpl @cluster
  jsr dir_add_entry
  bcs @undo
@stop:
  rts
@failed:
  sec
  rts
@undo:
  jmp save_undo

save_over:                        ; change the old entry, then free its clusters
  jsr entry_update
  bcs save_undo
  lda save_old
  sta fat_cluster
  lda save_old + 1
  sta fat_cluster + 1
  jmp fat_free_chain

save_undo:                        ; give the new clusters back
  ldx save_first
  ldy save_first + 1
  jmp undo_clusters

; Is the found entry a file we may change? Carry set = no (A says why).
check_writable:
  lda file_attr
  and #$10
  bne @folder
  lda file_attr
  and #$01
  bne @read_only
  clc
  rts
@folder:
  lda #SD_ERR_FOLDER
  sec
  rts
@read_only:
  lda #SD_ERR_READ_ONLY
  sec
  rts

; After error A: free the clusters of new_entry / the chain that starts at
; cluster X (low), Y (high), and return error A again, with carry set.
undo_new_entry:
  ldx new_entry + 26
  ldy new_entry + 27
undo_clusters:
  pha
  stx fat_cluster
  sty fat_cluster + 1
  jsr fat_free_chain
  pla
  sec
  rts

; save_get_clusters: a chain of clusters big enough for save_size bytes.
; save_first = its first cluster (0 for an empty file).
save_get_clusters:
  stz save_first
  stz save_first + 1
  clc                             ; blocks = (save_size + 511) / 512
  lda save_size
  adc #$FF
  lda save_size + 1
  adc #$01
  sta save_need
  lda save_size + 2
  adc #0
  sta save_need + 1
  lda save_size + 3
  adc #0
  ror                             ; (the carry is the top bit)
  sta save_need + 2
  ror save_need + 1
  ror save_need
@more:
  lda save_need                   ; enough?
  ora save_need + 1
  ora save_need + 2
  beq @enough
  jsr fat_alloc                   ; a free cluster → fat_cluster
  bcs @failed
  lda fat_cluster
  sta fat_value
  lda fat_cluster + 1
  sta fat_value + 1
  lda save_first
  ora save_first + 1
  beq @first
  lda save_last                   ; the last one now points to it
  sta fat_cluster
  lda save_last + 1
  sta fat_cluster + 1
  jsr fat_set
  bcs @failed
  bra @next
@first:
  lda fat_value
  sta save_first
  lda fat_value + 1
  sta save_first + 1
@next:
  lda fat_value
  sta save_last
  lda fat_value + 1
  sta save_last + 1
  sec                             ; blocks = blocks - blocks per cluster
  lda save_need
  sbc fat_spc
  sta save_need
  lda save_need + 1
  sbc #0
  sta save_need + 1
  lda save_need + 2
  sbc #0
  sta save_need + 2
  bcs @more
@enough:
  jmp fat_flush
@failed:
  rts

; save_write_data: write the save_len bytes at save_from to the clusters.
save_write_data:
  ldx #1
@copy:
  lda save_from,x
  sta mem_ptr,x
  lda save_len,x
  sta save_left,x
  lda save_first,x
  sta fat_cluster,x
  dex
  bpl @copy
  lda save_left                   ; an empty file: nothing to write
  ora save_left + 1
  beq @done

@cluster:
  jsr cluster_to_block
  lda fat_spc
  sta save_blocks
@block:
  stz io_loaded_ok                ; io_buffer gets new contents
  ldy #0                          ; 512 bytes: two runs of 256
@first_half:
  jsr next_save_byte
  sta io_buffer,y
  iny
  bne @first_half
@second_half:
  jsr next_save_byte
  sta io_buffer + 256,y
  iny
  bne @second_half
  jsr sd_write_single_block
  bcs @stop
  lda save_left                   ; all written?
  ora save_left + 1
  beq @done
  lda #1
  ADD32_A io_block_id
  dec save_blocks
  bne @block
  jsr fat_next_cluster            ; on to the next cluster
  bcc @cluster
@stop:
  rts
@done:
  clc
  rts

; A = the next byte to save, or 0 after the last one. Keeps X and Y.
next_save_byte:
  lda save_left
  ora save_left + 1
  beq @done
  lda save_left                   ; save_left = save_left - 1
  bne @low_only
  dec save_left + 1
@low_only:
  dec save_left
  lda save_header                 ; a .prg file starts with the address
  bne @header
  lda (mem_ptr)
  inc mem_ptr
  bne @done
  inc mem_ptr + 1
@done:
  rts
@header:
  dec save_header
  cmp #2
  bne @high
  lda save_from
  rts
@high:
  lda save_from + 1
  rts

;------------------------------------------------------------------------------
; Folder entries
;------------------------------------------------------------------------------

; new_name: get ready to make a file or folder called A/X: check that the name
; is free and start new_entry. Out: carry set = A is the error.
new_name:
  sta name_ptr
  stx name_ptr + 1
  jsr fat_find
  bcc @exists
  cmp #SD_ERR_NOT_FOUND
  beq make_new_entry
  sec
  rts
@exists:
  lda #SD_ERR_EXISTS
  sec
  rts

; name_check: can A/X be the name of a new file? Carry set = no (A =
; SD_ERR_BAD_NAME).
name_check:
  sta name_ptr
  stx name_ptr + 1
  ; falls through
; make_new_entry: new_entry = an entry with the name at name_ptr, today's
; date (NEW_DATE: there's no clock) and the rest 0.
; Out: carry set = not a good 8.3 name (A = SD_ERR_BAD_NAME).
make_new_entry:
  ldx #31
@clear:
  stz new_entry,x
  dex
  bpl @clear
  ldx #10                         ; the name is padded with spaces
  lda #' '
@spaces:
  sta new_entry,x
  dex
  bpl @spaces
  lda #<NEW_DATE
  sta new_entry + 16              ; created
  sta new_entry + 18              ; last read
  sta new_entry + 24              ; last changed
  lda #>NEW_DATE
  sta new_entry + 17
  sta new_entry + 19
  sta new_entry + 25

  ldy #0                          ; Y = position in the name we were given
  ldx #0                          ; X = position in the entry
@name:
  lda (name_ptr),y
  beq @name_end
  iny
  cmp #'.'
  beq @dot
  cpx #8                          ; more than 8 characters
  beq @bad
  jsr name_char_ok
  bcs @bad
  sta new_entry,x
  inx
  bra @name
@dot:
  cpx #0                          ; nothing before the dot
  beq @bad
  ldx #8                          ; the extension
@extension:
  lda (name_ptr),y
  beq @extension_end
  iny
  cpx #11                         ; more than 3 characters
  beq @bad
  jsr name_char_ok                ; (a second dot isn't allowed)
  bcs @bad
  sta new_entry,x
  inx
  bra @extension
@extension_end:
  cpx #8                          ; a dot with nothing after it
  beq @bad
  clc
  rts
@name_end:
  cpx #0                          ; no name at all
  beq @bad
  clc
  rts
@bad:
  lda #SD_ERR_BAD_NAME
  sec
  rts

; name_char_ok: A in capitals; carry set if it can't be in an 8.3 name.
; Keeps X and Y.
name_char_ok:
  jsr to_upper
  cmp #' ' + 1                    ; spaces and control codes
  bcc @bad
  cmp #$7F                        ; anything that isn't plain ASCII
  bcs @bad
  phx
  ldx #BAD_CHARS - 1
@compare:
  cmp bad_name_chars,x
  beq @found
  dex
  bpl @compare
  plx
  clc
  rts
@found:
  plx
@bad:
  sec
  rts

; dir_add_entry: put new_entry in the first free place in the open folder,
; making the folder longer if it's full. It becomes the found entry.
; Out: carry set = A is SD_ERR_FULL (the root folder can't grow) or an error.
dir_add_entry:
  jsr dir_rewind
@look:
  jsr dir_step
  bcs @no_place
  lda (sd_ptr)                    ; $00: never used; $E5: deleted
  beq @free
  cmp #$E5
  bne @look
@free:
  ldy #31
@copy:
  lda new_entry,y
  sta (sd_ptr),y
  dey
  bpl @copy
  jsr sd_write_single_block       ; (dir_step left io_block_id at this block)
  bcs @done
  jsr entry_found
  clc
@done:
  rts

@no_place:
  cmp #SD_END                     ; the end of the folder, or an error?
  bne @failed
  lda dir_start
  ora dir_start + 1
  beq @full
  jsr dir_grow
  bcc @look
@failed:
  sec
  rts
@full:
  lda #SD_ERR_FULL
  sec
  rts

; dir_grow: dir_step has reached the end of a subfolder: add an empty cluster
; to it and go on there.
dir_grow:
  jsr fat_alloc
  bcs @done
  jsr fat_flush
  bcs @done
  jsr cluster_clear               ; empty before the folder points to it
  bcs @done
  lda fat_cluster
  sta fat_value
  lda fat_cluster + 1
  sta fat_value + 1
  lda dir_cluster                 ; its last cluster now points to the new one
  sta fat_cluster
  lda dir_cluster + 1
  sta fat_cluster + 1
  jsr fat_set
  bcs @done
  jsr fat_flush
  bcs @done
  lda fat_value
  sta dir_cluster
  sta fat_cluster
  lda fat_value + 1
  sta dir_cluster + 1
  sta fat_cluster + 1
  jsr cluster_to_block
  COPY32 io_block_id, dir_block
  lda fat_spc
  sta dir_left
  stz dir_left + 1
  stz dir_index
  clc
@done:
  rts

;------------------------------------------------------------------------------
; fat_move: move and/or rename the file or folder dir_next or fat_find just
; found (call it before anything else looks in a folder).
; In:  move_folder = the folder it goes to: its first cluster, 0 for the root.
;      A/X = its new name, zero-ended (low byte in A), or X = 0: the same name.
;      If there's a file with that name, a file replaces it. A long name
;      made on a PC is lost: only the short one moves.
; Out: carry clear = moved. There's no found entry now.
;      Carry set = A is SD_ERR_SAME, SD_ERR_INSIDE, SD_ERR_EXISTS,
;      SD_ERR_FOLDER (that name is a folder's), SD_ERR_READ_ONLY,
;      SD_ERR_BAD_NAME, SD_ERR_FULL, SD_ERR_READ, SD_ERR_WRITE or
;      SD_ERR_BAD_CLUSTER.
; The new entry is written before the old one is deleted: losing power halfway
; can leave both, but never none.
;------------------------------------------------------------------------------
fat_move:
  jsr move_start
  lda move_entry                  ; "." and ".." aren't real entries
  cmp #'.'
  beq @inside
  lda move_entry + 11
  and #$10
  beq @look

  ; A folder: is the folder it goes to inside it? Go up from there to the top.
  lda #128                        ; (a damaged card could go round in circles)
  sta move_steps
  lda move_folder
  ldx move_folder + 1
@up:
  cmp move_entry + 26
  bne @not_it
  cpx move_entry + 27
  beq @inside
@not_it:
  sta file_cluster                ; 0: the top
  stx file_cluster + 1
  ora file_cluster + 1
  beq @look
  dec move_steps
  beq @damaged
  jsr dir_open_entry
  jsr dir_next                    ; "."
  bcs @up_failed
  jsr dir_next                    ; ".."
  bcs @up_failed
  lda file_cluster
  ldx file_cluster + 1
  bra @up
@up_failed:
  cmp #SD_END
  bne @failed
@damaged:
  lda #SD_ERR_BAD_CLUSTER
@failed:
  sec
  rts
@inside:
  lda #SD_ERR_INSIDE
  sec
  rts

  ; Is there something with that name?
@look:
  jsr move_look
  bcs @failed
  bne @other
  jsr dir_add_entry
  bcs @failed
  bra @added

@other:
  lda move_entry + 11             ; only a file can replace a file
  and #$10
  bne @exists
  jsr check_writable
  jcs @failed
  jsr found_entry_ptr             ; the old file's entry gets our clusters,
  jcs @failed                     ; size and dates, and keeps its name
  ldy #31
@replace:
  lda move_entry,y
  sta (sd_ptr),y
  dey
  cpy #13
  bcs @replace
  ldy #11
  lda move_entry,y
  sta (sd_ptr),y
  jsr sd_write_single_block
  jcs @failed
  lda file_cluster
  ldx file_cluster + 1
  bra @remove
@exists:
  lda #SD_ERR_EXISTS
  sec
  rts

@added:
  lda move_entry + 11             ; a folder: its ".." is the new folder
  and #$10
  beq @nothing_to_free
  lda move_entry + 26
  sta fat_cluster
  lda move_entry + 27
  sta fat_cluster + 1
  jsr cluster_to_block
  jsr load_block
  jcs @failed
  lda move_folder
  sta io_buffer + 32 + 26
  lda move_folder + 1
  sta io_buffer + 32 + 27
  jsr sd_write_single_block
  jcs @failed
@nothing_to_free:
  lda #0
  tax

@remove:                          ; A/X = clusters to free afterwards
  ; falls through

; Delete the entry at move_from and free the clusters that start at A/X.
move_remove:
  sta save_old
  stx save_old + 1
  ldx #DIR_POS_SIZE - 1
@old:
  lda move_from,x
  sta first_pos,x
  dex
  bpl @old
  jsr entry_delete
  bcs @stop
  lda save_old
  sta fat_cluster
  lda save_old + 1
  sta fat_cluster + 1
  jmp fat_free_chain
@stop:
  rts

; Keep the found entry (dir_next overwrites it) and the new name A/X.
move_start:
  sta name_ptr
  stx name_ptr + 1
  stx move_new
  ldx #31
@entry:
  lda dir_entry,x
  sta move_entry,x
  dex
  bpl @entry
  ldx #DIR_POS_SIZE - 1
@from:
  lda first_pos,x
  sta move_from,x
  dex
  bpl @from
  ldx #12
@name:
  lda fat_name,x
  sta move_name,x
  dex
  bpl @name
  rts

; Open move_folder and look for the name there. Out: carry clear, A = 0 (Z
; set): it's free, and new_entry = the old entry with the new name; A = 1:
; something has it, and that's the found entry now. Carry set = A is the error.
move_look:
  lda move_folder
  ldx move_folder + 1
  jsr dir_open
  lda move_new
  beq @same_name
  lda name_ptr
  ldx name_ptr + 1
  jsr fat_find
  bcc @there
  cmp #SD_ERR_NOT_FOUND
  bne @failed
  jsr make_new_entry
  bcs @failed
  lda move_entry + 11
  sta new_entry + 11
  ldx #13
  bra @copy
@same_name:
  lda #<move_name
  ldx #>move_name
  jsr fat_find
  bcc @there
  cmp #SD_ERR_NOT_FOUND
  bne @failed
  ldx #0
@copy:
  lda move_entry,x
  sta new_entry,x
  inx
  cpx #32
  bcc @copy
  lda #0
  clc
  rts
@there:
  ldx #DIR_POS_SIZE - 1           ; the same one?
@compare:
  lda first_pos,x
  cmp move_from,x
  bne @other
  dex
  bpl @compare
  lda #SD_ERR_SAME
@failed:
  sec
  rts
@other:
  lda #1
  clc
  rts

;------------------------------------------------------------------------------
; fat_copy: copy the file dir_next or fat_find just found.
; In:  move_folder and A/X as for fat_move.
;      If there's a file with that name, it is replaced.
; Out: carry clear = copied; the copy is the found entry now.
;      Carry set = A is SD_ERR_SAME, SD_ERR_FOLDER, SD_ERR_READ_ONLY,
;      SD_ERR_BAD_NAME, SD_ERR_FULL, SD_ERR_READ, SD_ERR_WRITE or
;      SD_ERR_BAD_CLUSTER. A file that was there already is still as it was.
;------------------------------------------------------------------------------
fat_copy:
  jsr move_start
  lda move_entry + 11
  and #$10
  beq @file
  lda #SD_ERR_FOLDER
  sec
@stop:
  rts
@file:
  jsr move_look
  bcs @stop
  sta save_replace
  beq @room
  jsr check_writable
  bcs @stop
@room:
  ldx #3
@size:
  lda move_entry + 28,x
  sta save_size,x
  sta file_left,x
  dex
  bpl @size
  jsr save_get_clusters           ; room on the card → save_first
  jcs @undo
  lda move_entry + 26             ; read from here...
  sta file_now
  lda move_entry + 27
  sta file_now + 1
  stz file_bic
  lda save_first                  ; ...and write there
  sta copy_cluster
  lda save_first + 1
  sta copy_cluster + 1
  stz copy_bic

@block:
  lda file_left
  ora file_left + 1
  ora file_left + 2
  ora file_left + 3
  beq @written
  lda copy_cluster
  sta fat_cluster
  lda copy_cluster + 1
  sta fat_cluster + 1
  lda copy_bic                    ; that cluster is full: on to the next (now,
  cmp fat_spc                     ; as this reads the FAT into io_buffer)
  bcc @read
  jsr fat_next_cluster
  bcs @undo
  lda fat_cluster
  sta copy_cluster
  lda fat_cluster + 1
  sta copy_cluster + 1
  stz copy_bic
@read:
  jsr file_read
  bcs @undo
  lda copy_cluster
  sta fat_cluster
  lda copy_cluster + 1
  sta fat_cluster + 1
  jsr cluster_to_block
  lda copy_bic
  ADD32_A io_block_id
  jsr sd_write_single_block
  bcs @undo
  inc copy_bic
  bra @block

@written:
  lda save_replace
  jne save_over
  lda save_first
  sta new_entry + 26
  lda save_first + 1
  sta new_entry + 27
  lda new_entry + 11
  ora #$20                        ; not backed up yet
  sta new_entry + 11
  jsr dir_add_entry
  bcs @undo
  rts
@undo:
  jmp save_undo

;------------------------------------------------------------------------------
; dir_delete: delete the empty folder dir_next or fat_find just found.
; Out: carry clear = deleted. There's no found entry now.
;      Carry set = A is SD_ERR_NOT_FOLDER, SD_ERR_NOT_EMPTY (also for "." and
;      ".."), SD_ERR_READ, SD_ERR_WRITE or SD_ERR_BAD_CLUSTER.
;------------------------------------------------------------------------------
dir_delete:
  lda file_attr
  and #$10
  beq @file
  lda fat_name
  cmp #'.'
  beq @not_empty
  lda file_cluster                ; (0 would be the top folder)
  ora file_cluster + 1
  beq @damaged
  jsr move_start
  jsr dir_open_entry
@next:
  jsr dir_next
  bcs @end
  lda fat_name                    ; "." and "..": no other name starts with a dot
  cmp #'.'
  beq @next
@not_empty:
  lda #SD_ERR_NOT_EMPTY
  sec
  rts
@file:
  lda #SD_ERR_NOT_FOLDER
  sec
  rts
@damaged:
  lda #SD_ERR_BAD_CLUSTER
@failed:
  sec
  rts
@end:
  cmp #SD_END
  bne @failed
  lda move_entry + 26
  ldx move_entry + 27
  jmp move_remove

; entry_delete: mark the found entry as deleted, and the long-name pieces
; before it.
entry_delete:
  ldx #DIR_POS_SIZE - 1           ; back to its first piece
@back:
  lda first_pos,x
  sta dir_pos,x
  dex
  bpl @back
@next:
  jsr dir_step
  bcs @done
  ldy #11
  lda (sd_ptr),y
  tax                             ; X = its attributes
  lda #$E5
  sta (sd_ptr)
  cpx #$0F                        ; not a piece: that was the last one
  bne @write
  lda dir_index                   ; write the block when we're done with it
  cmp #16
  bcc @next
  phx
  jsr sd_write_single_block
  plx
  bcs @done
  bra @next
@write:
  jsr sd_write_single_block
@done:
  rts

; found_entry_ptr: sd_ptr = the found entry in io_buffer. Out: carry as
; load_block.
found_entry_ptr:
  COPY32 dir_block, io_block_id   ; where dir_next left off: just after it
  jsr load_block
  bcs @done
  lda dir_index
  dec
  jmp entry_ptr
@done:
  rts

; entry_update: the found entry gets the clusters save_first and the size
; save_size. save_old = the clusters it had.
entry_update:
  jsr found_entry_ptr
  bcs @done
  ldx #1
@clusters:
  lda file_cluster,x
  sta save_old,x
  lda save_first,x
  sta file_cluster,x
  lda save_size,x
  sta file_size,x
  lda save_size + 2,x
  sta file_size + 2,x
  dex
  bpl @clusters
  lda file_attr
  ora #$20                        ; changed since the last backup
  sta file_attr
  ldy #31
@copy:
  lda dir_entry,y
  sta (sd_ptr),y
  dey
  bpl @copy
  jmp sd_write_single_block
@done:
  rts

;------------------------------------------------------------------------------
; Changing the FAT
;------------------------------------------------------------------------------
;
; Changes are made in io_buffer only and fat_dirty is set. fat_flush writes the
; block to the card; load_block calls it before it reads another block.

; fat_set: the FAT entry of cluster fat_cluster = fat_value.
fat_set:
  jsr fat_entry
  bcs @done
  lda fat_value
  sta (sd_ptr)
  ldy #1
  lda fat_value + 1
  sta (sd_ptr),y
  sty fat_dirty
@done:
  rts

; fat_alloc: find a free cluster and mark it as the end of a chain.
; Out: carry clear = fat_cluster is the cluster; carry set = A is SD_ERR_FULL
;      or an error.
fat_alloc:
  lda fat_free_from               ; every cluster before this one is in use
  sta fat_cluster
  lda fat_free_from + 1
  sta fat_cluster + 1
@block:
  jsr cluster_valid
  bcs @full
  jsr fat_entry
  bcs @done
@entry:
  lda (sd_ptr)                    ; 0: free
  ldy #1
  ora (sd_ptr),y
  beq @free
  inc fat_cluster                 ; on to the next entry
  bne @same_block
  inc fat_cluster + 1
  bra @block
@same_block:
  jsr cluster_valid
  bcs @full
  lda sd_ptr
  adc #2                          ; (carry clear)
  sta sd_ptr
  bcc @entry
  inc sd_ptr + 1
  bra @entry
@free:
  lda #$FF                        ; $FFFF: the end of a chain
  sta (sd_ptr)
  sta (sd_ptr),y
  sty fat_dirty
  lda fat_cluster                 ; next time, look after this one
  sta fat_free_from
  lda fat_cluster + 1
  sta fat_free_from + 1
  inc fat_free_from
  bne @found
  inc fat_free_from + 1
@found:
  clc
@done:
  rts
@full:
  lda #SD_ERR_FULL
  sec
  rts

; fat_free_chain: free cluster fat_cluster and all that follow it (none if
; it's 0), and write the FAT.
fat_free_chain:
@next:
  jsr cluster_valid               ; the end of the chain?
  bcs @end
  jsr fat_entry
  bcs @done
  lda fat_cluster                 ; fat_free_from = fat_cluster if that's less
  cmp fat_free_from
  lda fat_cluster + 1
  sbc fat_free_from + 1
  bcs @not_less
  lda fat_cluster
  sta fat_free_from
  lda fat_cluster + 1
  sta fat_free_from + 1
@not_less:
  lda (sd_ptr)                    ; the next cluster...
  sta fat_cluster
  ldy #1
  lda (sd_ptr),y
  sta fat_cluster + 1
  lda #0                          ; ...and this one is free
  sta (sd_ptr)
  sta (sd_ptr),y
  sty fat_dirty
  bra @next
@end:
  jmp fat_flush
@done:
  rts

; Carry clear if fat_cluster is a data cluster of this card.
cluster_valid:
  lda fat_cluster + 1             ; 0 and 1 aren't
  bne @not_low
  lda fat_cluster
  cmp #2
  bcc @no
@not_low:
  lda fat_cluster                 ; carry set if fat_cluster >= fat_end
  cmp fat_end
  lda fat_cluster + 1
  sbc fat_end + 1
  rts
@no:
  sec
  rts

; fat_flush: write the changed FAT block, if there is one, to every copy of
; the FAT. Keeps io_block_id. Out: carry set = A is SD_ERR_WRITE.
fat_flush:
  lda fat_dirty
  bne @write
  clc
  rts
@write:
  stz fat_dirty
  COPY32 io_block_id, flush_id
  COPY32 io_loaded, io_block_id
  COPY32 io_loaded, flush_block
  lda fat_copies
  sta flush_left
@copy:
  jsr sd_write_single_block
  bcs @done
  ADD32_16 io_block_id, fat_size  ; the same block in the next copy
  dec flush_left
  bne @copy
  COPY32 flush_block, io_loaded   ; io_buffer still holds FAT 1's block
  clc
@done:
  php
  pha
  COPY32 flush_id, io_block_id
  pla
  plp
  rts

; cluster_clear: fill cluster fat_cluster with zeros.
cluster_clear:
  jsr cluster_to_block
  stz io_loaded_ok
  ldx #0
@zero:
  stz io_buffer,x
  stz io_buffer + 256,x
  inx
  bne @zero
  lda fat_spc
  sta clear_left
@block:
  jsr sd_write_single_block
  bcs @done
  lda #1
  ADD32_A io_block_id
  dec clear_left
  bne @block
  clc
@done:
  rts


;==============================================================================
;  Printing io_buffer (with the routines of ../utils/console.s)
;==============================================================================

;------------------------------------------------------------------------------
; print_io_text: print the first file_bytes bytes of io_buffer as text (what
; file_read just read). Any line ending gives a new line.
;------------------------------------------------------------------------------
print_io_text:
  lda file_bytes
  sta text_len
  lda file_bytes + 1
  sta text_len + 1
  lda #<io_buffer
  ldx #>io_buffer
  jmp print_text

;------------------------------------------------------------------------------
; print_io_buffer: hex dump of all 512 bytes of io_buffer, 16 to a line.
;------------------------------------------------------------------------------
print_io_buffer:
  lda #<io_buffer
  ldx #>io_buffer
  ldy #32                         ; 32 lines of 16 bytes
  jmp print_hex_dump


.segment "RODATA"

; Characters that can't be in an 8.3 name.
bad_name_chars: .byte $22, "*+,./:;<=>?[", $5C, "]|"
BAD_CHARS = * - bad_name_chars
