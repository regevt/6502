.setcpu "65C02"
;==============================================================================
;  SD.s -- SD card and FAT16 library
;==============================================================================
;
;  Reads (and writes single blocks of) an SD card on VIA port A, and reads the
;  files and folders of a FAT16 card. Assembled on its own into hardware.lib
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
;  fat_name       256 bytes   its name, zero-ended: the long name if it has
;                             one, else "NAME.EXT"
;  fat_short      13 bytes    its 8.3 name, zero-ended: "NAME.EXT"
;  dir_entry      32 bytes    the whole directory entry (table below)
;  file_attr      1 byte      its attributes (dir_entry + 11)
;  file_cluster   2 bytes     its first cluster (dir_entry + 26)
;  file_size      4 bytes     its size in bytes, low byte first (dir_entry + 28)
;
;  After file_read:
;  file_bytes     2 bytes     how many bytes of io_buffer belong to the file:
;                             512, or less in the file's last block
;
;  The fat_ routines keep the last block they read in io_buffer and don't read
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

.import VIA_DDRA, VIA_PORTA
.import print_text, text_len, print_hex_dump   ; ../utils/console.s

; The card, block by block
.export sd_init, via_setup, sd_reset
.export sd_read_single_block, sd_write_single_block
.export io_buffer, io_block_id, sd_is_sdhc

; FAT16 files and folders
.export fat_mount, fat_fat_block, fat_root_block, fat_data_block, fat_spc
.export dir_open_root, dir_open, dir_open_entry, dir_next, fat_find
.export file_open, file_read
.export fat_name, fat_short, dir_entry
.export file_attr, file_cluster, file_size, file_bytes

; Printing io_buffer
.export print_io_text, print_io_buffer

; Results (see the table at the top)
.exportzp SD_END, SD_ERR_NO_CARD, SD_ERR_READ, SD_ERR_WRITE
.exportzp SD_ERR_NOT_FAT16, SD_ERR_NOT_FOUND, SD_ERR_FOLDER, SD_ERR_BAD_CLUSTER

SD_END             = 0
SD_ERR_NO_CARD     = 1
SD_ERR_READ        = 2
SD_ERR_WRITE       = 3
SD_ERR_NOT_FAT16   = 4
SD_ERR_NOT_FOUND   = 5
SD_ERR_FOLDER      = 6
SD_ERR_BAD_CLUSTER = 7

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
fat_cluster:      .res 2    ; cluster number for fat_next_cluster and cluster_to_block

; The open folder
dir_start:        .res 2    ; its first cluster (0: the root folder)
dir_cluster:      .res 2    ; the cluster being read (0: the root folder)
dir_block:        .res 4    ; the block being read
dir_left:         .res 2    ; blocks left in this cluster (or in the root folder)
dir_index:        .res 1    ; the next entry in the block, 0-15
dir_done:         .res 1    ; not 0: the end of the folder was reached

; The entry dir_next found
dir_entry:        .res 32   ; a copy of it
fat_name:         .res 256  ; its name, zero-ended (long name if it has one)
fat_short:        .res 13   ; its 8.3 name, zero-ended
lfn_ok:           .res 1    ; not 0: fat_name holds long-name pieces for the next entry
lfn_piece:        .res 1    ; lfn_collect: byte 0 of the piece
lfn_i:            .res 1    ; lfn_collect: character 0-12 of the piece
lower_flag:       .res 1    ; make_short_name: not 0 = show in lower case
name_char:        .res 1    ; names_match: the character to compare

file_attr    = dir_entry + 11
file_cluster = dir_entry + 26
file_size    = dir_entry + 28

; The open file
file_now:         .res 2    ; the cluster being read
file_bic:         .res 1    ; the next block in that cluster, 0 to spc - 1
file_left:        .res 4    ; bytes not read yet
file_bytes:       .res 2    ; bytes in io_buffer after file_read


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
  sta VIA_PORTA
  lda VIA_DDRA                    ; our three pins are outputs, MISO an input;
  ora #(SD_CS | SD_MOSI | SD_CLK) ; the other pins (the speaker on PA0) stay
  and #<~SD_MISO                  ; as they were
  sta VIA_DDRA
  stz io_loaded_ok                ; io_buffer holds nothing yet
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
  sta VIA_PORTA
  lda #(SD_CS | SD_MOSI | SD_CLK) ; clock high
  sta VIA_PORTA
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
  sta VIA_PORTA                   ; the bit on MOSI, clock low, card selected
  ora #SD_CLK
  sta VIA_PORTA                   ; clock high: the card takes our bit...
  lda VIA_PORTA                   ; ...and we take its bit from MISO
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

  jmp dir_open_root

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
  ; The entry is in block FAT 1 + cluster / 256 ...
  COPY32 fat_fat_block, io_block_id
  lda fat_cluster + 1
  ADD32_A io_block_id
  jsr load_block
  bcs @done

  ; ... at byte (cluster mod 256) * 2: the first half of io_buffer for
  ; clusters 0-127 (mod 256), the second half for 128-255.
  lda fat_cluster
  asl
  tay
  bcs @second_half
  lda io_buffer,y
  sta fat_cluster
  lda io_buffer + 1,y
  sta fat_cluster + 1
  bra @check
@second_half:
  lda io_buffer + 256,y
  sta fat_cluster
  lda io_buffer + 257,y
  sta fat_cluster + 1

@check:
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
  jmp sd_read_single_block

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
; Skips deleted entries, the volume label and long-name pieces (it collects
; those into fat_name).
; Out: carry clear = found one: dir_entry, fat_name, fat_short, file_attr,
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
  lda dir_index                   ; used all 16 entries of this block?
  cmp #16
  bcc @this_block
  jsr dir_next_block
  bcs @stop

@this_block:
  COPY32 dir_block, io_block_id
  jsr load_block
  bcs @stop

  ; sd_ptr = io_buffer + dir_index * 32
  lda dir_index                   ; high byte of dir_index * 32: 0 for
  lsr                             ; entries 0-7, 1 for 8-15 (first, as
  lsr                             ; LSR changes the carry)
  lsr
  sta sd_ptr + 1
  lda dir_index                   ; low byte of dir_index * 32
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
  inc dir_index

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

@long_name_piece:
  jsr lfn_collect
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
; dir_entry and fill in fat_short and fat_name.
entry_found:
  ldy #31
@copy:
  lda (sd_ptr),y
  sta dir_entry,y
  dey
  bpl @copy

  jsr make_short_name
  lda lfn_ok                      ; long-name pieces came before it:
  bne @long_name                  ; fat_name already holds the name
  ldx #0                          ; otherwise fat_name = fat_short
@copy_short:
  lda fat_short,x
  sta fat_name,x
  beq @done
  inx
  bra @copy_short
@long_name:
  stz lfn_ok                      ; used up: the next entry starts afresh
@done:
  rts

; make_short_name: fat_short = "NAME.EXT" from dir_entry, without the
; padding spaces, and no dot if there's no extension.
make_short_name:
  ldx #0                          ; X = position in fat_short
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
  sta fat_short,x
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
  stz fat_short,x
  rts

; Put character A in fat_short at X (in lower case if lower_flag), X + 1.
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
  sta fat_short,x
  inx
  rts

; lfn_collect: sd_ptr points at a long-name piece. Put its 13 characters in
; fat_name at (piece number - 1) * 13, so the pieces end up in order even
; though they come last first.
lfn_collect:
  ldy #0
  lda (sd_ptr),y                  ; piece number, $40 added on the last piece
  sta lfn_piece
  and #$40
  beq @not_first                  ; the last piece is stored first:
  lda #1                          ; it starts a new name
  sta lfn_ok
@not_first:
  lda lfn_ok                      ; a piece without the start of its name:
  beq @done                       ; ignore it

  lda lfn_piece
  and #%00011111                  ; the piece number, 1-20
  beq @bad
  cmp #20                         ; 20 would go past 256 characters
  bcs @bad
  tax                             ; X = (number - 1) * 13
  lda #0
@times13:
  dex
  beq @position
  clc
  adc #13
  bra @times13
@position:
  tax

  stz lfn_i                       ; character 0-12 of this piece
@char:
  ldy lfn_i
  lda lfn_offsets,y               ; where it is in the entry
  tay
  iny
  lda (sd_ptr),y                  ; second byte: 0 for plain letters
  beq @plain
  lda #'?'                        ; é, ü, ... can't be shown
  bra @store
@plain:
  dey
  lda (sd_ptr),y                  ; the letter
@store:
  sta fat_name,x
  inx
  inc lfn_i
  lda lfn_i
  cmp #13
  bne @char

  lda lfn_piece                   ; the last piece: end the name here, in case
  and #$40                        ; it fills all 13 places and has no $0000
  beq @done
  stz fat_name,x
@done:
  rts
@bad:
  stz lfn_ok
  rts

;------------------------------------------------------------------------------
; fat_find: find a file or folder by name in the open folder, from its start.
; In:  A/X = the name, zero-ended (low byte in A). The long name or the 8.3
;      name ("NAME.EXT"); capitals and small letters count the same.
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
  lda #<fat_name                  ; the long name?
  sta sd_ptr
  lda #>fat_name
  sta sd_ptr + 1
  jsr names_match
  bcc @found
  lda #<fat_short                 ; the 8.3 name?
  sta sd_ptr
  lda #>fat_short
  sta sd_ptr + 1
  jsr names_match
  bcs @next
@found:
  clc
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

; Where the 13 characters are in a long-name piece (2 bytes each).
lfn_offsets: .byte 1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30
