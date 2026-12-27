; video_steps.s - tests the Pico video chip one feature at a time.
;
; Load at $0400 and run it (emulator: Load binary..., address 0400, set PC).
; Each step stays on screen until a key is pressed (keyboard or serial):
;   0. this list, in console mode
;   1. an 8bpp bitmap of 20 vertical colour bands (a lost byte shows as
;      a step in every band edge below it)
;   2. the text layer: every character, then three sentences
;   3. the ground tile layer (grass, pillars, bricks), not moving
;   4. the copper sky fade on its own
;   5. 16 ball sprites in a grid, not moving
;   6. all of it together, the balls moving; then back to step 0.
;
; Each still step writes a fixed number of bytes, which the card's USB
; debug report counts. Keys are polled (see wait_key).
;
; Frame timing (step 6): interrupts stay disabled (SEI). WAI still wakes up on /IRQ,
; so "WAI, then acknowledge" waits for the next vertical blank without the
; boot ROM's IRQ handler (which only knows the keyboard) ever running.
; The VIA's interrupts are turned off so the keyboard can't wake WAI early.

.setcpu "65C02"

; ---------------------------------------------------------------- hardware

VID_CONSOLE = $8800             ; text console (ASCII + escape codes)
VID_ADDR    = $8801             ; video address: write bank, high, low
VID_DATA    = $8802             ; write a byte, address += 1
VID_ACK     = $8803             ; clear pending interrupt bits
VIA_IER     = $800E

IRQ_VBLANK  = $01

; Video address space
PAL         = $1F000            ; 256 x 2 bytes: $0RGB little-endian
SPR         = $1F200            ; 64 sprites x 8 bytes
CTRL        = $1F400            ; control registers
LAYER0      = CTRL + $10
LAYER1      = CTRL + $20

; Where this program puts things in video memory
BG_TILES    = $00000            ; 4 tiles for the ground layer
FONT_TILES  = $02000            ; 96 characters, 8x8 4bpp
MAP0        = $04000            ; ground layer map, 64x32 entries
MAP1        = $05000            ; text layer map, 64x32 entries
BALL        = $06000            ; 16x16 4bpp ball
COPPER      = $07000            ; copper list
BITMAP      = $08000            ; 320x240 8bpp bitmap (76,800 bytes)

BACKDROP_COLOUR = 250           ; palette entry the copper turns into a sky
NUM_BALLS   = 16
SCENE_FRAMES = 600              ; about 10 seconds
CYCLE_FIRST = 144               ; palette entries 144-255 cycle in the bitmap scene
CYCLE_COUNT = 112

; ---------------------------------------------------------------- zero page

ptr         = $80               ; 2 bytes
cnt         = $82               ; 2 bytes
tmp         = $84
tmp2        = $85
frames      = $86               ; 2 bytes
phase       = $88
col         = $89
row         = $8A
bankhi      = $8B               ; palette bank << 4, for map entries
val         = $8C
scroll      = $8D               ; 2 bytes
rowv        = $8F

; ---------------------------------------------------------------- macros

; Point the video address at a constant.
.macro VADDR addr
        lda #^(addr)
        sta VID_ADDR
        lda #>(addr)
        sta VID_ADDR
        lda #<(addr)
        sta VID_ADDR
.endmacro

; Point ptr and cnt at a table, for vcopy.
.macro SRC table, length
        lda #<(table)
        sta ptr
        lda #>(table)
        sta ptr+1
        lda #<(length)
        sta cnt
        lda #>(length)
        sta cnt+1
.endmacro

; Write a constant byte to the current video address.
.macro VPUT value
        lda #(value)
        sta VID_DATA
.endmacro

; One row of an 8-pixel 4bpp tile (low nibble = left pixel).
.macro ROW8 p0, p1, p2, p3, p4, p5, p6, p7
        .byte (p1 << 4) | p0, (p3 << 4) | p2, (p5 << 4) | p4, (p7 << 4) | p6
.endmacro

; ---------------------------------------------------------------- program
; ---------------------------------------------------------------- program

VIA_PORTA   = $8001
VIA_IFR     = $800D
ACIA_DATA   = $8400
ACIA_STATUS = $8401
KEY_FLAGS   = $02               ; VIA IFR: CA1 (the keyboard's clock)

.segment "CODE"
start:
        sei
        cld
        ldx #$ff
        txs
        lda #$7f                ; VIA: disable every interrupt source
        sta VIA_IER

restart:
        ; ---- 0. intro, in console mode
        VADDR CTRL              ; MODE 0, BACKDROP 0, no interrupts,
        SRC console_ctrl, 9     ; copper off, sprites off
        jsr vcopy
        VADDR PAL               ; the console's colours (the steps change them)
        SRC console_palette, 32
        jsr vcopy
        SRC intro_text, 0
        jsr print
        jsr wait_key

        ; ---- 1. bitmap: vertical bands
        jsr mode1_blank
        VADDR PAL + 2           ; palette entries 1-16: the band colours
        SRC band_palette, 32
        jsr vcopy
        VADDR LAYER0
        SRC bitmap_cfg, 11
        jsr vcopy
        jsr draw_bands
        jsr wait_key

        ; ---- 2. text
        jsr mode1_blank
        jsr text_colours
        jsr expand_font
        jsr clear_text
        jsr charset_text
        VADDR LAYER1
        SRC layer1_cfg, 12
        jsr vcopy
        jsr wait_key

        ; ---- 3. tiles: the ground layer, still
        jsr mode1_blank
        VADDR PAL + 64 * 2
        SRC scene_palette, scene_palette_end - scene_palette
        jsr vcopy
        VADDR BG_TILES
        SRC bg_tiles, bg_tiles_end - bg_tiles
        jsr vcopy
        jsr build_ground_map
        VADDR LAYER0
        SRC layer0_cfg, 12
        jsr vcopy
        jsr wait_key

        ; ---- 4. copper: the sky fade alone
        jsr mode1_blank
        jsr build_copper
        VADDR CTRL + 1          ; BACKDROP = the copper's colour
        VPUT BACKDROP_COLOUR
        VADDR CTRL + 4          ; COPPER_CTRL on, COPPER_ADDR
        SRC copper_on, 4
        jsr vcopy
        jsr wait_key

        ; ---- 5. sprites: 16 balls in a grid, still
        jsr mode1_blank
        VADDR BALL
        SRC ball, 128
        jsr vcopy
        jsr grid_balls
        jsr update_balls        ; speeds are 0: just writes the sprite table
        VADDR CTRL + 8          ; SPRITE_CTRL on
        VPUT 1
        jsr wait_key

        ; ---- 6. everything together, the balls moving
        VADDR CTRL + 1          ; BACKDROP = the copper's colour
        VPUT BACKDROP_COLOUR
        VADDR CTRL + 4          ; copper on
        SRC copper_on, 4
        jsr vcopy
        VADDR LAYER0
        SRC layer0_cfg, 12
        jsr vcopy
        VADDR LAYER1
        SRC layer1_cfg, 12
        jsr vcopy
        VADDR CTRL + 2          ; vblank interrupt on, for wait_frame
        VPUT IRQ_VBLANK
        lda #$ff
        sta VID_ACK
        jsr init_balls
@move:  jsr wait_frame
        jsr update_balls
        jsr key_pressed
        bcc @move
        jsr key_done
        jmp restart

; Mode 1 with nothing on: both layers off, copper off, sprites off, no
; interrupts, backdrop = palette entry 0 (dark blue).
mode1_blank:
        VADDR CTRL
        SRC blank_ctrl, 9
        jsr vcopy
        VADDR LAYER0            ; CONFIG = 0: off
        VPUT 0
        VADDR LAYER1
        VPUT 0
        VADDR PAL               ; entry 0: dark blue
        VPUT $04
        VPUT $00
        rts

; 320x240 8bpp bitmap: 20 bands 16 pixels wide, colours 1-16 then 1-4.
; Every row is the same, so one lost byte makes every band edge below it
; step one pixel to the left.
draw_bands:
        VADDR BITMAP
        lda #240
        sta row
@row:   lda #1
        sta val
        lda #20
        sta col
@band:  lda val
        ldx #16
@px:    sta VID_DATA
        dex
        bne @px
        inc val
        lda val
        cmp #17
        bne :+
        lda #1
        sta val
:       dec col
        bne @band
        dec row
        bne @row
        rts

; The text screen: every character, then a sentence, in three colours.
charset_text:
        ; characters 32-127 as rows of 32 (they are tiles 0-95)
        lda #0
        sta val                 ; tile number
        lda #2
        sta row
@line:  jsr text_pos            ; row, column 4
        ldx #32
@ch:    lda val
        sta VID_DATA
        VPUT $10                ; bank 1: white
        inc val
        dex
        bne @ch
        inc row
        inc row
        lda row
        cmp #8
        bne @line
        SRC sentence1, 0
        lda #11
        ldx #4
        ldy #$20                ; yellow
        jsr put_text
        SRC sentence2, 0
        lda #13
        ldx #4
        ldy #$30                ; cyan
        jsr put_text
        SRC sentence3, 0
        lda #16
        ldx #4
        ldy #$10                ; white
        jmp put_text

; Video address = text map, row `row`, column 4.
text_pos:
        lda row
        lsr a
        tax
        lda #0
        ror a
        ora #4 * 2
        stz VID_ADDR
        pha
        txa
        clc
        adc #>MAP1
        sta VID_ADDR
        pla
        sta VID_ADDR
        rts

; Balls in a 4x4 grid, not moving.
grid_balls:
        ldx #0
@b:     txa
        and #3
        tay
        lda grid_x,y
        sta sx_lo,x
        stz sx_hi,x
        txa
        lsr a
        lsr a
        tay
        lda grid_y,y
        sta sy,x
        stz dx,x
        stz dy,x
        inx
        cpx #NUM_BALLS
        bne @b
        rts

grid_x: .byte 40, 104, 168, 232
grid_y: .byte 32, 80, 128, 176

; Print the zero-terminated string at ptr to the console.
print:  ldy #0
@next:  lda (ptr),y
        beq @done
        sta VID_CONSOLE
        iny
        bne @next
        inc ptr+1
        bra @next
@done:  rts

; ---------------------------------------------------------------- keys
;
; Interrupts stay off, so the keyboard is polled: its strobe sets CA1 or
; CB1 in the VIA's interrupt flags even with the interrupt disabled.

; Wait for a key (keyboard or serial).
wait_key:
        jsr key_flush
@w:     jsr key_pressed
        bcc @w
key_done:
        ; Let the rest of the key's bits arrive, and the key come up again:
        ; until the keyboard is quiet for half a second. Then drop them.
        lda #3
        sta key_wait
        ldx #0
        ldy #0
@d:     dex
        bne @d
        lda VIA_IFR
        and #KEY_FLAGS
        bne key_more
        dey
        bne @d
        dec key_wait
        bne @d
        jmp key_flush
key_more:
        lda VIA_PORTA           ; (clears the flag)
        bra key_done
key_wait:
        .byte 0

; Carry set if a key is waiting; it is read and acknowledged.
key_pressed:
        lda VIA_IFR
        and #KEY_FLAGS
        bne @via
        lda ACIA_STATUS
        and #$08
        beq @none
        lda ACIA_DATA
        sec
        rts
@via:   lda VIA_PORTA
        lda #KEY_FLAGS
        sta VIA_IFR
        sec
        rts
@none:  clc
        rts

; Drop any key already waiting.
key_flush:
        jsr key_pressed
        bcs key_flush
        rts


; ================================================================ shared with video_test.s

; Text colours: colour 15 of banks 1, 2, 3 = white, yellow, cyan.
text_colours:
        lda #31
        ldx #$ff
        ldy #$0f
        jsr pal_set
        lda #47
        ldx #$f0
        ldy #$0f
        jsr pal_set
        lda #63
        ldx #$ff
        ldy #$00
        jmp pal_set

; Ground layer map, written in order: 32 rows of 64 entries.
; Rows 0-14 empty, pillars on rows 15-18 every 8 columns, grass on row 19,
; bricks on rows 20-29, empty below.
build_ground_map:
        VADDR MAP0
        stz row
@row:   stz col
@col:   lda #0                  ; tile 0 = empty
        ldx row
        cpx #30
        bcs @put
        cpx #20
        bcs @brick
        cpx #19
        beq @grass
        cpx #15
        bcc @put
        lda col
        and #7
        cmp #3
        bne @empty
        lda #3                  ; pillar
        bra @put
@empty: lda #0
        bra @put
@grass: lda #2
        bra @put
@brick: lda #1
@put:   sta VID_DATA            ; tile number
        lda #$40                ; palette bank 4
        sta VID_DATA
        inc col
        lda col
        cmp #64
        bne @col
        inc row
        lda row
        cmp #32
        bne @row
        rts

; Copper list: lines 0-151 set palette entry BACKDROP_COLOUR to a sky
; gradient (two writes a line). Lines 16-24 also set layer 1's HSCROLL low
; byte (video_test animates it; here it stays 0).
SKY_LINES   = 152
WAVE_FIRST  = 16
WAVE_LINES  = 8
PAL_OFF     = BACKDROP_COLOUR * 2           ; copper offsets are from $1F000
HSCROLL1_OFF = $400 + $20 + 7

build_copper:
        VADDR COPPER
        stz row
@line:  ; red = min(line/8, 15), green = line/16, blue = 15 - line/16
        lda row
        lsr a
        lsr a
        lsr a
        cmp #16
        bcc :+
        lda #15
:       sta tmp2                ; red
        lda row
        lsr a
        lsr a
        lsr a
        lsr a
        sta tmp                 ; line / 16
        asl a
        asl a
        asl a
        asl a                   ; green << 4
        sta val
        lda #15
        sec
        sbc tmp                 ; blue
        ora val
        sta val                 ; G<<4 | B
        ; entry: line, offset, value (low byte of the colour)
        lda row
        sta VID_DATA
        VPUT <PAL_OFF
        VPUT >PAL_OFF
        lda val
        sta VID_DATA
        ; entry: line, offset + 1, red
        lda row
        sta VID_DATA
        VPUT <(PAL_OFF + 1)
        VPUT >(PAL_OFF + 1)
        lda tmp2
        sta VID_DATA
        ; lines 16-24: layer 1 HSCROLL low byte = 0
        lda row
        cmp #WAVE_FIRST
        bcc @next
        cmp #WAVE_FIRST + WAVE_LINES + 1
        bcs @next
        sta VID_DATA
        VPUT <HSCROLL1_OFF
        VPUT >HSCROLL1_OFF
        VPUT 0
@next:  inc row
        lda row
        cmp #SKY_LINES
        bne @line
        VPUT 255                ; end of list
        rts

; Rewrite the value bytes of the wave entries: line 16 + k gets
; sine[(phase + 2k) & 15]. Each of those lines has three 4-byte entries.
WAVE_VALUE0 = COPPER + WAVE_FIRST * 8 + 8 + 3

; Fill the text layer's map with tile 0 (a space).
clear_text:
        VADDR MAP1
        lda #<4096
        sta cnt
        lda #>4096
        sta cnt+1
        lda #0
        jmp vfill

; Write the string at ptr to the text layer.
; A = row, X = column, Y = palette bank << 4.
put_text:
        sty bankhi
        stx col
        lsr a                   ; row / 2, carry = row odd
        tax
        lda #0
        ror a                   ; $80 for odd rows
        sta tmp
        lda col
        asl a
        clc
        adc tmp
        sta tmp                 ; low byte of (row*64 + col)*2
        stz VID_ADDR            ; bank 0
        txa
        clc
        adc #>MAP1
        sta VID_ADDR
        lda tmp
        sta VID_ADDR
        ldy #0
@char:  lda (ptr),y
        beq @done
        sec
        sbc #32                 ; the font starts at the space
        sta VID_DATA
        lda bankhi
        sta VID_DATA
        iny
        bra @char
@done:  rts

; Expand the 1-bit font (8 bytes a character) into 4bpp tiles: each pair of
; bits becomes one byte, a set bit becomes colour 15.
expand_font:
        VADDR FONT_TILES
        SRC font, 96 * 8
@byte:  lda (ptr)
        sta tmp
        ldx #4
@pair:  lda #0
        asl tmp
        rol a
        asl tmp
        rol a                   ; A = left bit << 1 | right bit
        tay
        lda pair_bytes,y
        sta VID_DATA
        dex
        bne @pair
        inc ptr
        bne :+
        inc ptr+1
:       jsr dec_cnt
        bne @byte
        rts

pair_bytes: .byte $00, $F0, $0F, $FF

; ================================================================ balls

init_balls:
        ldx #0
@b:     lda ball_x_lo,x
        sta sx_lo,x
        lda ball_x_hi,x
        sta sx_hi,x
        lda ball_y,x
        sta sy,x
        lda ball_dx,x
        sta dx,x
        lda ball_dy,x
        sta dy,x
        inx
        cpx #NUM_BALLS
        bne @b
        rts

; Move every ball, bounce off the edges (x 0-304, y 0-224) and write the
; whole sprite table for them.
update_balls:
        ldx #0
@move:  ; x += dx (16-bit, dx sign-extended)
        ldy #0
        lda dx,x
        bpl :+
        dey
:       clc
        adc sx_lo,x
        sta sx_lo,x
        tya
        adc sx_hi,x
        sta sx_hi,x
        bmi @left               ; went below 0
        beq @ydir               ; 0-255 is fine
        lda sx_lo,x
        cmp #<304
        bcc @ydir
        lda #<304               ; past the right edge
        sta sx_lo,x
        lda #>304
        sta sx_hi,x
        bra @flipx
@left:  stz sx_lo,x
        stz sx_hi,x
@flipx: lda dx,x
        eor #$ff
        inc a
        sta dx,x
@ydir:  ; y += dy (8-bit; 0-224 on screen)
        lda sy,x
        clc
        adc dy,x
        sta sy,x
        cmp #225
        bcc @next
        cmp #240                ; 240-255: went below 0
        bcs @top
        lda #224
        bra @sety
@top:   lda #0
@sety:  sta sy,x
        lda dy,x
        eor #$ff
        inc a
        sta dy,x
@next:  inx
        cpx #NUM_BALLS
        bne @move

        VADDR SPR
        ldx #0
@w:     lda sx_lo,x
        sta VID_DATA
        lda sx_hi,x
        sta VID_DATA
        lda sy,x
        sta VID_DATA
        VPUT 0                  ; y high byte
        VPUT <(BALL / 32)
        VPUT >(BALL / 32)
        lda ball_attr,x
        sta VID_DATA
        lda ball_bank,x
        sta VID_DATA
        inx
        cpx #NUM_BALLS
        bne @w
        rts

; ================================================================ helpers

; Wait for the next vertical blank, then acknowledge it.
wait_frame:
        wai
        lda #IRQ_VBLANK
        sta VID_ACK
        rts

; Wait X frames.
wait_frames:
        phx
        jsr wait_frame
        plx
        dex
        bne wait_frames
        rts

; frames -= 1; Z set when it reaches 0.
count_frame:
        lda frames
        bne :+
        dec frames+1
:       dec frames
        lda frames
        ora frames+1
        rts

; cnt -= 1; Z set when it reaches 0.
dec_cnt:
        lda cnt
        bne :+
        dec cnt+1
:       dec cnt
        lda cnt
        ora cnt+1
        rts

; Copy cnt bytes from ptr to the video address.
vcopy:  lda (ptr)
        sta VID_DATA
        inc ptr
        bne :+
        inc ptr+1
:       jsr dec_cnt
        bne vcopy
        rts

; Write A to cnt bytes at the video address.
vfill:  sta val
@f:     lda val
        sta VID_DATA
        jsr dec_cnt
        bne @f
        rts

; Set palette entry A to X (G << 4 | B) and Y (red).
pal_set:
        sta tmp
        lda #^PAL
        sta VID_ADDR
        lda tmp
        asl a                   ; carry = bit 7 of the entry number
        lda #>PAL
        adc #0
        sta VID_ADDR
        lda tmp
        asl a
        sta VID_ADDR
        stx VID_DATA
        sty VID_DATA
        rts

; ================================================================ data

.segment "RODATA"

intro_text:
        .byte $1B, "[44m", $1B, "[37m", $1B, "[2J", $1B, "[H"
        .byte $0D, $0A, "  VIDEO STEPS: one feature at a time", $0D, $0A, $0D, $0A
        .byte "  Each step stays still until you press a key:", $0D, $0A, $0D, $0A
        .byte "    1. bitmap: 20 vertical colour bands, all straight", $0D, $0A
        .byte "    2. text: every character, and three sentences", $0D, $0A
        .byte "    3. tiles: grass, pillars and a brick wall", $0D, $0A
        .byte "    4. copper: blue at the top, purple, then orange", $0D, $0A
        .byte "    5. sprites: 16 balls in a 4 x 4 grid", $0D, $0A
        .byte "    6. everything, with the balls moving", $0D, $0A
        .byte "    then back to this page.", $0D, $0A, $0D, $0A
        .byte "  Press a key for step 1.", $0D, $0A
        .byte 0

; The console's 16 standard colours (palette entries 0-15, as at power-on):
; black, red, green, yellow, blue, magenta, cyan, white, then the bright ones.
console_palette:
        .byte $00, $00, $00, $0C, $C0, $00, $C0, $0C, $0C, $00, $0C, $0C, $CC, $00, $CC, $0C
        .byte $88, $08, $00, $0F, $F0, $00, $F0, $0F, $8F, $00, $0F, $0F, $FF, $00, $FF, $0F

console_ctrl:                           ; MODE 0, nothing else on
        .byte 0, 0, 0, 0, 0, 0, 0, 0, 0
blank_ctrl:                             ; MODE 1, nothing else on
        .byte 1, 0, 0, 0, 0, 0, 0, 0, 0
copper_on:                              ; COPPER_CTRL on, COPPER_ADDR
        .byte 1, <COPPER, >COPPER, ^COPPER

; Palette entries 1-16 for the bitmap bands: G<<4|B, R.
band_palette:
        .byte $00,$0F, $F0,$0F, $F0,$00, $0F,$00, $0F,$0F, $FF,$00, $80,$0F, $FF,$0F
        .byte $00,$08, $80,$08, $80,$00, $08,$00, $08,$08, $88,$00, $44,$04, $00,$00

sentence1:  .byte "THE QUICK BROWN FOX JUMPS", 0
sentence2:  .byte "over the lazy dog 0123456789", 0
sentence3:  .byte "Pack my box with five dozen jugs!", 0

; CONFIG, MAP_ADDR (3), TILE_ADDR (3), HSCROLL (2), VSCROLL (2), BITMAP_BANK

layer0_cfg:
        .byte $11, <MAP0, >MAP0, ^MAP0, <BG_TILES, >BG_TILES, ^BG_TILES, 0, 0, 0, 0, 0
layer1_cfg:
        .byte $11, <MAP1, >MAP1, ^MAP1, <FONT_TILES, >FONT_TILES, ^FONT_TILES, 0, 0, 0, 0, 0
bitmap_cfg:
        .byte $05, 0, 0, 0, <BITMAP, >BITMAP, ^BITMAP, 0, 0, 0, 0

; Palette entries 64-143, two bytes each: G<<4|B, R.
.macro RGB c
        .byte <(c), >(c)
.endmacro
scene_palette:
        ; bank 4: ground. 1 brick, 2 light brick, 3 mortar, 4 grass,
        ; 5 light grass, 6 soil, 7 stone, 8 light stone
        RGB $000
        RGB $831
        RGB $B53
        RGB $666
        RGB $2A2
        RGB $5D4
        RGB $542
        RGB $889
        RGB $CCD
        RGB $000
        RGB $000
        RGB $000
        RGB $000
        RGB $000
        RGB $000
        RGB $000
        ; banks 5-8: balls, colours 1-4 from dark rim to highlight
        RGB $000
        RGB $600
        RGB $C11
        RGB $F55
        RGB $FDD
        .res 22, 0
        RGB $000
        RGB $040
        RGB $1B1
        RGB $5F5
        RGB $DFD
        .res 22, 0
        RGB $000
        RGB $006
        RGB $22D
        RGB $66F
        RGB $DDF
        .res 22, 0
        RGB $000
        RGB $640
        RGB $CA1
        RGB $FE5
        RGB $FFD
        .res 22, 0
scene_palette_end:

bg_tiles:
        ; tile 0: empty
        .res 32, 0
        ; tile 1: bricks
        ROW8 3,3,3,3,3,3,3,3
        ROW8 1,1,1,3,1,1,1,1
        ROW8 2,1,1,3,1,1,2,1
        ROW8 1,1,1,3,1,1,1,1
        ROW8 3,3,3,3,3,3,3,3
        ROW8 1,1,1,1,1,1,3,1
        ROW8 1,2,1,1,1,1,3,1
        ROW8 1,1,1,1,2,1,3,1
        ; tile 2: grass on soil
        ROW8 0,5,0,0,0,5,0,0
        ROW8 5,4,0,5,0,4,5,0
        ROW8 4,4,5,4,4,4,4,5
        ROW8 4,4,4,4,4,4,4,4
        ROW8 4,6,4,4,4,4,6,4
        ROW8 6,6,6,4,6,6,6,6
        ROW8 6,6,6,6,6,6,6,6
        ROW8 3,3,3,3,3,3,3,3
        ; tile 3: stone pillar
        ROW8 0,3,7,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,8,7,7,7,3,0
        ROW8 0,3,7,7,7,7,3,0
bg_tiles_end:

; 16x16 4bpp: 1 rim, 2 mid, 3 light, 4 highlight
ball:
        .byte $00, $00, $00, $10, $01, $00, $00, $00   ; .......11.......
        .byte $00, $00, $11, $11, $11, $11, $00, $00   ; ....11111111....
        .byte $00, $10, $31, $33, $22, $12, $01, $00   ; ...1133322211...
        .byte $00, $31, $33, $33, $23, $22, $12, $00   ; ..133333322221..
        .byte $10, $31, $44, $34, $33, $22, $12, $01   ; .11344433322211.
        .byte $10, $33, $44, $34, $33, $22, $22, $01   ; .13344433322221.
        .byte $10, $33, $44, $34, $33, $22, $22, $01   ; .13344433322221.
        .byte $11, $33, $33, $33, $23, $22, $22, $11   ; 1133333332222211
        .byte $11, $32, $33, $33, $22, $22, $22, $11   ; 1123333322222211
        .byte $10, $22, $33, $23, $22, $22, $22, $01   ; .12233322222221.
        .byte $10, $22, $22, $22, $22, $22, $22, $01   ; .12222222222221.
        .byte $10, $21, $22, $22, $22, $22, $12, $01   ; .11222222222211.
        .byte $00, $21, $22, $22, $22, $22, $12, $00   ; ..122222222221..
        .byte $00, $10, $21, $22, $22, $12, $01, $00   ; ...1122222211...
        .byte $00, $00, $11, $11, $11, $11, $00, $00   ; ....11111111....
        .byte $00, $00, $00, $10, $01, $00, $00, $00   ; .......11.......

; Starting positions and speeds
ball_x_lo:  .byte <4, <23, <42, <61, <80, <99, <118, <137, <156, <175, <194, <213, <232, <251, <270, <289
ball_x_hi:  .byte >4, >23, >42, >61, >80, >99, >118, >137, >156, >175, >194, >213, >232, >251, >270, >289
ball_y:     .byte 20, 120, 60, 180, 100, 30, 200, 140, 80, 10, 160, 50, 210, 90, 130, 40
ball_dx:    .byte 1, <-1, 2, <-2, 1, <-1, 2, <-2, <-1, 1, <-2, 2, <-1, 1, <-2, 2
ball_dy:    .byte 2, 1, <-1, <-2, <-2, 2, 1, <-1, 1, <-2, 2, <-1, <-1, 2, <-2, 1
; 16x16 ($05); balls 0-7 in front of everything ($C0), 8-15 between the
; layers ($80, behind the text); odd balls flipped ($10)
ball_attr:  .byte $C5, $D5, $C5, $D5, $C5, $D5, $C5, $D5
            .byte $85, $95, $85, $95, $85, $95, $85, $95
ball_bank:  .byte $50, $60, $70, $80, $50, $60, $70, $80
            .byte $50, $60, $70, $80, $50, $60, $70, $80

sine:       .byte 4, 5, 7, 8, 8, 8, 7, 5, 4, 3, 1, 0, 0, 0, 1, 3

title_text: .byte "      ~ 6502 PICO VIDEO CHIP ~", 0
info1_text: .byte "320x240, 4096 colours, 64 sprites", 0
info2_text: .byte "Copper sky, wavy title, scrolling", 0
info3_text: .byte "tiles. Balls 0-7 fly over the text.", 0
bitmap_title: .byte "BITMAP MODE: 256 colours at once", 0
bitmap_info:  .byte "drawn by the 6502, palette cycling", 0

; 112 colours around the colour wheel, for palette cycling
rainbow:
        .byte $00,$0F, $10,$0F, $20,$0F, $20,$0F, $30,$0F, $40,$0F, $50,$0F, $60,$0F
        .byte $60,$0F, $70,$0F, $80,$0F, $90,$0F, $A0,$0F, $A0,$0F, $B0,$0F, $C0,$0F
        .byte $D0,$0F, $E0,$0F, $E0,$0F, $F0,$0F, $F0,$0E, $F0,$0D, $F0,$0C, $F0,$0C
        .byte $F0,$0B, $F0,$0A, $F0,$09, $F0,$08, $F0,$08, $F0,$07, $F0,$06, $F0,$05
        .byte $F0,$04, $F0,$03, $F0,$03, $F0,$02, $F0,$01, $F0,$00, $F1,$00, $F1,$00
        .byte $F2,$00, $F3,$00, $F4,$00, $F5,$00, $F5,$00, $F6,$00, $F7,$00, $F8,$00
        .byte $F9,$00, $F9,$00, $FA,$00, $FB,$00, $FC,$00, $FD,$00, $FD,$00, $FE,$00
        .byte $FF,$00, $EF,$00, $DF,$00, $DF,$00, $CF,$00, $BF,$00, $AF,$00, $9F,$00
        .byte $9F,$00, $8F,$00, $7F,$00, $6F,$00, $5F,$00, $5F,$00, $4F,$00, $3F,$00
        .byte $2F,$00, $1F,$00, $1F,$00, $0F,$00, $0F,$01, $0F,$02, $0F,$03, $0F,$03
        .byte $0F,$04, $0F,$05, $0F,$06, $0F,$07, $0F,$08, $0F,$08, $0F,$09, $0F,$0A
        .byte $0F,$0B, $0F,$0C, $0F,$0C, $0F,$0D, $0F,$0E, $0F,$0F, $0E,$0F, $0E,$0F
        .byte $0D,$0F, $0C,$0F, $0B,$0F, $0A,$0F, $0A,$0F, $09,$0F, $08,$0F, $07,$0F
        .byte $06,$0F, $06,$0F, $05,$0F, $04,$0F, $03,$0F, $02,$0F, $02,$0F, $01,$0F

; 8x8 font, space to '~' plus a block (Troy Schrapel's HBC-56, MIT)
font:
.include "../boot/hardware/font.s"

.segment "BSS"
sx_lo:  .res NUM_BALLS
sx_hi:  .res NUM_BALLS
sy:     .res NUM_BALLS
dx:     .res NUM_BALLS
dy:     .res NUM_BALLS
