; video.inc - names for the graphics card (docs/graphics-card/).
;
;   .include "video.inc"
;
; Needs ca65 with .setcpu "65C02" (the macros use STZ-free code, so a plain
; 6502 works too).

; ---------------------------------------------------------------- 6502 side
VID_CONSOLE  = $8800        ; text console: ASCII and escape codes
VID_ADDR     = $8801        ; video address: write bank, high, low
VID_DATA     = $8802        ; write a byte at the address, address += 1
VID_ACK      = $8803        ; clear the pending interrupt bits set in the value
VIA_IER      = $800E

; ---------------------------------------------------------------- video memory
VRAM         = $00000       ; $00000-$1EFFF: 124 KB for tiles, maps, bitmaps...
PAL          = $1F000       ; palette: 256 entries x 2 bytes
SPR          = $1F200       ; sprite table: 64 sprites x 8 bytes
CTRL         = $1F400       ; control registers

; control registers
REG_MODE        = CTRL + $00    ; 0 console, 1 layers + sprites
REG_BACKDROP    = CTRL + $01    ; palette index behind everything
REG_IRQ_ENABLE  = CTRL + $02    ; bit 0 vblank, bit 1 raster
REG_RASTER_LINE = CTRL + $03    ; 0-239
REG_COPPER_CTRL = CTRL + $04    ; bit 0 on
REG_COPPER_ADDR = CTRL + $05    ; 3 bytes: low, middle, high
REG_SPRITE_CTRL = CTRL + $08    ; bit 0 on
LAYER0          = CTRL + $10
LAYER1          = CTRL + $20

; offsets inside a layer's registers
L_CONFIG      = 0           ; bit 0 on, bits 1-2 type, bits 4-5 width, bits 6-7 height
L_MAP_ADDR    = 1           ; 3 bytes
L_TILE_ADDR   = 4           ; 3 bytes (tiles, or the bitmap)
L_HSCROLL     = 7           ; 2 bytes
L_VSCROLL     = 9           ; 2 bytes
L_BITMAP_BANK = 11          ; 4bpp bitmaps: palette bank 0-15

; L_CONFIG values
LAYER_ON      = $01
LAYER_TILE4   = $00         ; 4bpp tiles
LAYER_TILE8   = $02         ; 8bpp tiles
LAYER_BITMAP8 = $04         ; 8bpp bitmap
LAYER_BITMAP4 = $06         ; 4bpp bitmap
MAP_W32  = $00
MAP_W64  = $10
MAP_W128 = $20
MAP_W256 = $30
MAP_H32  = $00
MAP_H64  = $40
MAP_H128 = $80
MAP_H256 = $C0

; sprite table entry (8 bytes)
S_X       = 0               ; 2 bytes, signed
S_Y       = 2               ; 2 bytes, signed
S_PATTERN = 4               ; 2 bytes: pattern address / 32
S_ATTR    = 6               ; size, flips, depth
S_OPTS    = 7               ; bit 0 8bpp, bits 4-7 palette bank

; S_ATTR values: add one width, one height, flips and one depth
SPR_W8   = $00
SPR_W16  = $01
SPR_W32  = $02
SPR_W64  = $03
SPR_H8   = $00
SPR_H16  = $04
SPR_H32  = $08
SPR_H64  = $0C
SPR_HFLIP = $10
SPR_VFLIP = $20
SPR_OFF     = $00
SPR_BEHIND  = $40           ; behind layer 0
SPR_MIDDLE  = $80           ; between layer 0 and layer 1
SPR_FRONT   = $C0           ; in front of both

; interrupt bits (REG_IRQ_ENABLE, VID_ACK)
IRQ_VBLANK = $01
IRQ_RASTER = $02

; copper: offsets are from $1F000
COP_PAL   = $000            ; + entry * 2
COP_SPR   = $200            ; + sprite * 8
COP_CTRL  = $400            ; + register
COP_END   = 255             ; line number that ends the list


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

; Point the video address at a constant: VADDR PAL + 5 * 2
.macro VADDR addr
        lda #^(addr)
        sta VID_ADDR
        lda #>(addr)
        sta VID_ADDR
        lda #<(addr)
        sta VID_ADDR
.endmacro

; Write a constant byte at the video address: VPUT 42
.macro VPUT value
        lda #(value)
        sta VID_DATA
.endmacro

; Write a constant 16-bit value, low byte first: VPUT16 300
.macro VPUT16 value
        lda #<(value)
        sta VID_DATA
        lda #>(value)
        sta VID_DATA
.endmacro

; Set palette entry `index` to the colour $0RGB: SETPAL 1, $0F80
.macro SETPAL index, rgb
        VADDR PAL + (index) * 2
        VPUT16 rgb
.endmacro

; A palette colour as data: .byte-pair for $0RGB
.macro RGB rgb
        .byte <(rgb), >(rgb)
.endmacro

; One copper entry as data: COPPER line, offset, value
.macro COPPER line, offset, value
        .byte line, <(offset), >(offset), value
.endmacro

; One 8-pixel row of a 4bpp tile or sprite (pixel values 0-15, left first)
.macro ROW8 p0, p1, p2, p3, p4, p5, p6, p7
        .byte (p1 << 4) | p0, (p3 << 4) | p2, (p5 << 4) | p4, (p7 << 4) | p6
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
