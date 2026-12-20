/**
 *
 * HARDWARE CONNECTIONS: see the top of vga_core.c (this file's original
 * JJ6502 wiring no longer applies).
 *
 * RESOURCES USED
 *  CORE 0
 *  - VGA:
 *  -   PIO state machines 0, 1, and 2 on PIO instance 0
 *  -   DMA channels 0-4 (vga, memset, memcpy, isr-copy, frame restart)
 *  -   IRQ 0, 1
 *  -   153.6 kBytes of RAM per pixel color buffer (two buffers on the RP2350, for double buffering)
 *  - PS2:
 *  -   PIO state machine 0 on PIO instance 1
 *  -   IRQ 1
 *  - MEMIN:
 *  -   PIO state machine 1 on PIO instance 1
 *  -   IRQ 0
 *  - CLK:
 *  -   PIO state machine 2 on PIO instance 1
 *
 * CORE 1
 * - SND:
 * -   PWM
 */

#ifndef VGA_CORE_H_
#define VGA_CORE_H_

#include <stdint.h>
#include <stddef.h>
#ifndef HOST_SIM
#include "hardware/pio.h"
#include "hardware/gpio.h"
#include "pico/multicore.h"
#include "pico/platform.h"
#endif // HOST_SIM (SDL simulation supplies these via sim/pico_shim.h)

// TODO: Consider, *gasp* racing the beam!

#if PICO_RP2040
#define VERSION_6502 "Pico Console: v2.0.0"
#else
#define VERSION_6502 "Pico2 Console: v2.0.0"
#endif

// VGA timing constants
#define H_ACTIVE 655        // (active + frontporch - 1) - one cycle delay for mov
#define V_ACTIVE 479        // (active - 1)
#define SCANLINE_ACTIVE 639 // pixels a line - 1 (one 16-bit pixel per OUT)

// Screen width/height/freq
#define SCREENWIDTH 640
#define SCREENHEIGHT 480
#define PIXFREQ   25000000.0f
#define SCANFREQ  50000000.0f   // scanline PIO: two instructions a pixel
#define TV_SCANFREQ 25000000.0f // TV: 12.5 MHz pixels, 640 in 51.2 us

// Wiring: see the top of vga_core.c.
//   COLOR_PIN0..+8: colour, 3 bits each: blue, green, red (blue lowest)
//   HSYNC: VGA horizontal sync, or composite sync in TV mode
//   TV_JUMPER: open (pulled up) = VGA; tied to ground = TV (SCART) output
//   IRQ_PIN: through a BSS138 level-shifter channel to the 6502's /IRQ;
//            driven low = interrupt, released (input) = no interrupt
enum vga_pins {COLOR_PIN0=11, HSYNC=20, VSYNC=21, TV_JUMPER=22, IRQ_PIN=26};

// Output standards. The jumper picks VGA or 50 Hz TV at power-on. 60 Hz TV
// works in the code but has no jumper: set TV_60HZ to 1 to build it.
#define TV_60HZ 0
enum video_out {VIDEO_VGA, VIDEO_TV50, VIDEO_TV60};

// We can only produce 16 (4-bit) colors, so let's give them readable names - usable in main()
enum colors_internal {BLACK_INT, RED_INT, GREEN_INT, YELLOW_INT,
        BLUE_INT, MAGENTA_INT, CYAN_INT, LIGHT_GREY_INT,
        GREY_INT, LIGHT_RED_INT, LIGHT_GREEN_INT, LIGHT_YELLOW_INT,
        LIGHT_BLUE_INT, LIGHT_MAGENTA_INT, LIGHT_CYAN_INT, WHITE_INT,
        TRANSPARENT_INT=0xFF};

// The RGB332 colors that map to the above
enum colors {BLACK=0x00, RED=0xc0, GREEN=0x18, YELLOW=0xd8,
        BLUE=0x03, MAGENTA=0xc3, CYAN=0x1b, LIGHT_GREY=0xdb,
        GREY=0x92, LIGHT_RED=0xe0, LIGHT_GREEN=0x1c, LIGHT_YELLOW=0xfc,
        LIGHT_BLUE=0x13, LIGHT_MAGENTA=0xe3, LIGHT_CYAN=0x1f, WHITE=0xff,
        TRANSPARENT=0xfb};

// color available to ANSI commands
static const char ansi_pallet[] = {
        BLACK_INT, RED_INT, GREEN_INT, YELLOW_INT, BLUE_INT, MAGENTA_INT, CYAN_INT, WHITE_INT
};

// Bit masks for drawPixel routine - RGBIRGBI
// LOW_NIBBLE_MASK: keeps the low nibble (clears high nibble so we can write it)
// HIGH_NIBBLE_MASK: keeps the high nibble (clears low nibble so we can write it)
#define LOW_NIBBLE_MASK  0b00001111
#define HIGH_NIBBLE_MASK 0b11110000
#define ESC 0x1b

#define LSN64 0x0f
#define MSN64 0xf000000000000000

// For drawLine
#define swap(a, b) do { int t = a; a = b; b = t; } while (false)

// For writing text
#define tabspace 4 // number of spaces for a tab

// For accessing the font library
#define pgm_read_byte(addr) (*(const unsigned char *)(addr))

// Sprite
#define SPRITE16_WIDTH 16  // in pixels
#define SPRITE32_WIDTH 32  // "" ""
#define MAXSPRITES 32
typedef struct {
    uint64_t *bitmap[2][2];   // [chunk index][odd/even x-coord variant][row]
    uint64_t *invmask[2][2];  // inverted mask: opaque nibble=0xF, transparent=0x0
    uint64_t *bgrnd[2];
    uint64_t opaque[2][2];    // bit j=1 → row j is fully opaque (supports up to 64 rows)
    short x;
    short y;
    unsigned char height;
    unsigned char width;
    bool bgValid;
} sprite_t;

// Tiles
#define TILE16_WIDTH 16  // in pixels
#define TILE32_WIDTH 32  // "" ""
#define MAXTILES 32
typedef struct {
    uint64_t *bitmap[2][2];  // [chunk index][odd/even x-coord variant][row]
    short x;
    short y;
    unsigned char height;
    unsigned char width;
} tile_t;

// Cursor position
// NOTE: These must be explicitly signed. Plain char is UNSIGNED on
// arm-none-eabi-gcc, which made every "tcurs.x < 0" check dead code and
// let backspace at column 0 wrap to 255 and index past the end of
// terminal[].
typedef struct scrpos {
    signed char x;
    signed char y;
} scrpos;

// Bus input: D0-D7 on GPIO 0-7, write strobe on GPIO 8, A0/A1 on GPIO 9-10.
enum data_pins {BUS_PIN0=0, DREADY=8};

// VGA Core Functions
// Reads the TV jumper; call before initVGA(). No jumper = VGA.
enum video_out videoReadJumpers(void);
void initVGA(enum video_out out);
void conInTask(void);
// Video chip: core 1 runs this forever (pico_6502.c starts it).
void videoCore(void);
// Called once a frame at the start of vertical blank (double buffering, counters).
void vgaVBlank(void);
// The console framebuffer currently shown (packed 4bpp, 320 bytes a row).
const unsigned char *vgaShowBuffer(void);

// Double-buffering API (RP2350 only; no-ops on RP2040)
//
// db_show indexes the buffer scanned out by the PIO DMA; db_draw indexes the
// one the CPU draws into. switchDB() requests a present at the next VBlank.
// Two present strategies are available via setDBSwap():
//
//   Copy mode (DEFAULT): the IRQ handler copies the draw buffer into the show
//   buffer during blanking (~256µs). The draw buffer keeps its contents, so
//   it can be updated incrementally across frames. Best for terminal/sprite
//   workloads that change only part of the screen.
//
//   Swap mode: the IRQ handler flips db_show/db_draw and re-points the pixel
//   DMA at the just-drawn buffer — a zero-copy pointer swap. The draw buffer
//   then holds a two-frames-old image, so callers MUST fully redraw each
//   frame. Best for animation/games that repaint the whole screen; also
//   avoids the copy path's present-completion race (see below).
//
// Recommended animation loop (either mode):
//
//   setDBSwap(true);           // opt into pointer-swap (omit for copy mode)
//   enableDB();                // both buffers start identical
//
//   while (true) {
//       // ... draw next frame into vga_data_array[db_draw] ...
//       switchDB();           // request present at next VBlank
//       waitForVBlank();      // block until the present has completed
//   }
//
// waitForVBlank() blocks until the present has actually completed in BOTH
// modes: in copy mode it returns after the draw→show copy finishes (not when
// it starts), and in swap mode after the pointer flip. So it is safe to draw
// into vga_data_array[db_draw] as soon as it returns. show2drawDB() re-seeds
// the draw buffer from the show buffer if you need a clean base.
void enableDB(void);
void disableDB(void);
void show2drawDB(void);
void switchDB(void);
void waitForVBlank(void);
bool getDBEnabled(void);
bool getDBSwitched(void);
void setDBSwap(bool swap);   // false = copy mode (default), true = pointer swap
bool getDBSwap(void);

// Graphics functions
void drawPixel(int x, int y, unsigned char color, bool colorIsRGB332);
void drawVLine(int x, int y, int h, unsigned char color, bool colorIsRGB332);
void drawHLine(int x, int y, int w, unsigned char color, bool colorIsRGB332);
void drawLine(int x0, int y0, int x1, int y1, unsigned char color, bool colorIsRGB332);
void drawRect(int x, int y, int w, int h, unsigned char color, bool colorIsRGB332);
void drawCircle(int x0, int y0, int r, unsigned char color, bool colorIsRGB332);
// void drawCircleHelper( int x0, int y0, int r, unsigned char cornername, unsigned char color);
void drawFilledCircle(int x0, int y0, int r, unsigned char color, bool colorIsRGB332);
// void fillCircleHelper(int x0, int y0, int r, unsigned char cornername, int delta, unsigned char color);
void drawRoundRect(int x, int y, int w, int h, int r, unsigned char color, bool colorIsRGB332);
void drawFilledRoundRect(int x, int y, int w, int h, int r, unsigned char color, bool colorIsRGB332);
void drawFilledRect(int x, int y, int w, int h, unsigned char color, bool colorIsRGB332);
void drawChar(int x, int y, unsigned char chrx, unsigned char color, char bg, unsigned char size, bool colorIsRGB332);
void setCursor(int x, int y);
void setTextColor(char c);
void setTextColor2(char c, char bg);
void setTextSize(unsigned char s);
void setTextWrap(bool w);
void setCr2Crlf(bool w);
void setLf2Crlf(bool w);
void setFont(char n);
// void tft_write(unsigned char c);
void drawString(unsigned char* str);

void vgaFillScreen(unsigned char color);

void dma_memset(void *dest, uint8_t val, size_t num, bool block);
void dma_memcpy(void *dest, const void *src, size_t num, bool block);

void writeChar(unsigned char chrx); // write the interpreted character
void handleByte(unsigned char c);     // auto-decide based on graphics/text mode
void vgaScrollUp (int scanlines);
void termScrollUp (int rows);
void vgaScrollLeft(int pixels);
unsigned char convertRGB332(unsigned char c);
void setTxtCursor(int x, int y);
void printString(char* str);
void clearScreen(void);
bool enableCurs(bool flag);
void enableSmoothScroll(bool flag);
// void enableRaw(bool flag);

void drawSprite(uint sn, short x, short y, bool erase);
void loadSprite(uint sn, int width, int height, unsigned char *sdata);
void freeSprite(uint sn);
void eraseSprite(uint sn);
void moveSprite(uint sn, short x, short y);
void hideSprite(uint sn);
void refreshSprites(void);

void drawTile(uint sn, short x, short y);
void loadTile(uint sn, int width, int height, unsigned char *sdata);

#endif // VGA_CORE_H_
