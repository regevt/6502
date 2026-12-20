/**
 * MIT License
 * Copyright (c) 2021-2024 Jim Jagielski
 */
/**
 * VIDEO CHIP HARDWARE CONNECTIONS (full-size Pico 2)
 *  - GPIO 0-7   <--- D0-D7 from the 6502 (level shifted, latched)
 *  - GPIO 8     <--- write strobe / data ready (level shifted)
 *  - GPIO 9-10  <--- A0, A1 from the 6502 (level shifted)
 *  - GPIO 11-19 ---> colour, 3 bits each, to the VGA breakout's resistors:
 *                    B0-B2 (11-13), G0-G2 (14-16), R0-R2 (17-19)
 *  - GPIO 20    ---> VGA Hsync, or composite sync in TV mode (SCART pin 20)
 *  - GPIO 21    ---> VGA Vsync (held low in TV mode)
 *  - GPIO 22    <--- jumper: open = VGA (default), to ground = 50 Hz TV (SCART RGB)
 *  - GPIO 26    ---> IRQ through a BSS138 level-shifter channel to the 6502's
 *                    /IRQ: driven low = interrupt, released = none
 *  - GPIO 27-28: free
 *
 * RESOURCES USED
 *  CORE 0: reads the 6502's writes (PIO1 SM, PIO1_IRQ_0), runs the console
 *          and the video chip registers. DMA: memset, memcpy, isr-copy (DMA_IRQ_1)
 *  CORE 1: videoCore(): line timing (PIO0_IRQ_0 from PIO flags 2/3),
 *          renders each line, feeds the pixel DMA (DMA_IRQ_0)
 *  PIO0: VGA: hsync, vsync, scanline. TV: tvsync, scanline (two DMA
 *        channels feed tvsync its line table). PIO1: memin
 */

#include "hardware/clocks.h"
#include "hardware/irq.h"
#include "hardware/dma.h"
#include "hardware/pio.h"
#include "hardware/gpio.h"
#include "pico/stdlib.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
// Our assembled programs:
// pioasm converts foo.pio to foo.pio.h
#include "hsync.pio.h"
#include "scanline.pio.h"
#include "vsync.pio.h"
#include "tvsync.pio.h"
#include "memin.pio.h"
// Header file
#include "vga_core.h"
#include "videochip.h"
// Font file
#include "vga_fonts.c"

// Pixel color array that is DMAed to the PIO machines and
// a pointer to the ADDRESS of this color array.
// Note that this array is automatically initialized to all 0's (black)
// Length of the pixel array, and number of DMA transfers
// #define txcount 153600 // Total pixels/2 (since we have 2 pixels per byte)
int txcount = (SCREENWIDTH * SCREENHEIGHT) / 2; // Total pixels/2 (since we have 2 pixels per byte)

// The RP2040 lacks enough memory for double buffering.
// On RP2350 two buffers live in ordinary .bss (zero-initialized at boot,
// no flash cost).  db_show indexes the buffer currently scanned out by the
// PIO DMA; db_draw indexes the one the CPU renders into.  There are two
// present strategies (see setDBSwap):
//
//   Copy mode (default): db_show stays fixed and, at VBlank, the handler
//   copies the draw buffer into the show buffer (~256µs via word-DMA, well
//   within the ~1,440µs blanking interval).  The draw buffer keeps its
//   contents, so callers can update incrementally across frames.
//
//   Swap mode: at VBlank the handler swaps db_show/db_draw and re-points the
//   pixel DMA at the just-drawn buffer — zero per-frame copy.  The draw
//   buffer then holds a two-frames-old image, so callers must fully redraw
//   each frame.  Best for animation/games that repaint the whole screen.
//
// RP2350 main SRAM is word-striped across its eight banks, so in copy mode
// the copy and the pixel DMA spread across banks automatically — and the
// copy runs during blanking, when the show buffer isn't being scanned
// anyway.  On RP2040 a single buffer is used (no DB).
//
// (Earlier revisions placed these in named sections intended for a custom
// linker script that pinned each buffer to its own SRAM bank group.  The
// script was never added, so the sections were linked as orphans: no bank
// pinning, ~300KB of zero padding in the flash image, and no zero-init at
// boot.  Plain .bss is smaller and actually initialized.)
#if PICO_RP2040
unsigned char __attribute__((aligned(4))) vga_data_array[1][(SCREENWIDTH * SCREENHEIGHT) / 2];
#else
static unsigned char __attribute__((aligned(4))) vga_buf0[(SCREENWIDTH * SCREENHEIGHT) / 2];
static unsigned char __attribute__((aligned(4))) vga_buf1[(SCREENWIDTH * SCREENHEIGHT) / 2];
// Pointer array indexed by db_show / db_draw — same call-site syntax as before.
// Initialised from address constants so the compiler places it in .rodata (flash).
// Two pointer reads at 60 Hz from flash is negligible; the buffers themselves are in RAM.
unsigned char * const vga_data_array[2] = { vga_buf0, vga_buf1 };
#endif
//unsigned char *address_pointer = &vga_data_array[0][0];
int scanline_size = (SCREENWIDTH / 2); // Amount of bytes taken by each scanline

static const unsigned char *font = font_sweet16;
static char txtfont = 0;

static int memset_dma_chan;
static int memcpy_dma_chan;
static int isr_dma_chan;

// configurations
// wrap: auto wrap around at terminal end
// cr2crlf/lf2crlf: auto CRLF when we get CR or LF
//      we handle "special" characters (like arrows and other non-printables
static bool wrap = true, cr2crlf = false, lf2crlf = false, smooth_scroll = false;
volatile char textfgcolor = WHITE_INT, textbgcolor = BLACK_INT;

struct scrpos savedTcurs = {0,0};
volatile struct scrpos tcurs = {0,0};
struct scrpos maxTcurs = {(SCREENWIDTH / FONTWIDTH) - 1, (SCREENHEIGHT / FONTHEIGHT) - 1};

// The terminal mode array
unsigned char *terminal;
int terminal_size = (SCREENWIDTH / FONTWIDTH) * (SCREENHEIGHT / FONTHEIGHT);
int textrow_size = (SCREENWIDTH / FONTWIDTH);

// For drawing characters in Graphics Mode
int cursor_y, cursor_x, textsize;

// Data rec'd from the 6502 VIA chip
//volatile static unsigned char inputChar;
//volatile static bool hasChar = false;

// Stuff for blinking cursor functions
static struct repeating_timer ctimer;
alarm_pool_t *apool = NULL;
volatile bool cursorEnabled = false;
volatile bool cursorOn = false;

bool cursor_callback(struct repeating_timer *t) {
    if (!cursorEnabled) return true;
    int idx = tcurs.x + (tcurs.y * textrow_size);
    if (!cursorOn) {
        drawChar(tcurs.x * FONTWIDTH, tcurs.y * FONTHEIGHT, '_', textfgcolor, textbgcolor, textsize, false);
    } else {
        unsigned char oldChar = terminal[idx] ? terminal[idx] : ' ';
        drawChar(tcurs.x * FONTWIDTH, tcurs.y * FONTHEIGHT, oldChar, textfgcolor, textbgcolor, textsize, false);
    }
    cursorOn = !cursorOn;
    return true;
}

bool enableCurs(bool flag) {
    bool was = cursorEnabled;
    if (!flag && cursorEnabled && cursorOn) { // turning it off when on
        int idx = tcurs.x + (tcurs.y * textrow_size);
        unsigned char oldChar = terminal[idx] ? terminal[idx] : ' ';
        drawChar(tcurs.x * FONTWIDTH, tcurs.y * FONTHEIGHT, oldChar, textfgcolor, textbgcolor, textsize, false);
    }
    cursorEnabled = flag;
    return was;
}

// Double buffering. The console draws into vga_data_array[db_draw]; core 1
// reads rows of vga_data_array[db_show] for the screen. vgaVBlank() (core 1,
// start of vertical blank) presents a pending switch.
volatile int db_show = 0;
volatile int db_draw = 0;
volatile bool _do_switch = false;
volatile bool _db_switched = false;
volatile bool _db_vga_enabled = false;
volatile bool _db_swap_mode = false;   // false = copy draw->show; true = pointer swap
// Incremented on every frame boundary (VBlank). Used by waitForVBlank().
volatile uint32_t _vblank_count = 0;

#if !PICO_RP2040
static void __time_critical_func(isr_dma_copy_done)(void) {
    dma_hw->ints1 = 1u << isr_dma_chan;
    _do_switch = false;
    _db_switched = true;
    // The copy has finished, so the draw buffer is safe to touch again.
    _vblank_count++;
}
#endif

void __time_critical_func(vgaVBlank)(void) {
#if !PICO_RP2040
    if (_db_vga_enabled && _do_switch) {
        if (_db_swap_mode) {
            int prev_show = db_show;
            db_show = db_draw;
            db_draw = prev_show;
            _do_switch = false;
            _db_switched = true;
            _vblank_count++;
            return;
        }
        // Copy mode: draw -> show during the blanking (~0.3 ms of ~1.4 ms).
        _db_switched = false;
        dma_channel_set_read_addr(isr_dma_chan, vga_data_array[db_draw], false);
        dma_channel_set_write_addr(isr_dma_chan, vga_data_array[db_show], false);
        dma_channel_set_trans_count(isr_dma_chan, txcount >> 2, true);
        return;   // isr_dma_copy_done() counts the frame
    }
#endif
    _vblank_count++;
}

const unsigned char *vgaShowBuffer(void) {
    return vga_data_array[db_show];
}

// Enable or Disable the Double Buffering
void enableDB(void) {
#if !PICO_RP2040
    _do_switch = false;
    _db_vga_enabled = true;
    db_show = 0;
    db_draw = 1;
    // Both buffers start with identical content — copy show→draw so the
    // draw buffer begins as an exact clone of what's currently on screen.
    dma_memcpy(vga_data_array[db_draw], vga_data_array[db_show], txcount, true);
    _db_switched = true;
#endif
}
void disableDB(void) {
    _do_switch = false;
    _db_vga_enabled = false;
    // Collapse to a single buffer (index 0) holding the most recent frame.
    if (_db_swap_mode) {
        // Swap mode: the latest complete frame is the one on screen now.
        // If it isn't already buffer 0, clone it there; the seamless switch
        // back to buffer 0 then shows identical content (no tear).
        if (db_show != 0)
            dma_memcpy(vga_data_array[0], vga_data_array[db_show], txcount, true);
    } else {
        // Copy mode: the draw buffer holds the most recent (possibly
        // incremental) content — preserve it in buffer 0.
        dma_memcpy(vga_data_array[0], vga_data_array[db_draw], txcount, true);
    }
    db_show = 0;
    db_draw = 0;
}
// Get the current state of the Double Buffering
bool getDBEnabled(void) {
    return _db_vga_enabled;
}
// Select the present strategy (see the buffer-layout comment above).
// Copy mode (default, swap=false) preserves the draw buffer for incremental
// updates. Swap mode (swap=true) does a zero-copy pointer flip but leaves the
// draw buffer two frames stale, so callers must fully redraw each frame (or
// reseed with show2drawDB()). Set before enableDB() or between switches; the
// mode is read by the handler at the next switch.
void setDBSwap(bool swap) {
    _db_swap_mode = swap;
}
bool getDBSwap(void) {
    return _db_swap_mode;
}
// Copy the currently showing buffer to the drawing buffer.
// Under the new model the switchDB handler copies draw→show, so after a
// switch both buffers are already identical.  This function exists so
// callers that only modify a small portion of the frame can explicitly
// re-seed the draw buffer from the show buffer at any time.
void show2drawDB(void) {
    if (db_show != db_draw) {
        dma_memcpy(vga_data_array[db_draw], vga_data_array[db_show], txcount, true);
    }
}
// Request a draw→show copy at the next VBlank.
void switchDB(void) {
    _do_switch = true;
}
// Did the handler switch the buffers?
bool getDBSwitched(void) {
    return _db_switched;
}
// Block until the DMA frame-end IRQ fires. See vga_core.h for usage context.
void waitForVBlank(void) {
    uint32_t before = _vblank_count;
    while (_vblank_count == before)
        tight_loop_contents();
}

// ---------------------------------------------------------------- 6502 input
//
// memin.pio pushes one word per 6502 write. The ISR stores (data << 2 | reg)
// in a ring buffer; conInTask() hands register 0 to the console and the
// others to the video chip, in the order they were written.
static PIO memin_pio;
static uint memin_sm;
#define INBUF_SIZE 8192   // power of 2
static uint16_t inbuf[INBUF_SIZE];
static volatile uint32_t in_w = 0, in_r = 0;

// A0/A1 are read three times in each write (see memin.pio): noise on the
// bus can flip one reading, so the majority decides the register. A pulse
// that has already ended at the third reading is a glitch, not a write.
static void __time_critical_func(readMem)(void) {
    while (!pio_sm_is_rx_fifo_empty(memin_pio, memin_sm)) {
        uint32_t w = memin_pio->rxf[memin_sm] >> 17;     // 15 bits, see memin.pio
        if (!(w & 0x10))                 // the strobe had ended: a glitch
            continue;
        uint32_t a1 = w & 3, a2 = (w >> 2) & 3, a3 = (w >> 5) & 3;
        uint32_t reg = (a1 == a2 || a1 == a3) ? a1 : a2 == a3 ? a2 : a3;
        inbuf[in_w & (INBUF_SIZE - 1)] = (uint16_t)(reg | (((w >> 7) & 0xff) << 2));
        in_w++;
    }
}

// /IRQ is shared, so the pin only ever pulls low (output, driven 0) or lets
// go (input); the level shifter's pull-ups hold the line high.
static inline void irqPinUpdate(void) {
    gpio_set_dir(IRQ_PIN, vc_irq_line() ? GPIO_OUT : GPIO_IN);
}

// Called in the main loop: process what the 6502 sent. Chip registers are
// quick, so they are all handled; a console byte can take a while to draw,
// so the loop returns after one.
// The next console byte, if one has arrived. Chip register writes ahead of
// it are carried out on the way, so their order is kept.
bool getByte(unsigned char *ascii) {
    if (in_w - in_r > INBUF_SIZE)       // overflowed: keep the newest
        in_r = in_w - INBUF_SIZE;
    while (in_r != in_w) {
        uint16_t e = inbuf[in_r & (INBUF_SIZE - 1)];
        in_r++;
        uint8_t reg = e & 3, value = e >> 2;
        if (reg == 0) {
            *ascii = value;
            return true;
        }
        vc_write(reg, value);
        irqPinUpdate();
    }
    return false;
}

void conInTask(void) {
    unsigned char ascii;
    if (getByte(&ascii))
        handleByte(ascii);
}

// No sound yet: BEL does nothing.
static inline void beep(void) {}

// ---------------------------------------------------------------- video output
//
// The scanline PIO takes 640 16-bit pixels for each active output line: 480
// lines on VGA, 240 on a TV. pix_chan sends one line at a time from
// line_ptr[line]; when it finishes, pixDmaDone() starts the next line,
// except line 0, which core 1 starts once it has prepared it.
//
// Core 1 learns where the beam is from two PIO flags: flag 2 as each line
// starts, flag 3 once a frame, on a known line (mark_line). It prepares each
// line just ahead of time.
//
// VGA (525 lines, 640x480 at 60 Hz, numbered from the first active line):
//   mode 1: logical line m (two VGA lines) during VGA lines 2m-4 to 2m-1
//           (three buffers; it must be ready when line 2m starts sending)
//   mode 0: console row r during VGA line r-1, through palette entries 0-15
// TV (312 lines at 50 Hz, or 262 at 60 Hz if built with TV_60HZ; 15.625 kHz, one line each):
//   mode 1: logical line m during TV line m-2 (three buffers)
//   mode 0: console row 2t during TV line t-1 (every other row of the
//           640x480 console, so 8x16 text shows as 8x8)
// The copper for line m runs just before m is drawn, so CPU writes reach
// the screen up to one or two logical lines later than in the emulator.

static PIO vpio;
static uint hsync_sm, vsync_sm, scanline_sm, tvsync_sm;
static int pix_chan;
static enum video_out vout = VIDEO_VGA;
static int vid_lines = 525;              // lines a frame
static int out_lines = SCREENHEIGHT;     // active output lines
static int mark_line = 524;              // the line PIO flag 3 marks
static vc_pixel_t __attribute__((aligned(4))) lbuf[3][SCREENWIDTH];   // mode 1 lines
static vc_pixel_t __attribute__((aligned(4))) rbuf[2][SCREENWIDTH];   // mode 0 rows
static const vc_pixel_t *line_ptr[SCREENHEIGHT];
static volatile int out_line = 0;        // line the pixel DMA is sending
static volatile bool line0_armed = false;
static volatile uint32_t line_seq = 0;   // counts line starts
static volatile int vline = 524;         // line now starting
// How many output lines core 1 is behind the beam (0: on time). A line
// that can no longer be ready in time is not drawn; the copper, raster and
// vblank work still runs for each.
static uint32_t lag = 0;
static int max_lag = 2;                  // mode 1 lines may be late by: VGA 2, TV 0

// TV line table, fed to tvsync.pio by DMA, one word a line (see tvsync.pio).
#define TV_BLANK  0
#define TV_VSYNC  1
#define TV_ACTIVE 2
#define TV_MARK   3
static uint32_t tv_table[312];
static const uint32_t *tv_table_addr = tv_table;
static int tv_data_chan, tv_ctrl_chan;

// Lines from the first active one: 240 picture lines, `post` blank lines,
// 3 vertical sync lines (the first one marked), then blank lines up to the
// next picture. 50 Hz: 312 lines, the picture centred in the 288 lines a
// PAL TV shows. 60 Hz: 262 lines.
static void buildTvTable(bool hz60) {
    int post = hz60 ? 3 : 25;
    vid_lines = hz60 ? 262 : 312;
    out_lines = VC_LINES;
    mark_line = VC_LINES + post;
    for (int i = 0; i < vid_lines; i++) {
        uint32_t t = TV_BLANK;
        if (i < VC_LINES) t = TV_ACTIVE;
        else if (i == mark_line) t = TV_MARK;
        else if (i > mark_line && i < mark_line + 3) t = TV_VSYNC;
        tv_table[i] = t;
    }
}

static void __time_critical_func(pixDmaDone)(void) {
    dma_hw->ints0 = 1u << pix_chan;
    int next = out_line + 1;
    if (next >= out_lines) {             // core 1 starts line 0 after vblank
        out_line = 0;
        line0_armed = false;
        return;
    }
    out_line = next;
    dma_channel_set_read_addr(pix_chan, line_ptr[next], true);
}

static void __time_critical_func(lineIrq)(void) {
    uint32_t f = vpio->irq;
    if (f & (1u << 2)) {
        vpio->irq = 1u << 2;
        vline = vline + 1 >= vid_lines ? 0 : vline + 1;
        line_seq++;
    }
    if (f & (1u << 3)) {                 // the marked line
        vpio->irq = 1u << 3;
        vline = mark_line;
    }
    // The line before line 0: start line 0's pixel DMA now, on time, with
    // whatever is in its buffer. Core 1 drew it a few lines ago if it kept
    // up; if not, the line shows old pixels, but the picture keeps its place.
    if (vline == vid_lines - 1 && !line0_armed) {
        line0_armed = true;
        dma_channel_set_read_addr(pix_chan, line_ptr[0], true);
    }
}

static void __time_critical_func(prepareLogical)(int m) {
    vc_copper(m);
    if (vc_mode() != 1) return;
    if (lag > (uint32_t)max_lag) {       // too late: keep the old pixels
        return;
    }
    if (vout == VIDEO_VGA) {
        vc_pixel_t *buf = lbuf[m % 3];
        vc_render_line(m, buf);
        line_ptr[2 * m] = buf;
        line_ptr[2 * m + 1] = buf;
    } else {
        vc_pixel_t *buf = lbuf[m % 3];
        vc_render_line(m, buf);
        line_ptr[m] = buf;
    }
}

// Output line `t`: on VGA console row t, on a TV row 2t.
static void __time_critical_func(prepareRow)(int t) {
    if (vc_mode() == 1) return;
    if (lag) return;                     // too late for this row
    int r = vout == VIDEO_VGA ? t : 2 * t;
    vc_pixel_t *buf = rbuf[t & 1];
    vc_render_console_row(vgaShowBuffer() + r * (SCREENWIDTH / 2), buf);
    line_ptr[t] = buf;
}

// The work for the start of VGA line v.
static void __time_critical_func(lineWorkVga)(int v) {
    if (v < SCREENHEIGHT && (v & 1) == 0) {
        int l = v >> 1;
        vc_raster(l);
        irqPinUpdate();
        if (l + 2 < VC_LINES) prepareLogical(l + 2);
    } else if (v == SCREENHEIGHT) {
        vc_vblank();
        irqPinUpdate();
        vgaVBlank();
    } else if (v == vid_lines - 5) {     // 520
        // Logical lines 0 and 1 are drawn before lineIrq() starts sending
        // line 0 (at 524); line 0 then 2 is drawn during VGA line 0.
        vc_frame_start();
        prepareLogical(0);
        prepareRow(0);
    } else if (v == vid_lines - 3) {     // 522
        prepareLogical(1);
    }
}

// The work for the start of TV line v.
static void __time_critical_func(lineWorkTv)(int v) {
    if (v < VC_LINES) {
        vc_raster(v);
        irqPinUpdate();
        if (v + 2 < VC_LINES) prepareLogical(v + 2);
    } else if (v == VC_LINES) {
        vc_vblank();
        irqPinUpdate();
        vgaVBlank();
    } else if (v == vid_lines - 3) {
        vc_frame_start();
        prepareLogical(0);
        prepareRow(0);
    } else if (v == vid_lines - 2) {
        prepareLogical(1);
    }
}

static void __time_critical_func(lineWork)(int v) {
    if (vout == VIDEO_VGA) lineWorkVga(v);
    else lineWorkTv(v);
    int next = v + 1 >= vid_lines ? 0 : v + 1;
    if (next < out_lines && next != 0) prepareRow(next);   // row 0: at frame start
}

void videoCore(void) {
    // Lines 0 (and 1) ready before anything starts.
    vc_frame_start();
    max_lag = vout == VIDEO_VGA ? 2 : 0;   // TV: as before, no lag allowed
    prepareLogical(0);
    prepareLogical(1);
    prepareRow(0);
    for (int i = 1; i < out_lines; i++) if (!line_ptr[i]) line_ptr[i] = line_ptr[0];

    irq_set_exclusive_handler(DMA_IRQ_0, pixDmaDone);
    dma_channel_set_irq0_enabled(pix_chan, true);
    irq_set_enabled(DMA_IRQ_0, true);

    pio_set_irq0_source_enabled(vpio, pis_interrupt2, true);
    pio_set_irq0_source_enabled(vpio, pis_interrupt3, true);
    irq_set_exclusive_handler(PIO0_IRQ_0, lineIrq);
    irq_set_enabled(PIO0_IRQ_0, true);

    pio_sm_put_blocking(vpio, scanline_sm, SCANLINE_ACTIVE);
    out_line = 0;
    line0_armed = true;
    dma_channel_set_read_addr(pix_chan, line_ptr[0], true);
    vline = vid_lines - 1;               // the first line is line 0
    if (vout == VIDEO_VGA) {
        pio_sm_put_blocking(vpio, hsync_sm, H_ACTIVE);
        pio_sm_put_blocking(vpio, vsync_sm, V_ACTIVE);
        pio_enable_sm_mask_in_sync(vpio, (1u << hsync_sm) | (1u << vsync_sm) | (1u << scanline_sm));
    } else {
        // The table DMA starts filling the FIFO; the PIO waits for it.
        dma_channel_set_read_addr(tv_data_chan, tv_table, false);
        dma_channel_set_trans_count(tv_data_chan, vid_lines, true);
        pio_enable_sm_mask_in_sync(vpio, (1u << tvsync_sm) | (1u << scanline_sm));
    }

    uint32_t done = line_seq;
    int v = vline;
    for (;;) {
        uint32_t seq = line_seq;
        if (seq == done) { tight_loop_contents(); continue; }
        // Catch up one line at a time; resync to the beam when caught up.
        done++;
        lag = seq - done;                        // 0: on time
        v = done == seq ? vline : (v + 1 >= vid_lines ? 0 : v + 1);
        lineWork(v);
    }
}

// The jumper has a pull-up: open (or nothing fitted) is VGA, ground is TV.
enum video_out videoReadJumpers(void) {
    gpio_init(TV_JUMPER);
    gpio_set_dir(TV_JUMPER, GPIO_IN);
    gpio_pull_up(TV_JUMPER);
    sleep_ms(1);
    if (gpio_get(TV_JUMPER)) return VIDEO_VGA;
    return TV_60HZ ? VIDEO_TV60 : VIDEO_TV50;
}

void initVGA(enum video_out out) {
    vout = out;
    vpio = pio0;
    uint scanline_offset = pio_add_program(vpio, &scanline_program);
    scanline_sm = pio_claim_unused_sm(vpio, true);
    if (vout == VIDEO_VGA) {
        vid_lines = 525;
        out_lines = SCREENHEIGHT;
        mark_line = 524;
        uint hsync_offset = pio_add_program(vpio, &hsync_program);
        uint vsync_offset = pio_add_program(vpio, &vsync_program);
        hsync_sm = pio_claim_unused_sm(vpio, true);
        vsync_sm = pio_claim_unused_sm(vpio, true);
        hsync_program_init(vpio, hsync_sm, hsync_offset, HSYNC, PIXFREQ);
        vsync_program_init(vpio, vsync_sm, vsync_offset, VSYNC, PIXFREQ);
        pio_sm_exec(vpio, vsync_sm, pio_encode_set(pio_pins, 1));  // vsync pin starts high
        scanline_program_init(vpio, scanline_sm, scanline_offset, COLOR_PIN0, SCANFREQ);
    } else {
        buildTvTable(vout == VIDEO_TV60);
        uint tvsync_offset = pio_add_program(vpio, &tvsync_program);
        tvsync_sm = pio_claim_unused_sm(vpio, true);
        tvsync_program_init(vpio, tvsync_sm, tvsync_offset, HSYNC);
        scanline_program_init(vpio, scanline_sm, scanline_offset, COLOR_PIN0, TV_SCANFREQ);
    }
    // The 9 colour pins drive the board's resistor ladders: the strongest
    // drive keeps the levels from sagging (bit 2 needs about 6 mA).
    for (uint i = 0; i < 9; i++)
        gpio_set_drive_strength(COLOR_PIN0 + i, GPIO_DRIVE_STRENGTH_12MA);
    if (vout != VIDEO_VGA) {

        // Two channels loop over the line table: the data channel sends it
        // to the PIO, then the control channel points it back at the start.
        tv_data_chan = dma_claim_unused_channel(true);
        tv_ctrl_chan = dma_claim_unused_channel(true);
        dma_channel_config cd = dma_channel_get_default_config(tv_data_chan);
        channel_config_set_transfer_data_size(&cd, DMA_SIZE_32);
        channel_config_set_read_increment(&cd, true);
        channel_config_set_write_increment(&cd, false);
        channel_config_set_dreq(&cd, pio_get_dreq(vpio, tvsync_sm, true));
        channel_config_set_chain_to(&cd, tv_ctrl_chan);
        dma_channel_configure(tv_data_chan, &cd, &vpio->txf[tvsync_sm], tv_table, vid_lines, false);
        dma_channel_config cc = dma_channel_get_default_config(tv_ctrl_chan);
        channel_config_set_transfer_data_size(&cc, DMA_SIZE_32);
        channel_config_set_read_increment(&cc, false);
        channel_config_set_write_increment(&cc, false);
        dma_channel_configure(tv_ctrl_chan, &cc, &dma_hw->ch[tv_data_chan].al3_read_addr_trig,
                              &tv_table_addr, 1, false);
        // VSYNC isn't used: keep the pin low.
        gpio_init(VSYNC);
        gpio_set_dir(VSYNC, GPIO_OUT);
        gpio_put(VSYNC, 0);
    }

    memset_dma_chan = dma_claim_unused_channel(true);
    memcpy_dma_chan = dma_claim_unused_channel(true);
    isr_dma_chan = dma_claim_unused_channel(true);
    pix_chan = dma_claim_unused_channel(true);

#if !PICO_RP2040
    // Draw -> show copies for double buffering, started from vgaVBlank().
    dma_channel_config ci = dma_channel_get_default_config(isr_dma_chan);
    channel_config_set_transfer_data_size(&ci, DMA_SIZE_32);
    channel_config_set_read_increment(&ci, true);
    channel_config_set_write_increment(&ci, true);
    dma_channel_configure(isr_dma_chan, &ci, vga_data_array[0], vga_data_array[1], 0, false);
    dma_channel_set_irq1_enabled(isr_dma_chan, true);
    irq_set_exclusive_handler(DMA_IRQ_1, isr_dma_copy_done);
    irq_set_enabled(DMA_IRQ_1, true);
#endif

    // One line: 160 words (640 pixels) into the scanline FIFO.
    dma_channel_config cp = dma_channel_get_default_config(pix_chan);
    channel_config_set_transfer_data_size(&cp, DMA_SIZE_32);
    channel_config_set_read_increment(&cp, true);
    channel_config_set_write_increment(&cp, false);
    channel_config_set_dreq(&cp, pio_get_dreq(vpio, scanline_sm, true));
    dma_channel_configure(pix_chan, &cp, &vpio->txf[scanline_sm], lbuf[0], SCREENWIDTH * sizeof(vc_pixel_t) / 4, false);

    // IRQ: released (input); drives 0 whenever it's switched to output.
    gpio_init(IRQ_PIN);
    gpio_put(IRQ_PIN, 0);
    gpio_set_dir(IRQ_PIN, GPIO_IN);
    // No internal pull: released, the level shifter's pull-up must take it
    // to a clean 3.3 V (with the RP2350's pull-down it sat at ~1.2 V).
    gpio_disable_pulls(IRQ_PIN);

    // Terminal
    terminal = malloc(terminal_size);
    dma_memset(terminal, ' ', terminal_size, true);

    // 6502 bus input
    in_r = in_w = 0;
    memin_pio = pio1;
    uint memin_offset = pio_add_program(memin_pio, &memin_program);
    memin_sm = pio_claim_unused_sm(memin_pio, true);
    memin_program_init(memin_pio, memin_sm, memin_offset, BUS_PIN0);
    // A0/A1 (GPIO 9, 10): pulled down, so an unconnected pin reads 0 and
    // every write goes to the console, like the old console card.
    gpio_pull_down(BUS_PIN0 + 9);
    gpio_pull_down(BUS_PIN0 + 10);
    gpio_init(DREADY);
    gpio_set_dir(DREADY, GPIO_IN);
    pio_set_irq0_source_enabled(memin_pio, pio_get_rx_fifo_not_empty_interrupt_source(memin_sm), true);
    irq_set_exclusive_handler(PIO1_IRQ_0, readMem);
    // Highest priority: no other interrupt on this core (USB, timers) may
    // hold it up long enough for the PIO's 8-word FIFO to fill.
    irq_set_priority(PIO1_IRQ_0, PICO_HIGHEST_IRQ_PRIORITY);
    irq_set_enabled(PIO1_IRQ_0, true);
    pio_sm_set_enabled(memin_pio, memin_sm, true);

    apool = alarm_pool_create_with_unused_hardware_alarm(10);
    alarm_pool_add_repeating_timer_ms(apool, 500, cursor_callback, NULL, &ctimer);
}

// Strategy:
//   1. CPU-fill any unaligned head bytes (synchronous, before kicking off DMA).
//   2. block=true OR tail==0: word-DMA the aligned bulk (fast path).
//      block=true also runs CPU tail writes after the DMA completes.
//   3. block=false with tail bytes: fall back to a single byte-DMA covering
//      the whole post-head range so the call returns truly asynchronously.
// Static fill words/bytes outlive the stack frame so the DMA source remains
// valid after this function returns in the non-blocking case.
// Below this many bytes the DMA channel setup + completion overhead costs
// more than just doing the operation on the CPU (e.g. drawHLine middles,
// eraseCells).  Small requests complete synchronously regardless of 'block'.
#define DMA_MIN_XFER 64

void __not_in_flash_func(dma_memset)(void *dest, uint8_t val, size_t num, bool block) {
    if (num == 0) return;
    if (num < DMA_MIN_XFER) {
        memset(dest, val, num);
        return;
    }

    uint8_t *d = (uint8_t *)dest;

    // Head: CPU-fill 0-3 bytes until d is 4-byte aligned.
    while (num > 0 && ((uintptr_t)d & 3) != 0) {
        *d++ = val;
        num--;
    }
    if (num == 0) return;

    size_t words = num >> 2;
    size_t tail = num & 3;

    static uint32_t word32;
    word32 = (uint32_t)val * 0x01010101u;

    dma_channel_config c = dma_channel_get_default_config(memset_dma_chan);
    channel_config_set_read_increment(&c, false);
    channel_config_set_write_increment(&c, true);

    if (block) {
        // Synchronous: word-DMA the bulk (if any), then CPU-fill the tail.
        if (words > 0) {
            channel_config_set_transfer_data_size(&c, DMA_SIZE_32);
            dma_channel_configure(memset_dma_chan, &c, d, &word32, words, true);
            dma_channel_wait_for_finish_blocking(memset_dma_chan);
            d += words << 2;
        }
        while (tail > 0) {
            *d++ = val;
            tail--;
        }
    } else if (tail == 0) {
        // Async fast path: pure word DMA (num >= 4 guaranteed here).
        channel_config_set_transfer_data_size(&c, DMA_SIZE_32);
        dma_channel_configure(memset_dma_chan, &c, d, &word32, words, true);
    } else {
        // Async with tail bytes: single byte DMA covers the whole range so
        // the call returns truly asynchronously.
        static uint8_t byte_val;
        byte_val = val;
        channel_config_set_transfer_data_size(&c, DMA_SIZE_8);
        dma_channel_configure(memset_dma_chan, &c, d, &byte_val, num, true);
    }
}

void __not_in_flash_func(dma_memcpy)(void *dest, const void *src, size_t num, bool block) {
    if (num == 0) return;
    if (num < DMA_MIN_XFER) {
        // memmove, not memcpy: some callers (VRAM copy Esc[Z4, scrolls)
        // pass overlapping ranges, which the incrementing DMA handled
        // correctly for src > dest; memmove is safe for all overlaps.
        memmove(dest, src, num);
        return;
    }

    uint8_t *d = (uint8_t *)dest;
    const uint8_t *s = (const uint8_t *)src;

    dma_channel_config c = dma_channel_get_default_config(memcpy_dma_chan);
    channel_config_set_read_increment(&c, true);
    channel_config_set_write_increment(&c, true);

    // Mismatched alignment: word-mode would corrupt — single byte DMA.
    // Works for both blocking and non-blocking (src is caller-owned).
    if ((((uintptr_t)d ^ (uintptr_t)s) & 3) != 0) {
        channel_config_set_transfer_data_size(&c, DMA_SIZE_8);
        dma_channel_configure(memcpy_dma_chan, &c, d, s, num, true);
        if (block) dma_channel_wait_for_finish_blocking(memcpy_dma_chan);
        return;
    }

    // Head: CPU-copy 0-3 bytes until both pointers are 4-byte aligned.
    while (num > 0 && ((uintptr_t)d & 3) != 0) {
        *d++ = *s++;
        num--;
    }
    if (num == 0) return;

    size_t words = num >> 2;
    size_t tail = num & 3;

    if (block) {
        // Synchronous: word-DMA the bulk (if any), then CPU-copy the tail.
        if (words > 0) {
            channel_config_set_transfer_data_size(&c, DMA_SIZE_32);
            dma_channel_configure(memcpy_dma_chan, &c, d, s, words, true);
            dma_channel_wait_for_finish_blocking(memcpy_dma_chan);
            size_t bulk = words << 2;
            d += bulk;
            s += bulk;
        }
        while (tail > 0) {
            *d++ = *s++;
            tail--;
        }
    } else if (tail == 0) {
        // Async fast path: pure word DMA (num >= 4 guaranteed here).
        channel_config_set_transfer_data_size(&c, DMA_SIZE_32);
        dma_channel_configure(memcpy_dma_chan, &c, d, s, words, true);
    } else {
        // Async with tail bytes: single byte DMA covers the whole range.
        channel_config_set_transfer_data_size(&c, DMA_SIZE_8);
        dma_channel_configure(memcpy_dma_chan, &c, d, s, num, true);
    }
}

// vga_graphics.c is included here (not compiled separately) so the two
// share a translation unit. Do NOT add vga_graphics.c to target_sources
// in CMakeLists.txt or you'll get duplicate-symbol errors at link.
#include "vga_graphics.c"
