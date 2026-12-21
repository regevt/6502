/**
 * Video chip: tile layers, sprites, a 4096-colour palette and a copper list
 * on top of the JJ6502 console. See docs/graphics-card/ in this repository.
 *
 * Plain C with no Pico SDK calls, so the same file builds for the PC check
 * in host/. The platform code calls vc_line() at the start of every VGA line
 * and asks vc_render_*() for the pixels.
 */
#ifndef VIDEOCHIP_H_
#define VIDEOCHIP_H_

#include <stdbool.h>
#include <stdint.h>

#define VC_VRAM_SIZE   0x20000
#define VC_VRAM_MASK   (VC_VRAM_SIZE - 1)
#define VC_PALETTE     0x1F000
#define VC_SPRITES     0x1F200
#define VC_CTRL        0x1F400

#define VC_WIDTH       320
#define VC_LINES       240
#define VC_OUT_WIDTH   640   /* pixels per output line (each mode 1 pixel twice) */
#define VC_VGA_LINES   525
#define VC_VBLANK_LINE 480

/* Control registers (offsets from VC_CTRL) */
#define VC_MODE        0x00
#define VC_BACKDROP    0x01
#define VC_IRQ_ENABLE  0x02
#define VC_RASTER_LINE 0x03
#define VC_COPPER_CTRL 0x04
#define VC_COPPER_ADDR 0x05
#define VC_SPRITE_CTRL 0x08
#define VC_LAYER0      0x10
#define VC_LAYER1      0x20

#define VC_IRQ_VBLANK  0x01
#define VC_IRQ_RASTER  0x02

/* One output pixel, 16 bits. The Pico build drives 9 colour pins
 * (VC_OUT_RGB333: 3 bits each, blue in bits 0-2, green 3-5, red 6-8); the PC
 * check compares the full 12-bit colour (0x0RGB) with the emulator. */
typedef uint16_t vc_pixel_t;

/** A 12-bit palette colour (0x0RGB) as an output pixel. */
static inline vc_pixel_t vc_out_colour(uint16_t c) {
#ifdef VC_OUT_RGB333
    /* Round each channel to the nearest of 8 levels: 0-15 to 0-7. */
    unsigned r = (((c >> 8) & 15) * 7 + 7) / 15;
    unsigned g = (((c >> 4) & 15) * 7 + 7) / 15;
    unsigned b = ((c & 15) * 7 + 7) / 15;
    return (vc_pixel_t)((r << 6) | (g << 3) | b);
#else
    return c & 0x0fff;
#endif
}

extern uint8_t vc_vram[VC_VRAM_SIZE];

/** Power-on state: console mode, default palette, sprites and interrupts off. */
void vc_init(void);

/** A 6502 write to register 1 (ADDR), 2 (DATA) or 3 (IRQ_ACK). Register 0 is the console's. */
void vc_write(uint8_t reg, uint8_t value);

/** The /IRQ output: true while an enabled interrupt is pending. */
bool vc_irq_line(void);
/** Convert the whole palette again, after VRAM was filled without vc_write(). */
void vc_palette_refresh(void);

/** Current MODE register: 0 console, 1 layers and sprites. */
static inline uint8_t vc_mode(void) { return vc_vram[VC_CTRL + VC_MODE]; }

/* The steps of a frame, for platforms that do them in their own order:
 * vc_frame_start() before line 0, vc_copper(l) before drawing logical line l,
 * vc_raster(l) when line l starts on screen, vc_vblank() after line 239. */
void vc_frame_start(void);
void vc_copper(int line);
void vc_raster(int line);
void vc_vblank(void);

/**
 * All of the above in the emulator's order, for VGA line `vline` (0-524):
 * call it at the start of every line, in order, once per line.
 * Runs the copper and raises the raster and vertical-blank interrupts.
 * Returns true at VC_VBLANK_LINE so the caller can do its own vblank work.
 */
bool vc_line(int vline);

/** Mode 1: draw logical line `line` (0-239) as 640 output pixels. */
void vc_render_line(int line, vc_pixel_t *out);

/** Mode 0: one console row (320 bytes, two pixels a byte, low nibble left) through palette entries 0-15. */
void vc_render_console_row(const uint8_t *packed, vc_pixel_t *out);

#endif
