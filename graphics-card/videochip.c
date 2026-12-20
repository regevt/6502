/**
 * Video chip state and line renderer. Follows the 6502 emulator's
 * src/emu/videochip.ts, which is the reference for every pixel.
 */
#include "videochip.h"
#include <string.h>

#ifdef VC_PICO
#include "pico.h"          /* __not_in_flash_func: run from RAM */
#else
#define __not_in_flash_func(f) f
#endif

#define SPRITES_MAX      64
#define SPRITES_PER_LINE 32
#define COPPER_MAX       4096

uint8_t vc_vram[VC_VRAM_SIZE] __attribute__((aligned(4)));

static uint32_t vc_addr;
static volatile uint8_t vc_pending;
static uint32_t copper_ptr;
static int copper_count;
/* pal[] holds every palette entry already converted to the output format.
 * An entry is converted when either of its bytes is written (by the 6502 or
 * the copper), so drawing a line never converts colours: the copper sky
 * changes a colour on every line, and converting all 256 each time cost
 * about a third of the line's time. */
static vc_pixel_t pal[256];
static void load_palette(int count);
#define IS_PALETTE(a) ((uint32_t)((a) - VC_PALETTE) < 0x200u)
static inline void pal_update(uint32_t off) {   /* off: byte offset in the palette */
    uint32_t i = (off >> 1) & 0xff;
    pal[i] = vc_out_colour(vc_vram[VC_PALETTE + i * 2] | (vc_vram[VC_PALETTE + i * 2 + 1] << 8));
}

static uint8_t line_px[VC_WIDTH] __attribute__((aligned(4)));   /* palette numbers of the line being drawn */
static uint8_t line_sprites[SPRITES_PER_LINE];
static int line_sprite_count;

static const uint16_t console_colours[16] = {
    0x000, 0xc00, 0x0c0, 0xcc0, 0x00c, 0xc0c, 0x0cc, 0xccc,
    0x888, 0xf00, 0x0f0, 0xff0, 0x08f, 0xf0f, 0x0ff, 0xfff,
};

static inline uint8_t ctrl(int off) { return vc_vram[VC_CTRL + off]; }
static inline uint32_t ctrl16(int off) { return vc_vram[VC_CTRL + off] | (vc_vram[VC_CTRL + off + 1] << 8); }
static inline uint32_t ctrl24(int off) {
    return (vc_vram[VC_CTRL + off] | (vc_vram[VC_CTRL + off + 1] << 8) | ((uint32_t)vc_vram[VC_CTRL + off + 2] << 16)) & VC_VRAM_MASK;
}
static inline int16_t s16(uint32_t v) { return (int16_t)(uint16_t)v; }

/* Power-on palette: console colours, a 6x6x6 cube, 24 greys (like xterm-256). */
static uint16_t default_colour(int i) {
    static const uint8_t lv[6] = {0, 6, 8, 0xa, 0xd, 0xf};
    if (i < 16) return console_colours[i];
    if (i < 232) {
        int n = i - 16;
        return (lv[n / 36] << 8) | (lv[(n / 6) % 6] << 4) | lv[n % 6];
    }
    /* round((i - 232) * 15 / 23) */
    int g = ((i - 232) * 30 + 23) / 46;
    return (g << 8) | (g << 4) | g;
}

void vc_init(void) {
    memset(vc_vram, 0, sizeof vc_vram);
    for (int i = 0; i < 256; i++) {
        uint16_t c = default_colour(i);
        vc_vram[VC_PALETTE + i * 2] = c & 0xff;
        vc_vram[VC_PALETTE + i * 2 + 1] = c >> 8;
    }
    load_palette(256);
    vc_addr = 0;
    vc_pending = 0;
    copper_ptr = 0;
    copper_count = 0;
}

void __not_in_flash_func(vc_write)(uint8_t reg, uint8_t v) {
    switch (reg & 3) {
    case 1: vc_addr = ((vc_addr << 8) | v) & VC_VRAM_MASK; break;
    case 2:
        vc_vram[vc_addr] = v;
        if (IS_PALETTE(vc_addr)) pal_update(vc_addr - VC_PALETTE);
        vc_addr = (vc_addr + 1) & VC_VRAM_MASK;
        break;
    case 3: vc_pending &= ~v; break;
    default: break; /* register 0 is the console */
    }
}


bool __not_in_flash_func(vc_irq_line)(void) { return (vc_pending & ctrl(VC_IRQ_ENABLE)) != 0; }

void __not_in_flash_func(vc_frame_start)(void) {
    copper_ptr = ctrl24(VC_COPPER_ADDR);
    copper_count = 0;
}

void __not_in_flash_func(vc_copper)(int l) {
    if (!(ctrl(VC_COPPER_CTRL) & 1)) return;
    while (copper_count < COPPER_MAX) {
        uint32_t p = copper_ptr;
        uint8_t line = vc_vram[p];
        if (line == 255 || line > l) return;
        uint32_t off = vc_vram[(p + 1) & VC_VRAM_MASK] | ((vc_vram[(p + 2) & VC_VRAM_MASK] & 0x0f) << 8);
        vc_vram[VC_PALETTE + off] = vc_vram[(p + 3) & VC_VRAM_MASK];
        if (off < 0x200) pal_update(off);
        copper_ptr = (p + 4) & VC_VRAM_MASK;
        copper_count++;
    }
}

void __not_in_flash_func(vc_raster)(int l) {
    if (l == ctrl(VC_RASTER_LINE)) vc_pending |= VC_IRQ_RASTER;
}

void __not_in_flash_func(vc_vblank)(void) { vc_pending |= VC_IRQ_VBLANK; }

bool vc_line(int v) {
    if (v == 0) vc_frame_start();
    if (v < VC_VBLANK_LINE) {
        if ((v & 1) == 0) {
            vc_copper(v >> 1);
            vc_raster(v >> 1);
        }
        return false;
    }
    if (v == VC_VBLANK_LINE) {
        vc_vblank();
        return true;
    }
    return false;
}

static void __not_in_flash_func(load_palette)(int count) {
    for (int i = 0; i < count; i++) {
        pal[i] = vc_out_colour(vc_vram[VC_PALETTE + i * 2] | (vc_vram[VC_PALETTE + i * 2 + 1] << 8));
    }
}

void vc_palette_refresh(void) { load_palette(256); }

void __not_in_flash_func(vc_render_console_row)(const uint8_t *packed, vc_pixel_t *out) {
    for (int i = 0; i < VC_OUT_WIDTH / 2; i++) {
        uint8_t b = packed[i];
        out[2 * i] = pal[b & 0x0f];
        out[2 * i + 1] = pal[b >> 4];
    }
}

static void __not_in_flash_func(draw_layer)(int l, int base) {
    uint8_t cfg = ctrl(base);
    if (!(cfg & 1)) return;
    int type = (cfg >> 1) & 3;
    uint32_t hs = ctrl16(base + 7), vs = ctrl16(base + 9);
    uint32_t data = ctrl24(base + 4);
    uint8_t *line = line_px;

    if (type >= 2) { /* bitmap */
        uint32_t sy = (l + vs) % VC_LINES;
        if (type == 2) {
            uint32_t row = data + sy * VC_WIDTH;
            uint32_t sx = hs % VC_WIDTH;
            for (int x = 0; x < VC_WIDTH; x++) {
                uint8_t p = vc_vram[(row + sx) & VC_VRAM_MASK];
                if (p) line[x] = p;
                if (++sx == VC_WIDTH) sx = 0;
            }
        } else {
            uint32_t row = data + sy * (VC_WIDTH / 2);
            int bank = (ctrl(base + 11) & 0x0f) << 4;
            uint32_t sx = hs % VC_WIDTH;
            for (int x = 0; x < VC_WIDTH; x++) {
                uint8_t b = vc_vram[(row + (sx >> 1)) & VC_VRAM_MASK];
                uint8_t p = sx & 1 ? b >> 4 : b & 0x0f;
                if (p) line[x] = bank | p;
                if (++sx == VC_WIDTH) sx = 0;
            }
        }
        return;
    }

    uint32_t map_w = 32u << ((cfg >> 4) & 3), map_h = 32u << ((cfg >> 6) & 3);
    uint32_t map = ctrl24(base + 1);
    uint32_t sy = (l + vs) & (map_h * 8 - 1);
    uint32_t map_row = map + (sy >> 3) * map_w * 2;
    uint32_t wrap_x = map_w * 8 - 1;
    /* One map entry per tile: look it up once, then draw the tile's pixels
     * on this line (the first and last tile may be partly off screen). */
    uint32_t sx = hs & wrap_x;
    int x = 0;
    while (x < VC_WIDTH) {
        uint32_t ea = (map_row + (sx >> 3) * 2) & VC_VRAM_MASK;
        uint32_t e = vc_vram[ea] | (vc_vram[(ea + 1) & VC_VRAM_MASK] << 8);
        uint32_t tile = e & 0x3ff;
        uint32_t py = e & 0x800 ? 7 - (sy & 7) : sy & 7;
        uint32_t flip = e & 0x400 ? 7 : 0;
        int first = sx & 7;
        int n = 8 - first;
        if (n > VC_WIDTH - x) n = VC_WIDTH - x;
        uint8_t *dst = line + x;
        if (type == 0) {
            uint32_t row = (data + tile * 32 + py * 4) & VC_VRAM_MASK;
            int hi = (e >> 12) << 4;
            if (!(row & 3)) {
                /* The tile's row is one aligned 32-bit word: pixel px is the
                 * nibble at bit 4*px (low nibble of each byte first). */
                uint32_t w = *(const uint32_t *)&vc_vram[row];
                for (int k = 0; k < n; k++) {
                    int p = (w >> (((first + k) ^ flip) * 4)) & 0x0f;
                    if (p) dst[k] = p | hi;
                }
            } else {
                for (int k = 0; k < n; k++) {
                    uint32_t px = (first + k) ^ flip;
                    uint8_t b = vc_vram[(row + (px >> 1)) & VC_VRAM_MASK];
                    int p = px & 1 ? b >> 4 : b & 0x0f;
                    if (p) dst[k] = p | hi;
                }
            }
        } else {
            uint32_t row = (data + tile * 64 + py * 8) & VC_VRAM_MASK;
            if (!(row & 3)) {
                /* Two aligned words: pixel px is byte px. */
                uint32_t w0 = *(const uint32_t *)&vc_vram[row];
                uint32_t w1 = *(const uint32_t *)&vc_vram[(row + 4) & VC_VRAM_MASK];
                for (int k = 0; k < n; k++) {
                    uint32_t px = (first + k) ^ flip;
                    int p = ((px & 4 ? w1 : w0) >> ((px & 3) * 8)) & 0xff;
                    if (p) dst[k] = p;
                }
            } else {
                for (int k = 0; k < n; k++) {
                    int p = vc_vram[(row + ((first + k) ^ flip)) & VC_VRAM_MASK];
                    if (p) dst[k] = p;
                }
            }
        }
        x += n;
        sx = (sx + n) & wrap_x;
    }
}

/* The sprites that touch line l, lowest numbers first, at most 32. */
static void __not_in_flash_func(collect_sprites)(int l) {
    line_sprite_count = 0;
    for (int n = 0; n < SPRITES_MAX && line_sprite_count < SPRITES_PER_LINE; n++) {
        const uint8_t *s = &vc_vram[VC_SPRITES + n * 8];
        uint8_t attr = s[6];
        if (!(attr >> 6)) continue;
        int y = s16(s[2] | (s[3] << 8));
        int h = 8 << ((attr >> 2) & 3);
        if (l >= y && l < y + h) line_sprites[line_sprite_count++] = n;
    }
}

/* Highest number first, so lower numbers end on top. */
static void __not_in_flash_func(draw_sprites)(int l, int depth) {
    for (int i = line_sprite_count - 1; i >= 0; i--) {
        const uint8_t *s = &vc_vram[VC_SPRITES + line_sprites[i] * 8];
        uint8_t attr = s[6];
        if ((attr >> 6) != depth) continue;
        int x0 = s16(s[0] | (s[1] << 8));
        int y0 = s16(s[2] | (s[3] << 8));
        uint32_t pat = (uint32_t)(s[4] | (s[5] << 8)) * 32;
        int w = 8 << (attr & 3), h = 8 << ((attr >> 2) & 3);
        bool bpp8 = s[7] & 1;
        int bank = s[7] & 0xf0;
        int row = l - y0;
        if (attr & 0x20) row = h - 1 - row;
        uint32_t row_addr = pat + row * (bpp8 ? w : w >> 1);
        for (int i2 = 0; i2 < w; i2++) {
            int x = x0 + i2;
            if (x < 0 || x >= VC_WIDTH) continue;
            int px = attr & 0x10 ? w - 1 - i2 : i2;
            int p;
            if (bpp8) {
                p = vc_vram[(row_addr + px) & VC_VRAM_MASK];
            } else {
                uint8_t b = vc_vram[(row_addr + (px >> 1)) & VC_VRAM_MASK];
                p = px & 1 ? b >> 4 : b & 0x0f;
                if (p) p |= bank;
            }
            if (p) line_px[x] = p;
        }
    }
}

void __not_in_flash_func(vc_render_line)(int l, vc_pixel_t *out) {
    /* Backdrop: a word at a time (memset would run from flash). */
    uint32_t bd = ctrl(VC_BACKDROP) * 0x01010101u;
    uint32_t *lw = (uint32_t *)line_px;
    for (int i = 0; i < VC_WIDTH / 4; i++) lw[i] = bd;
    bool sprites = ctrl(VC_SPRITE_CTRL) & 1;
    if (sprites) collect_sprites(l);
    if (sprites) draw_sprites(l, 1);
    draw_layer(l, VC_LAYER0);
    if (sprites) draw_sprites(l, 2);
    draw_layer(l, VC_LAYER1);
    if (sprites) draw_sprites(l, 3);

    /* Each pixel twice, as one 32-bit word (out is 4-byte aligned). */
    uint32_t *o = (uint32_t *)out;
    for (int x = 0; x < VC_WIDTH; x++) {
        uint32_t c = pal[line_px[x]];
        o[x] = c | (c << 16);
    }
}
