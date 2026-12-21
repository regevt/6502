"""Turn an image into sprite patterns and palette data for the graphics card.

    python3 tools/img2sprite.py ship.png [-o ship.s] [--name ship] [--bpp 4|8]
                                [--size 16x16] [--first 1] [--transparent FF00FF]
                                [--quantize] [--preview check.png]

Writes a ca65 source file with the patterns, the palette entries they use,
and constants for the sprite table (see docs/appendix/f-building.md,
"Converting images to sprites").

Frames: an image larger than --size is cut into frames of that size, left to
right, then top to bottom (a sprite sheet). Widths and heights are 8, 16, 32
or 64 pixels.

Colours: each colour is rounded to the card's 4 bits per channel.
  - RGB or RGBA images: the colours get palette entries in the order they
    first appear. Pixels with alpha below 128, or of the --transparent
    colour, are transparent (value 0).
  - Indexed (palette) images: the pixel values are the image's palette
    indices; index 0 is transparent.
A 4bpp sprite has up to 15 colours, an 8bpp sprite up to 255. --quantize
reduces an image with more colours.

Needs Pillow (tools/requirements.txt; "make venv" installs it).
"""
import argparse
import os
import re
import sys

from imgcommon import Image, rgb12, rgb24, pixel_list, parse_colour, label

SIZES = {8: 0, 16: 1, 32: 2, 64: 3}


def parse_size(text):
    m = re.fullmatch(r"(\d+)[xX](\d+)", text)
    if not m or int(m[1]) not in SIZES or int(m[2]) not in SIZES:
        raise argparse.ArgumentTypeError(f"'{text}': give WxH, each 8, 16, 32 or 64")
    return int(m[1]), int(m[2])


def main():
    ap = argparse.ArgumentParser(description="Turn an image into graphics card sprite data (ca65 source).")
    ap.add_argument("image", help="PNG, GIF, BMP or any format Pillow reads")
    ap.add_argument("-o", "--output", help="source file to write (default: the image's name with .s)")
    ap.add_argument("--name", help="label prefix (default: the output file's name)")
    ap.add_argument("--bpp", type=int, choices=(4, 8), default=4, help="pattern format (default: 4)")
    ap.add_argument("--size", type=parse_size, help="frame size WxH (default: the whole image)")
    ap.add_argument("--first", type=int, default=1,
                    help="8bpp: palette entry of the first colour (default: 1)")
    ap.add_argument("--transparent", type=parse_colour, metavar="RRGGBB",
                    help="RGB images: this colour is transparent too")
    ap.add_argument("--quantize", action="store_true",
                    help="reduce the colours to what fits (15 for 4bpp)")
    ap.add_argument("--preview", metavar="PNG",
                    help="also write the frames as the card will show them, 4 times larger")
    args = ap.parse_args()

    try:
        img = Image.open(args.image)
        img.load()
    except OSError as e:
        sys.exit(f"{args.image}: {e}")

    w, h = args.size or (img.width, img.height)
    if w not in SIZES or h not in SIZES:
        sys.exit(f"{args.image}: the image is {img.width}x{img.height}; give the frame size "
                 f"with --size (8, 16, 32 or 64 each way)")
    if img.width % w or img.height % h:
        sys.exit(f"{args.image}: {img.width}x{img.height} is not a whole number of {w}x{h} frames")
    if args.bpp == 4 and args.first != 1:
        sys.exit("--first is for 8bpp sprites; a 4bpp sprite picks its colours with the palette bank")
    if not 1 <= args.first <= 255:
        sys.exit("--first must be 1-255")

    # The pixel values (0 = transparent, 1... = colours) and each value's $0RGB.
    limit = 15 if args.bpp == 4 else 256 - args.first
    if img.mode == "P" and not args.quantize:
        pixels = pixel_list(img)
        top = max(pixels)
        if top > limit:
            sys.exit(f"{args.image}: uses palette index {top}; {"an 8bpp" if args.bpp == 8 else "a 4bpp"} sprite "
                     f"goes up to {limit}")
        pal = img.getpalette() or []
        colours = [rgb12(*pal[i * 3:i * 3 + 3]) if len(pal) >= i * 3 + 3 else 0
                   for i in range(1, top + 1)]
        values = pixels
    else:
        rgba = img.convert("RGBA")
        opaque = [a >= 128 and (r, g, b) != args.transparent for r, g, b, a in pixel_list(rgba)]
        rgb = rgba.convert("RGB")
        if args.quantize:
            # Give the transparent pixels an opaque pixel's colour, so they
            # take no palette entry, then reduce.
            fill = next((p for p, o in zip(pixel_list(rgb), opaque) if o), (0, 0, 0))
            rgb.putdata([p if o else fill for p, o in zip(pixel_list(rgb), opaque)])
            rgb = rgb.quantize(colors=limit, dither=Image.Dither.NONE).convert("RGB")
        order = {}
        # Number the colours in reading order of the frames.
        data = pixel_list(rgb)
        values = [0] * len(data)
        for fy in range(0, img.height, h):
            for fx in range(0, img.width, w):
                for y in range(fy, fy + h):
                    for x in range(fx, fx + w):
                        i = y * img.width + x
                        if opaque[i]:
                            c = rgb12(*data[i])
                            if c not in order:
                                order[c] = len(order) + 1
                            values[i] = order[c]
        if len(order) > limit:
            hint = "--quantize, or --bpp 8" if args.bpp == 4 else "--quantize"
            sys.exit(f"{args.image}: {len(order)} colours after rounding to 4 bits a channel; "
                     f"{"an 8bpp" if args.bpp == 8 else "a 4bpp"} sprite holds {limit}. Use {hint}")
        colours = list(order)
    if args.bpp == 8:
        values = [v + args.first - 1 if v else 0 for v in values]

    # Patterns, frame by frame, row by row.
    frames = []
    for fy in range(0, img.height, h):
        for fx in range(0, img.width, w):
            rows = []
            for y in range(fy, fy + h):
                px = values[y * img.width + fx:y * img.width + fx + w]
                if args.bpp == 4:
                    rows.append(bytes(px[i] | px[i + 1] << 4 for i in range(0, w, 2)))
                else:
                    rows.append(bytes(px))
            frames.append(rows)

    out = args.output or os.path.splitext(args.image)[0] + ".s"
    name = label(args.name or os.path.splitext(os.path.basename(out))[0])
    frame_bytes = w * h * args.bpp // 8
    attr = SIZES[w] | SIZES[h] << 2
    first = 1 if args.bpp == 4 else args.first

    L = []
    L.append(f"; {os.path.basename(out)} - sprite data made by img2sprite.py from {os.path.basename(args.image)}")
    L.append(f"; {len(frames)} frame{'s' if len(frames) != 1 else ''} of {w}x{h} pixels, "
             f"{args.bpp}bpp, {len(colours)} colour{'s' if len(colours) != 1 else ''}.")
    L.append(";")
    L.append(f"; Copy {name}_pattern to video memory at a multiple of 32 bytes and set")
    L.append(f"; the sprite's PATTERN to that address / 32. Frame n starts {name}_FRAME_UNITS * n later.")
    if args.bpp == 4:
        L.append(f"; Copy {name}_palette to entries 1-{len(colours)} of the sprite's palette bank:")
        L.append(f"; PAL + (bank * 16 + 1) * 2, and put the bank in OPTS bits 4-7.")
    else:
        L.append(f"; Copy {name}_palette to entries {first}-{first + len(colours) - 1}: PAL + {first} * 2.")
    L.append("; Pixel value 0 is transparent and has no entry.")
    L.append("")
    def const(n, v, c):
        L.append(f"{name + '_' + n:<24} = {v:<8} ; {c}")
    const("WIDTH", w, "pixels")
    const("HEIGHT", h, "pixels")
    const("FRAMES", len(frames), "frames in the pattern data")
    const("FRAME_BYTES", frame_bytes, "bytes a frame")
    const("FRAME_UNITS", frame_bytes // 32, "PATTERN step from one frame to the next")
    const("ATTR", f"${attr:02X}", f"SPR_W{w} | SPR_H{h}; add flips and a depth")
    const("OPTS", "$01" if args.bpp == 8 else "$00",
          "8bpp" if args.bpp == 8 else "4bpp; add the palette bank * 16")
    const("COLOURS", len(colours), "palette entries in " + name + "_palette")
    const("FIRST", first, "palette entry of the first colour")
    L.append("")
    L.append(f"{name + '_palette:':<32} ; 2 bytes an entry, $0RGB low byte first")
    for i, c in enumerate(colours):
        L.append(f"{'        .byte $%02X, $%02X' % (c & 0xFF, c >> 8):<32} ; {first + i}: ${c:03X}")
    L.append("")
    L.append(f"{name}_pattern:")
    for n, rows in enumerate(frames):
        L.append(f"; frame {n}")
        for y, row in enumerate(rows):
            for part in range(0, len(row), 16):
                chunk = ",".join(f"${b:02X}" for b in row[part:part + 16])
                tail = f"  ; row {y}" if part == 0 else ""
                L.append(f"        .byte {chunk}{tail}")
    L.append(f"{name}_pattern_end:")
    with open(out, "w") as f:
        f.write("\n".join(L) + "\n")
    print(f"{out}: {len(frames)} x {w}x{h} {args.bpp}bpp, {len(colours)} colours, "
          f"{len(frames) * frame_bytes} bytes of pattern")

    if args.preview:
        lut = {first + i: c for i, c in enumerate(colours)}
        sheet = Image.new("RGBA", (img.width, img.height))
        sheet.putdata([(0, 0, 0, 0) if not v else
                       rgb24(lut[v]) + (255,)
                       for v in values])
        sheet.resize((img.width * 4, img.height * 4), Image.Resampling.NEAREST).save(args.preview)
        print(f"{args.preview}: preview")


if __name__ == "__main__":
    main()
