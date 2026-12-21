"""Helpers shared by img2sprite.py and img2tiles.py."""
import argparse
import re
import sys

try:
    from PIL import Image  # noqa: F401  (re-exported for the scripts)
except ImportError:
    sys.exit("This tool needs Pillow: run 'make venv' and use "
             "tools/.venv-linux/bin/python3 (tools/.venv/bin/python3 on a Mac), "
             "or 'pip install pillow'")


def rgb12(r, g, b):
    """24-bit colour to the card's $0RGB."""
    return ((r * 15 + 127) // 255) << 8 | ((g * 15 + 127) // 255) << 4 | ((b * 15 + 127) // 255)


def rgb24(c):
    """The colour the card puts on screen for $0RGB, for previews: it outputs
    3 bits a channel, rounding each 4-bit channel as the firmware does."""
    def level(v):
        return round((v * 7 + 7) // 15 * 255 / 7)
    return level(c >> 8), level(c >> 4 & 15), level(c & 15)


def pixel_list(im):
    """The image's pixels as a list, top row first."""
    get = getattr(im, "get_flattened_data", None) or im.getdata   # getdata: Pillow < 12
    return list(get())


def parse_colour(text):
    text = text.removeprefix("#").removeprefix("$")
    if not re.fullmatch(r"[0-9A-Fa-f]{6}", text):
        raise argparse.ArgumentTypeError(f"'{text}': give a colour as RRGGBB")
    v = int(text, 16)
    return v >> 16, (v >> 8) & 255, v & 255


def label(text):
    """A file name made into a ca65 label."""
    name = re.sub(r"\W", "_", text)
    return name if re.match(r"[A-Za-z_]", name) else "s_" + name


def open_image(path):
    try:
        img = Image.open(path)
        img.load()
        return img
    except OSError as e:
        sys.exit(f"{path}: {e}")


def opaque_rgb(img, transparent, quantize):
    """For an RGB(A) image: the list of $0RGB colours, None where transparent.
    quantize: reduce the opaque colours to this many first (0: don't)."""
    rgba = img.convert("RGBA")
    opaque = [a >= 128 and (r, g, b) != transparent for r, g, b, a in pixel_list(rgba)]
    rgb = rgba.convert("RGB")
    if quantize:
        # Give the transparent pixels an opaque pixel's colour, so they take
        # no palette entry, then reduce.
        fill = next((p for p, o in zip(pixel_list(rgb), opaque) if o), (0, 0, 0))
        rgb.putdata([p if o else fill for p, o in zip(pixel_list(rgb), opaque)])
        rgb = rgb.quantize(colors=quantize, dither=Image.Dither.NONE).convert("RGB")
    return [rgb12(*p) if o else None for p, o in zip(pixel_list(rgb), opaque)]


def palette_lines(colours, first, title):
    """.byte lines for palette entries first, first+1, ... (None: unused, written as $000)."""
    lines = [f"{title:<32} ; 2 bytes an entry, $0RGB low byte first"]
    for i, c in enumerate(colours):
        note = f"{first + i}: ${c:03X}" if c is not None else f"{first + i}: unused"
        c = c or 0
        lines.append(f"{'        .byte $%02X, $%02X' % (c & 0xFF, c >> 8):<32} ; {note}")
    return lines


def byte_lines(data, per_line=16, comment=None):
    """.byte lines, per_line bytes each; comment on the first."""
    lines = []
    for part in range(0, len(data), per_line):
        chunk = ",".join(f"${b:02X}" for b in data[part:part + per_line])
        tail = f"  ; {comment}" if comment and part == 0 else ""
        lines.append(f"        .byte {chunk}{tail}")
    return lines
