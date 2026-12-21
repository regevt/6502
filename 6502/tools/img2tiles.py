"""Turn an image into tiles, a tile map and palette data for the graphics card.

    python3 tools/img2tiles.py level.png [-o level.s] [--name level] [--bpp 4|8]
                               [--bank 1] [--first 1] [--map-width 64]
                               [--tile-base 0] [--no-flip] [--no-dedupe]
                               [--transparent FF00FF] [--quantize [N]]
                               [--preview check.png]

Writes a ca65 source file with the tiles, a map that rebuilds the image,
the palette entries, and a CONFIG value for the layer (see
docs/appendix/f-building.md, "Converting images to tiles").

The image is cut into 8x8 tiles, row by row; its width and height must be
multiples of 8. Repeated tiles are stored once, and so are tiles that are
mirror images of one already stored: the map entry's flip bits draw them.
Tile 0 is always the empty (transparent) tile, so a map cleared to 0 shows
nothing.

Colours: each colour is rounded to the card's 4 bits per channel.
  - 4bpp: every tile uses up to 15 colours of one palette bank (16 entries),
    and the map entry selects the bank. The tiles are shared out over banks
    --bank, --bank + 1, ... so the whole image may have more than 15 colours.
  - 8bpp: up to 255 colours, from palette entry --first.
  - Indexed (palette) images keep their indices. 4bpp: index i is value
    i mod 16 in bank i / 16, and every tile must stay in one bank. 0 (and
    each bank's entry 0) is transparent.
Pixels with alpha below 128, or of the --transparent colour, are transparent.

Needs Pillow (tools/requirements.txt; "make venv" installs it).
"""
import argparse
import os
import sys

from imgcommon import (Image, pixel_list, parse_colour, label, open_image, opaque_rgb,
                       rgb12, rgb24, palette_lines, byte_lines)

MAP_SIZES = {32: 0, 64: 1, 128: 2, 256: 3}
HFLIP, VFLIP = 0x0400, 0x0800


def hflip(t):
    return tuple(t[y * 8 + 7 - x] for y in range(8) for x in range(8))


def vflip(t):
    return tuple(t[(7 - y) * 8 + x] for y in range(8) for x in range(8))


def map_size(n, what):
    for size in MAP_SIZES:
        if size >= n:
            return size
    sys.exit(f"the image is {n} tiles {what}; a map holds at most 256")


def share_banks(tile_colours, banks):
    """Give each tile a bank of at most 15 colours. Returns (bank of each tile,
    colours of each bank), or None if more than `banks` banks are needed."""
    bank_sets = []
    owner = [0] * len(tile_colours)
    # Tiles with the most colours first: they are the hardest to place.
    for i in sorted(range(len(tile_colours)), key=lambda i: -len(tile_colours[i])):
        cs = tile_colours[i]
        for b, s in enumerate(bank_sets):
            if len(s | cs) <= 15:
                s |= cs
                owner[i] = b
                break
        else:
            if len(bank_sets) == banks:
                return None
            bank_sets.append(set(cs))
            owner[i] = len(bank_sets) - 1
    # Keep colours in order of first appearance inside each bank.
    order = {}
    for cs in tile_colours:
        for c in cs:
            order.setdefault(c, len(order))
    return owner, [sorted(s, key=order.get) for s in bank_sets]


def main():
    ap = argparse.ArgumentParser(description="Turn an image into graphics card tiles and a tile map (ca65 source).")
    ap.add_argument("image", help="PNG, GIF, BMP or any format Pillow reads")
    ap.add_argument("-o", "--output", help="source file to write (default: the image's name with .s)")
    ap.add_argument("--name", help="label prefix (default: the output file's name)")
    ap.add_argument("--bpp", type=int, choices=(4, 8), default=4, help="tile format (default: 4)")
    ap.add_argument("--bank", type=int, default=1,
                    help="4bpp: first palette bank to use (default: 1; bank 0 holds the console's colours)")
    ap.add_argument("--first", type=int, default=1,
                    help="8bpp: palette entry of the first colour (default: 1)")
    ap.add_argument("--map-width", type=int, choices=sorted(MAP_SIZES),
                    help="map width in tiles (default: the smallest that holds the image)")
    ap.add_argument("--tile-base", type=int, default=0,
                    help="number of the first tile, when the tiles follow others (default: 0)")
    ap.add_argument("--no-flip", action="store_true", help="store mirrored tiles separately")
    ap.add_argument("--no-dedupe", action="store_true",
                    help="store every 8x8 cell as its own tile, in order (a tile set, a font)")
    ap.add_argument("--transparent", type=parse_colour, metavar="RRGGBB",
                    help="RGB images: this colour is transparent too")
    ap.add_argument("--quantize", type=int, nargs="?", const=-1, metavar="N",
                    help="reduce to N colours (default N: 15 for 4bpp, 256 - first for 8bpp)")
    ap.add_argument("--preview", metavar="PNG",
                    help="also write the image rebuilt from the tiles and map, 2 times larger")
    args = ap.parse_args()

    img = open_image(args.image)
    if img.width % 8 or img.height % 8:
        sys.exit(f"{args.image}: {img.width}x{img.height}; width and height must be multiples of 8")
    cols, rows = img.width // 8, img.height // 8
    map_w = args.map_width or map_size(cols, "wide")
    if map_w < cols:
        sys.exit(f"--map-width {map_w} is narrower than the image ({cols} tiles)")
    map_h = map_size(rows, "high")
    if not 0 <= args.bank <= 15:
        sys.exit("--bank must be 0-15")
    if not 1 <= args.first <= 255:
        sys.exit("--first must be 1-255")
    indexed = img.mode == "P" and args.quantize is None

    # Every pixel's colour: $0RGB or a palette index; None = transparent.
    if indexed:
        pal = img.getpalette() or []
        used_index = set(pixel_list(img))
        px = [None if (i == 0 or (args.bpp == 4 and i % 16 == 0)) else i for i in pixel_list(img)]
    else:
        q = args.quantize
        if q == -1:
            q = 15 if args.bpp == 4 else 256 - args.first
        px = opaque_rgb(img, args.transparent, q or 0)

    cells = [tuple(px[(cy * 8 + y) * img.width + cx * 8 + x] for y in range(8) for x in range(8))
             for cy in range(rows) for cx in range(cols)]

    # Each cell as (bank, 64 pixel values); the palette entries.
    if args.bpp == 8:
        if indexed:
            values = [tuple(c or 0 for c in cell) for cell in cells]
            top = max(max(v) for v in values)
            first = 1
            colours = [None if i not in used_index else rgb12(*pal[i * 3:i * 3 + 3]) if len(pal) >= i * 3 + 3 else 0
                       for i in range(1, top + 1)]
        else:
            order = {}
            for cell in cells:
                for c in cell:
                    if c is not None:
                        order.setdefault(c, len(order))
            if len(order) > 256 - args.first:
                sys.exit(f"{args.image}: {len(order)} colours after rounding to 4 bits a channel; "
                         f"from entry {args.first} there is room for {256 - args.first}. Use --quantize")
            first = args.first
            colours = list(order)
            values = [tuple(0 if c is None else first + order[c] for c in cell) for cell in cells]
        banks = [0] * len(cells)
    else:
        if indexed:
            banks, values = [], []
            for n, cell in enumerate(cells):
                used = {c // 16 for c in cell if c is not None}
                if len(used) > 1:
                    sys.exit(f"{args.image}: the tile at column {n % cols}, row {n // cols} uses palette "
                             f"indices from banks {sorted(used)}; a 4bpp tile uses one bank")
                banks.append(used.pop() if used else 0)
                values.append(tuple(0 if c is None else c % 16 for c in cell))
            in_use = [b for b, v in zip(banks, values) if any(v)] or [0]
            lo, hi = min(in_use), max(in_use)
            first = lo * 16 + 1
            colours = []
            for e in range(first, hi * 16 + 16):
                colours.append(None if e % 16 == 0 or e not in used_index else
                               rgb12(*pal[e * 3:e * 3 + 3]) if len(pal) >= e * 3 + 3 else 0)
        else:
            tile_colours = [frozenset(c for c in cell if c is not None) for cell in cells]
            shared = share_banks(tile_colours, 16 - args.bank)
            if shared is None:
                sys.exit(f"{args.image}: the tiles need more palette banks than {args.bank}-15 hold. "
                         f"Use --quantize, a lower --bank, or --bpp 8")
            owner, bank_colours = shared
            banks = [args.bank + b for b in owner]
            values = []
            for cell, b in zip(cells, owner):
                index = {c: i + 1 for i, c in enumerate(bank_colours[b])}
                values.append(tuple(0 if c is None else index[c] for c in cell))
            first = args.bank * 16 + 1
            colours = []
            for b, cs in enumerate(bank_colours):
                if b:
                    colours.append(None)                    # the next bank's entry 0
                colours += cs + [None] * (15 - len(cs)) if b < len(bank_colours) - 1 else cs

    # Tiles and map.
    empty = (0,) * 64
    tiles, found, entries = [], {}, []
    if not args.no_dedupe:
        tiles.append(empty)
        found[(0, empty)] = 0           # an empty tile is the same in every bank
    for bank, v in zip(banks, values):
        if not args.no_dedupe:
            if v == empty:
                entries.append(args.tile_base)          # tile 0, no bank or flips
                continue
            key_bank = bank
            flips = [(v, 0)] if args.no_flip else \
                [(v, 0), (hflip(v), HFLIP), (vflip(v), VFLIP), (vflip(hflip(v)), HFLIP | VFLIP)]
            hit = next(((found[(key_bank, t)], f) for t, f in flips if (key_bank, t) in found), None)
            if hit:
                entries.append(hit[0] + args.tile_base | hit[1] | bank << 12 * (args.bpp == 4))
                continue
            found[(key_bank, v)] = len(tiles)
        entries.append(len(tiles) + args.tile_base | bank << 12 * (args.bpp == 4))
        tiles.append(v)
    if len(tiles) + args.tile_base > 1024:
        sys.exit(f"{args.image}: {len(tiles)} tiles from tile {args.tile_base}; a map reaches tile 1023")

    tile_bytes = 32 if args.bpp == 4 else 64
    out = args.output or os.path.splitext(args.image)[0] + ".s"
    name = label(args.name or os.path.splitext(os.path.basename(out))[0])
    layer_type = "LAYER_TILE4" if args.bpp == 4 else "LAYER_TILE8"
    config = 0x01 | (0x00 if args.bpp == 4 else 0x02) | MAP_SIZES[map_w] << 4 | MAP_SIZES[map_h] << 6
    used_colours = sum(c is not None for c in colours)

    L = [f"; {os.path.basename(out)} - tiles made by img2tiles.py from {os.path.basename(args.image)}",
         f"; {img.width}x{img.height} pixels: {len(tiles)} {args.bpp}bpp tiles, a {cols}x{rows} map "
         f"stored {map_w} entries wide, {used_colours} colours.",
         ";",
         f"; Copy {name}_tiles to TILE_ADDR + {args.tile_base} * {tile_bytes}, {name}_map to MAP_ADDR, and",
         f"; {name}_palette to PAL + {first} * 2 (entries {first}-{first + len(colours) - 1}).",
         f"; Set the layer's CONFIG to {name}_CONFIG.",
         ""]

    def const(n, v, c):
        L.append(f"{name + '_' + n:<24} = {v:<8} ; {c}")
    const("TILES", len(tiles), "tiles stored")
    const("TILE_BASE", args.tile_base, "number of the first tile")
    const("TILE_BYTES", tile_bytes, "bytes a tile")
    const("COLS", cols, "image width in tiles")
    const("ROWS", rows, "image height in tiles")
    const("MAP_W", map_w, "map width: entries a row in " + name + "_map")
    const("CONFIG", f"${config:02X}",
          f"LAYER_ON | {layer_type} | MAP_W{map_w} | MAP_H{map_h}")
    const("FIRST", first, "palette entry of the first colour")
    const("COLOURS", len(colours), "palette entries in " + name + "_palette")
    L.append("")
    L += palette_lines(colours, first, name + "_palette:")
    L.append("")
    L.append(f"{name}_tiles:")
    for n, t in enumerate(tiles):
        data = bytes(t[i] | t[i + 1] << 4 for i in range(0, 64, 2)) if args.bpp == 4 else bytes(t)
        L += byte_lines(data, 16, f"tile {n + args.tile_base}")
    L.append(f"{name}_tiles_end:")
    L.append("")
    L.append(f"{name}_map:                        ; {rows} rows of {map_w} entries")
    for r in range(rows):
        row = entries[r * cols:(r + 1) * cols] + [0] * (map_w - cols)
        for part in range(0, map_w, 16):
            chunk = ",".join(f"${e:04X}" for e in row[part:part + 16])
            L.append(f"        .word {chunk}" + (f"  ; row {r}" if part == 0 else ""))
    L.append(f"{name}_map_end:")
    with open(out, "w") as f:
        f.write("\n".join(L) + "\n")
    print(f"{out}: {len(tiles)} {args.bpp}bpp tiles ({len(tiles) * tile_bytes} bytes), "
          f"{cols}x{rows} map ({rows * map_w * 2} bytes), {used_colours} colours")

    if args.preview:
        # Rebuild the picture from the tiles, map and palette, as the card would.
        lut = {first + i: c for i, c in enumerate(colours) if c is not None}
        im = Image.new("RGBA", (img.width, img.height))
        out_px = [(0, 0, 0, 0)] * (img.width * img.height)
        for n, e in enumerate(entries):
            t = tiles[(e & 0x3FF) - args.tile_base]
            if e & HFLIP:
                t = hflip(t)
            if e & VFLIP:
                t = vflip(t)
            bank = e >> 12 if args.bpp == 4 else 0
            cx, cy = n % cols, n // cols
            for i, v in enumerate(t):
                if v:
                    entry = bank * 16 + v if args.bpp == 4 else v
                    out_px[(cy * 8 + i // 8) * img.width + cx * 8 + i % 8] = rgb24(lut[entry]) + (255,)
        im.putdata(out_px)
        im.resize((img.width * 2, img.height * 2), Image.Resampling.NEAREST).save(args.preview)
        print(f"{args.preview}: preview")


if __name__ == "__main__":
    main()
