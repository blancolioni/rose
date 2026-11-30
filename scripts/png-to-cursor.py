#!/usr/bin/env python3
"""Make trellis's rose cursor from a picture of a rose (#589).

    scripts/png-to-cursor.py [--size N] [--dark SHARE] [IMAGE [PACKAGE]]

IMAGE is a PNG of a dark-outlined rose, by default icons/rose-cursor.png,
and PACKAGE the Ada spec to write, by default
src/drivers/trellis/src/trellis_cursors-rose.ads, which is committed: the
build doesn't run this.

The picture's background may be painted in (a checkerboard, say) rather
than transparent. The rose is what the background can't reach: a flood
fill from the edges, over every pixel that isn't dark, finds the outside,
and the rose's dark outline stops it. The rose is cut out, made square,
and shrunk to N by N cells, 32 by default. A cell is transparent if less
than half of it is rose, black if at least SHARE of its rose is dark, and
white otherwise. SHARE is a third by default: at 32 cells, a half breaks
the outlines up, and the petals run together. The hotspot is the middle.

Only the standard library is used: the PNG is decoded here (8-bit RGB or
RGBA, not interlaced).
"""

import argparse
import struct
import sys
import zlib
from collections import deque

SIZE = 32
DARK_SHARE = 1 / 3
DARK = 3 * 110
# A pixel is dark when its red, green and blue add up to less than this.

DEFAULT_IMAGE = "icons/rose-cursor.png"
DEFAULT_PACKAGE = "src/drivers/trellis/src/trellis_cursors-rose.ads"


def read_png(path):
    """The picture as (width, height, rows), each row a list of RGB tuples."""
    data = open(path, "rb").read()
    if data[:8] != b"\x89PNG\r\n\x1a\n":
        sys.exit(path + ": not a PNG")
    pos = 8
    idat = b""
    width = height = depth = colour = interlace = None
    while pos < len(data):
        length, kind = struct.unpack(">I4s", data[pos:pos + 8])
        body = data[pos + 8:pos + 8 + length]
        pos += 12 + length
        if kind == b"IHDR":
            (width, height, depth, colour, _, _,
             interlace) = struct.unpack(">IIBBBBB", body)
        elif kind == b"IDAT":
            idat += body
        elif kind == b"IEND":
            break
    if depth != 8 or colour not in (2, 6) or interlace != 0:
        sys.exit(path + ": only 8-bit RGB or RGBA, not interlaced")
    channels = 3 if colour == 2 else 4
    stride = width * channels
    raw = zlib.decompress(idat)
    rows = []
    previous = bytearray(stride)
    pos = 0
    for _ in range(height):
        kind = raw[pos]
        line = bytearray(raw[pos + 1:pos + 1 + stride])
        pos += 1 + stride
        for i in range(stride):
            a = line[i - channels] if i >= channels else 0
            b = previous[i]
            c = previous[i - channels] if i >= channels else 0
            if kind == 1:
                line[i] = (line[i] + a) & 255
            elif kind == 2:
                line[i] = (line[i] + b) & 255
            elif kind == 3:
                line[i] = (line[i] + (a + b) // 2) & 255
            elif kind == 4:
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                if pa <= pb and pa <= pc:
                    pred = a
                elif pb <= pc:
                    pred = b
                else:
                    pred = c
                line[i] = (line[i] + pred) & 255
            elif kind != 0:
                sys.exit(path + ": unknown filter")
        rows.append([tuple(line[x * channels:x * channels + 3])
                     for x in range(width)])
        previous = line
    return width, height, rows


def cursor(path, size, dark_share):
    """The rose as SIZE strings of SIZE characters: '#', 'o' or '.'."""
    width, height, rows = read_png(path)

    def dark(x, y):
        return sum(rows[y][x]) < DARK

    outside = bytearray(width * height)
    queue = deque()
    for x in range(width):
        queue.append((x, 0))
        queue.append((x, height - 1))
    for y in range(height):
        queue.append((0, y))
        queue.append((width - 1, y))
    while queue:
        x, y = queue.popleft()
        i = y * width + x
        if outside[i] or dark(x, y):
            continue
        outside[i] = 1
        if x > 0:
            queue.append((x - 1, y))
        if x < width - 1:
            queue.append((x + 1, y))
        if y > 0:
            queue.append((x, y - 1))
        if y < height - 1:
            queue.append((x, y + 1))

    inside = [(x, y) for y in range(height) for x in range(width)
              if not outside[y * width + x]]
    if not inside:
        sys.exit(path + ": no rose: the background reaches everywhere")
    x0 = min(x for x, _ in inside)
    x1 = max(x for x, _ in inside)
    y0 = min(y for _, y in inside)
    y1 = max(y for _, y in inside)
    side = max(x1 - x0, y1 - y0) + 1
    left = (x0 + x1) // 2 - side // 2
    top = (y0 + y1) // 2 - side // 2

    result = []
    for r in range(size):
        line = ""
        for c in range(size):
            total = rose = black = 0
            for y in range(top + r * side // size, top + (r + 1) * side // size):
                for x in range(left + c * side // size,
                               left + (c + 1) * side // size):
                    total += 1
                    if (0 <= x < width and 0 <= y < height
                            and not outside[y * width + x]):
                        rose += 1
                        if dark(x, y):
                            black += 1
            if rose * 2 < total:
                line += "."
            elif black >= dark_share * rose:
                line += "#"
            else:
                line += "o"
        result.append(line)
    return result


def write_package(path, image, rows):
    lines = [
        "--  Generated by scripts/png-to-cursor.py from " + image + ".",
        "--  Don't edit it: change the picture or the script, and run the",
        "--  script again.",
        "",
        "package Trellis_Cursors.Rose with Pure is",
        "",
        "   --  The rose: trellis's cursor wherever no surface has chosen a",
        "   --  shape (#589). Its hotspot is the middle.",
        "",
        "   Hot_X : constant := %d;" % (len(rows) // 2),
        "   Hot_Y : constant := %d;" % (len(rows) // 2),
        "",
        "   Image : constant Cursor_Image :=",
    ]
    for i, row in enumerate(rows):
        opening = "     (" if i == 0 else "      "
        closing = ");" if i == len(rows) - 1 else ","
        lines.append(opening + '"' + row + '"' + closing)
    lines += ["", "end Trellis_Cursors.Rose;", ""]
    with open(path, "w", newline="\n") as out:
        out.write("\n".join(lines))


def main():
    parser = argparse.ArgumentParser(
        description="Make trellis's rose cursor from a picture of a rose.")
    parser.add_argument("--size", type=int, default=SIZE,
                        help="the cursor's width and height (%(default)s)")
    parser.add_argument("--dark", type=float, default=DARK_SHARE,
                        help="the share of a cell's rose that must be dark"
                             " for the cell to be black (a third)")
    parser.add_argument("image", nargs="?", default=DEFAULT_IMAGE)
    parser.add_argument("package", nargs="?", default=DEFAULT_PACKAGE)
    args = parser.parse_args()
    if not 1 <= args.size <= 48:
        sys.exit("--size: from 1 to 48, Trellis_Cursors.Max_Size")
    write_package(args.package, args.image,
                  cursor(args.image, args.size, args.dark))


if __name__ == "__main__":
    main()
