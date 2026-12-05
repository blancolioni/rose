#!/usr/bin/env python3
"""Convert a PNG to a QOI image (ADR 0051, section 3; #705).

    scripts/png-to-qoi.py [--pixels FILE] IMAGE.png IMAGE.qoi

Trellis draws QOI images, which Rose.Images.QOI decodes; the build makes
them from PNGs with this, so only the PNG is committed. The QOI format is
at https://qoiformat.org/qoi-specification.pdf.

The QOI file has three channels if the PNG has no alpha, and four if it
has. The colour space is sRGB with linear alpha (0). Once written, the
QOI file is decoded again and checked against the PNG's pixels.

--pixels FILE also writes the pixels to FILE, four bytes each, alpha,
red, green and blue, row by row from the top: what Rose.Images.QOI should
decode the QOI file to. Its host test (make test-qoi) compares them.

Only the standard library is used: the PNG is decoded here (8-bit RGB or
RGBA, not interlaced), as scripts/png-to-cursor.py does, with alpha kept.
"""

import argparse
import struct
import sys
import zlib

MAX_SIDE = 4096
# Rose.Images.QOI's Max_Side: a larger image is refused here too.

MAGIC = b"qoif"
END_MARKER = b"\x00" * 7 + b"\x01"

OP_INDEX = 0x00
OP_DIFF = 0x40
OP_LUMA = 0x80
OP_RUN = 0xC0
OP_RGB = 0xFE
OP_RGBA = 0xFF


def read_png(path):
    """The picture as (width, height, channels, pixels): pixels is a list
    of (r, g, b, a) tuples, row by row; a is 255 if channels is 3."""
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
    pixels = []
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
        for x in range(width):
            px = line[x * channels:x * channels + channels]
            pixels.append(tuple(px) if channels == 4 else tuple(px) + (255,))
        previous = line
    return width, height, channels, pixels


def index_position(px):
    r, g, b, a = px
    return (r * 3 + g * 5 + b * 7 + a * 11) % 64


def encode(width, height, channels, pixels):
    """The QOI file's bytes."""
    out = bytearray(MAGIC + struct.pack(">IIBB", width, height, channels, 0))
    index = [(0, 0, 0, 0)] * 64
    previous = (0, 0, 0, 255)
    run = 0
    last = len(pixels) - 1
    for i, px in enumerate(pixels):
        if px == previous:
            run += 1
            if run == 62 or i == last:
                out.append(OP_RUN | (run - 1))
                run = 0
            continue
        if run > 0:
            out.append(OP_RUN | (run - 1))
            run = 0
        position = index_position(px)
        if index[position] == px:
            out.append(OP_INDEX | position)
        else:
            index[position] = px
            r, g, b, a = px
            if a == previous[3]:
                dr = (r - previous[0] + 128) % 256 - 128
                dg = (g - previous[1] + 128) % 256 - 128
                db = (b - previous[2] + 128) % 256 - 128
                dr_dg = dr - dg
                db_dg = db - dg
                if -2 <= dr <= 1 and -2 <= dg <= 1 and -2 <= db <= 1:
                    out.append(OP_DIFF | (dr + 2) << 4 | (dg + 2) << 2
                               | (db + 2))
                elif -32 <= dg <= 31 and -8 <= dr_dg <= 7 \
                        and -8 <= db_dg <= 7:
                    out.append(OP_LUMA | (dg + 32))
                    out.append((dr_dg + 8) << 4 | (db_dg + 8))
                else:
                    out += bytes((OP_RGB, r, g, b))
            else:
                out += bytes((OP_RGBA, r, g, b, a))
        previous = px
    out += END_MARKER
    return bytes(out)


def decode(data):
    """(width, height, pixels) from a QOI file's bytes, to check encode."""
    if data[:4] != MAGIC:
        raise ValueError("not a QOI image")
    width, height, _, _ = struct.unpack(">IIBB", data[4:14])
    index = [(0, 0, 0, 0)] * 64
    px = (0, 0, 0, 255)
    pixels = []
    pos = 14
    count = width * height
    while len(pixels) < count:
        op = data[pos]
        pos += 1
        if op == OP_RGB:
            px = tuple(data[pos:pos + 3]) + (px[3],)
            pos += 3
        elif op == OP_RGBA:
            px = tuple(data[pos:pos + 4])
            pos += 4
        elif op & 0xC0 == OP_INDEX:
            px = index[op]
        elif op & 0xC0 == OP_DIFF:
            px = ((px[0] + (op >> 4 & 3) - 2) % 256,
                  (px[1] + (op >> 2 & 3) - 2) % 256,
                  (px[2] + (op & 3) - 2) % 256, px[3])
        elif op & 0xC0 == OP_LUMA:
            second = data[pos]
            pos += 1
            dg = (op & 63) - 32
            px = ((px[0] + dg + (second >> 4) - 8) % 256,
                  (px[1] + dg) % 256,
                  (px[2] + dg + (second & 15) - 8) % 256, px[3])
        else:
            pixels.extend([px] * ((op & 63) + 1))
            index[index_position(px)] = px
            continue
        index[index_position(px)] = px
        pixels.append(px)
    if len(pixels) != count or data[pos:] != END_MARKER:
        raise ValueError("bad length or end marker")
    return width, height, pixels


def main():
    parser = argparse.ArgumentParser(
        description="Convert a PNG to a QOI image.")
    parser.add_argument("--pixels", metavar="FILE",
                        help="also write the pixels, ARGB, to FILE")
    parser.add_argument("png")
    parser.add_argument("qoi")
    args = parser.parse_args()

    width, height, channels, pixels = read_png(args.png)
    if not (1 <= width <= MAX_SIDE and 1 <= height <= MAX_SIDE):
        sys.exit("%s: %d by %d is larger than %d by %d"
                 % (args.png, width, height, MAX_SIDE, MAX_SIDE))
    data = encode(width, height, channels, pixels)
    if decode(data) != (width, height, pixels):
        sys.exit(args.png + ": the QOI image doesn't decode to the PNG")
    with open(args.qoi, "wb") as f:
        f.write(data)
    if args.pixels:
        with open(args.pixels, "wb") as f:
            f.write(b"".join(bytes((a, r, g, b)) for r, g, b, a in pixels))


if __name__ == "__main__":
    main()
