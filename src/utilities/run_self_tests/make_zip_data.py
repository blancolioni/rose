#!/usr/bin/env python3
# Write src/tests-zip_data.ads, the zip archives of run_self_tests' zip
# test (Tests.Zip, #1932): python3 make_zip_data.py src/tests-zip_data.ads

import io, struct, sys, zipfile

def ut(mtime):
    return struct.pack("<HHBI", 0x5455, 5, 1, mtime)

def good():
    b = io.BytesIO()
    with zipfile.ZipFile(b, "w") as z:
        d = zipfile.ZipInfo("docs/", (2024, 1, 2, 3, 4, 6))
        z.writestr(d, b"")
        z.writestr(zipfile.ZipInfo("docs/readme.txt", (2024, 1, 2, 3, 4, 6)),
                   b"first line\nsecond line\r\nthird", zipfile.ZIP_DEFLATED)
        z.writestr(zipfile.ZipInfo("docs/notes/deep.txt", (2024, 1, 2, 3, 4, 6)),
                   b"deep\n", zipfile.ZIP_STORED)
        h = zipfile.ZipInfo("hello.txt", (2023, 11, 14, 22, 13, 20))
        h.extra = ut(1700000000)
        z.writestr(h, b"hello, world\n", zipfile.ZIP_STORED)
        z.writestr(zipfile.ZipInfo("lines.txt", (2024, 1, 2, 3, 4, 6)),
                   b"".join(b"line %d\n" % i for i in range(1, 201)),
                   zipfile.ZIP_DEFLATED)
        z.writestr(zipfile.ZipInfo("pattern.bin", (2024, 1, 2, 3, 4, 6)),
                   bytes((i // 4096) % 256 for i in range(2621440)),
                   zipfile.ZIP_DEFLATED, compresslevel=9)
        z.writestr(zipfile.ZipInfo("packed.txt", (2024, 1, 2, 3, 4, 6)),
                   b"packed\n", zipfile.ZIP_BZIP2)
    return b.getvalue()

def bad():
    b = io.BytesIO()
    with zipfile.ZipFile(b, "w") as z:
        z.writestr("ok.txt", b"ok\n")
        z.writestr("a/../b.txt", b"b\n")
    return b.getvalue()

def ada(name, data, comment):
    out = ["   %s : constant Stream_Element_Array (1 .. %d) :=" % (name, len(data))]
    out += ["     " + l for l in comment]
    items = [str(x) for x in data]
    lines, line = [], "     ("
    for i, item in enumerate(items):
        piece = item + ("," if i < len(items) - 1 else ");")
        if len(line) + len(piece) + 1 > 78:
            lines.append(line.rstrip())
            line = "      "
        line += piece + " "
    lines.append(line.rstrip())
    return "\n".join(out + lines) + "\n"

g, x = good(), bad()
print(len(g), len(x), file=sys.stderr)
text = """--  Generated with Python's zipfile by make_zip_data.py, beside src:
--  python3 make_zip_data.py src/tests-zip_data.ads. The archives that
--  Tests.Zip writes to a file of the zip kind (#1932).

with Ada.Streams;

package Tests.Zip_Data is

   use Ada.Streams;

""" + ada("Good", g, [
"--  docs/ (with an entry of its own), docs/readme.txt (deflated, three",
"--  lines, the second ending in CR LF, the last with no line feed),",
"--  docs/notes/deep.txt (stored, under a directory with no entry),",
"--  hello.txt (stored, modified at 1700000000 by its extended",
"--  timestamp), lines.txt (deflated, 200 lines \"line N\"), packed.txt",
"--  (bzip2, which can't be read) and pattern.bin (deflated, 2.5 MiB",
"--  whose byte N, from 0, is (N / 4096) mod 256)."]) + "\n" + ada("Bad", x, [
"--  ok.txt and a/../b.txt, whose name refuses the archive."]) + """
end Tests.Zip_Data;
"""
open(sys.argv[1], "w", encoding="utf-8", newline="\n").write(text)
