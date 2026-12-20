#!/usr/bin/env python3
"""Count the pixels of one colour on a framebuffer screen, from QEMU.

test-screen uses it to see what a graphical command drew, such as dial's
face (#1330), and that it has gone once the window is closed.  The screen
dump is fb-text.py's.

Usage: fb-count.py MONITOR RED GREEN BLUE [--centre [--digest]]

MONITOR is QEMU's monitor socket.  It writes the number of pixels whose
colour is exactly RED, GREEN, BLUE, each from 0 to 255.  With --centre,
it writes the mean column and row of those pixels after the count, so
that test-screen can see dial's second hand move (#1378).  With
--digest as well, it writes a digest of which pixels have the colour
after those, so that two drawings that differ in any pixel differ: two
times can draw the same number of pixels with the same centre (#1821).
"""

import hashlib
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))


def fb_text():
    """fb-text.py, as a module: its name isn't one that import takes."""
    spec = importlib.util.spec_from_file_location(
        "fb_text", os.path.join(HERE, "fb-text.py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main():
    digest = sys.argv[5:] == ["--centre", "--digest"]
    centre = digest or sys.argv[5:] == ["--centre"]
    if len(sys.argv) != 5 and not centre:
        print("usage: fb-count.py MONITOR RED GREEN BLUE "
              "[--centre [--digest]]",
              file=sys.stderr)
        return 2

    colour = bytes(int(value) for value in sys.argv[2:5])
    try:
        width, height, pixels = fb_text().screen_dump(sys.argv[1])
    except (OSError, ValueError):
        return 1

    count = 0
    columns = 0
    rows = 0
    found = hashlib.sha1()
    for offset in range(0, width * height * 3, 3):
        if pixels[offset:offset + 3] == colour:
            count += 1
            columns += (offset // 3) % width
            rows += (offset // 3) // width
            found.update((offset // 3).to_bytes(4, "little"))
    if centre:
        if count == 0:
            reading = [0, 0, 0]
        else:
            reading = [count, columns // count, rows // count]
        if digest:
            reading.append(found.hexdigest()[:12])
        print(*reading)
    else:
        print(count)
    return 0


if __name__ == "__main__":
    sys.exit(main())
