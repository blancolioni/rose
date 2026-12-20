"""Type text on the keyboard of a QEMU virtual machine.

usage: qemu-keys.py MONITOR_SOCKET TEXT
       qemu-keys.py MONITOR_SOCKET --key NAME...

MONITOR_SOCKET is the path of QEMU's monitor, a Unix socket (-monitor
unix:PATH,server,nowait). A line break in TEXT is the Return key. With
--key, each NAME is a key as QEMU's sendkey names it, such as up or
ctrl-s.

Keys are sent at a steady pace, whether or not a checkpoint is running.
Until ADR 0030, a key typed during a checkpoint could be lost, and this
waited for each checkpoint to end (#795, #807). It no longer does, so
the boot tests catch a key that goes missing.

With KEYLOG set to a file, each key is added to it as a line "TIME
sendkey NAME", with the host's time, to compare with the PS/2 trace
that qemu-test-lib.sh writes when PS2_TRACE is set (#1830).
"""

import os
import socket
import sys
import time

NAMES = {" ": "spc", "\n": "ret", "-": "minus", ".": "dot", ",": "comma",
         "_": "shift-minus", ":": "shift-semicolon", "/": "slash",
         ">": "shift-dot", "<": "shift-comma",
         "|": "shift-backslash", "&": "shift-7",
         # The rest of ASCII's symbols, on a US keyboard, for the scheme
         # command's test (#1037), which types Scheme.
         "(": "shift-9", ")": "shift-0", "*": "shift-8", "!": "shift-1",
         "@": "shift-2", "#": "shift-3", "$": "shift-4", "%": "shift-5",
         "^": "shift-6", "+": "shift-equal", "=": "equal",
         "?": "shift-slash", ";": "semicolon", "'": "apostrophe",
         '"': "shift-apostrophe", "`": "grave_accent",
         "~": "shift-grave_accent", "[": "bracket_left",
         "]": "bracket_right", "{": "shift-bracket_left",
         "}": "shift-bracket_right", "\\": "backslash"}


def key(character):
    if character in NAMES:
        return NAMES[character]
    if character.isupper():
        return "shift-" + character.lower()
    return character


def main():
    if len(sys.argv) > 2 and sys.argv[2] == "--key":
        keys = sys.argv[3:]
    else:
        keys = [key(character) for character in sys.argv[2]]
    connection = socket.socket(socket.AF_UNIX)
    connection.connect(sys.argv[1])
    connection.settimeout(1)
    log = None
    if os.environ.get("KEYLOG"):
        log = open(os.environ["KEYLOG"], "a", buffering=1)
    for name in keys:
        connection.sendall(("sendkey " + name + "\n").encode())
        if log:
            log.write("%.6f sendkey %s\n" % (time.time(), name))
        time.sleep(0.15)
    time.sleep(0.5)


main()
