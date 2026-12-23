"""Type on the USB keyboard of a QEMU virtual machine, and move its mouse.

usage: qemu-usb-input.py QMP_SOCKET --type TEXT
       qemu-usb-input.py QMP_SOCKET --hold KEY SECONDS
       qemu-usb-input.py QMP_SOCKET --move DX DY
       qemu-usb-input.py QMP_SOCKET --button BUTTON down|up

QMP_SOCKET is the path of QEMU's QMP socket (-qmp unix:PATH,server,
nowait), which qemu-test-lib.sh's start_qemu opens. The events go through
QMP's input-send-event, not the monitor's sendkey (#1779).

The boot tests' USB keyboard is bound to the display's console
(usb-kbd,display=vga), and the PS/2 keyboard isn't, so QEMU gives the keys
that come from no console, such as the monitor's sendkey, to the PS/2
keyboard, and those of the console vga to the USB keyboard. So the keys
are sent with "device": "vga", and reach the USB keyboard alone. TEXT is
lower-case letters, digits, spaces and line breaks, each a key pressed and
let go, at a pace that QEMU's queue of 16 keys for the USB keyboard keeps
up with: one change for each report that usb-hid reads.

--hold presses KEY, a QEMU qcode such as z, waits SECONDS, and lets it go,
for usb-hid's repeat.

A QEMU mouse can't be bound to a console. QEMU gives the mouse's events
to the mouse that was last switched on, which is the USB mouse from the
first time usb-hid polls it, so --move and --button send them with no
device. BUTTON is left, right or middle.
"""

import json
import socket
import sys
import time

NAMES = {" ": "spc", "\n": "ret"}

PACE = 0.06
# Seconds between two events of the USB keyboard: usb-uhci polls it every
# 10 ms, and QEMU sends one change in each report.


class QMP:
    def __init__(self, path):
        self.connection = socket.socket(socket.AF_UNIX)
        self.connection.connect(path)
        self.connection.settimeout(5)
        self.file = self.connection.makefile("r")
        self.file.readline()  # the greeting
        self.command("qmp_capabilities")

    def command(self, name, arguments=None):
        message = {"execute": name}
        if arguments is not None:
            message["arguments"] = arguments
        self.connection.sendall((json.dumps(message) + "\n").encode())
        while True:
            reply = json.loads(self.file.readline())
            if "return" in reply:
                return reply["return"]
            if "error" in reply:
                sys.exit("qemu-usb-input.py: %s: %s"
                         % (name, reply["error"].get("desc")))
            # An event, such as a device deleted: read on.

    def send(self, events, device=None):
        arguments = {"events": events}
        if device:
            arguments["device"] = device
        self.command("input-send-event", arguments)


def key_event(qcode, down):
    return {"type": "key",
            "data": {"down": down, "key": {"type": "qcode", "data": qcode}}}


def main():
    if len(sys.argv) < 3:
        sys.exit(__doc__.strip().splitlines()[2])
    qmp = QMP(sys.argv[1])
    what = sys.argv[2]
    if what == "--type":
        for character in sys.argv[3]:
            qcode = NAMES.get(character, character)
            qmp.send([key_event(qcode, True)], "vga")
            time.sleep(PACE)
            qmp.send([key_event(qcode, False)], "vga")
            time.sleep(PACE)
    elif what == "--hold":
        qmp.send([key_event(sys.argv[3], True)], "vga")
        time.sleep(float(sys.argv[4]))
        qmp.send([key_event(sys.argv[3], False)], "vga")
    elif what == "--move":
        qmp.send([{"type": "rel", "data": {"axis": "x",
                                           "value": int(sys.argv[3])}},
                  {"type": "rel", "data": {"axis": "y",
                                           "value": int(sys.argv[4])}}])
    elif what == "--button":
        qmp.send([{"type": "btn",
                   "data": {"down": sys.argv[4] == "down",
                            "button": sys.argv[3]}}])
    else:
        sys.exit(__doc__.strip().splitlines()[2])
    time.sleep(PACE)


main()
