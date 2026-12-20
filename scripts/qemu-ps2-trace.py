# gdb script: log what QEMU's PS/2 keyboard does with each key, with the
# host's time, so that a test that lost a key shows where it went (#1830).
#
#   PS2LOG=FILE gdb -p QEMU_PID -batch -iex "set debuginfod enabled on" \
#       -x qemu-ps2-trace.py
#
# qemu-test-lib.sh runs it for each boot when PS2_TRACE is set. It needs
# gdb and QEMU's debug symbols (from debuginfod on Fedora, whose QEMU has
# no trace backend for -trace), and an x86_64 host: the breakpoints read
# the functions' arguments from rdi and esi.
#
# Each line is TIME followed by one of:
#
#   event scan_enabled=S count=N  a key event reached the keyboard
#   put BYTE count=N tr=T nhb=H q a byte went into QEMU's 16-byte queue,
#                                 which held N bytes
#   put BYTE ... DROP             the queue was full, and QEMU dropped
#                                 the byte without a word
#   read dev=D BYTE count=N       the guest read a byte from device D (the
#                                 keyboard or the mouse)
#   kbdwrite BYTE                 the guest sent the keyboard a command
#
# A key the test typed that has a DROP was lost in QEMU; one whose bytes
# were all read but which never reached the screen was lost in Rose.

import os
import time

import gdb

out = open(os.environ.get("PS2LOG", "ps2.log"), "w", buffering=1)


def log(*words):
    out.write("%.6f %s\n" % (time.time(), " ".join(str(w) for w in words)))


def value(expression):
    return int(gdb.parse_and_eval(expression))


class Put(gdb.Breakpoint):
    def stop(self):
        state = "((PS2KbdState*)$rdi)"
        code = value("$esi") & 0xff
        count = value(state + "->parent_obj.queue.count")
        translate = value(state + "->translate")
        high_bit = value(state + "->need_high_bit")
        # With translation, QEMU doesn't queue 0xf0; it sets the next
        # byte's high bit instead.
        if translate and code == 0xf0:
            queued = "nq"
        elif count >= 16:
            queued = "DROP"
        else:
            queued = "q"
        log("put", "%02x" % code, "count=%d" % count, "tr=%d" % translate,
            "nhb=%d" % high_bit, queued)
        return False


class Read(gdb.Breakpoint):
    def stop(self):
        state = "((PS2State*)$rdi)"
        count = value(state + "->queue.count")
        first = value(state + "->queue.rptr")
        data = value(state + "->queue.data[%d]" % first) & 0xff
        log("read", "dev=%x" % value("$rdi"), "%02x" % data,
            "count=%d" % count)
        return False


class Event(gdb.Breakpoint):
    def stop(self):
        state = "((PS2KbdState*)$rdi)"
        log("event", "scan_enabled=%d" % value(state + "->scan_enabled"),
            "count=%d" % value(state + "->parent_obj.queue.count"))
        return False


class Write(gdb.Breakpoint):
    def stop(self):
        log("kbdwrite", "%02x" % (value("$esi") & 0xff))
        return False


class Named(gdb.Breakpoint):
    def __init__(self, spec, name):
        super().__init__(spec, internal=True)
        self.name = name

    def stop(self):
        log(self.name)
        return False


gdb.execute("set pagination off")
gdb.execute("set confirm off")
gdb.execute("handle all nostop noprint pass")
Put("*ps2_put_keycode", internal=True)
Read("*ps2_read_data", internal=True)
Event("*ps2_keyboard_event", internal=True)
Write("*ps2_write_keyboard", internal=True)
for spec, name in (("*ps2_reset_keyboard", "reset_keyboard"),
                   ("*ps2_kbd_reset_hold", "kbd_reset_hold")):
    try:
        Named(spec, name)
    except gdb.error as error:
        log("nobreak", spec, error)
log("attached")
gdb.execute("continue")
log("detached")
