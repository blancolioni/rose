"""Feed a QEMU virtual machine's COM2 from a named pipe, for serial-input.

usage: qemu-serial.py SOCKET FIFO

SOCKET is COM2's chardev, a Unix socket that QEMU listens on
(-chardev socket,path=SOCKET,server=on,wait=off). FIFO is a named pipe:
whatever is written to it goes to COM2, where serial-input, on a boot
with the kernel's serial-input argument, gives each character to input
as a key (#2378). qemu-test-lib.sh starts this with QEMU, and its
send_line writes a line and a carriage return to the pipe.

This stays connected for QEMU's whole run, because QEMU drops what it
hasn't yet given the guest when the client goes, and the UART takes one
byte at a time. While Rose doesn't read COM2, as in a checkpoint, the
bytes wait in the socket and in what this holds, and none are lost.
What the guest writes to COM2 comes back on the socket as well, and is
read and dropped: QEMU's logfile keeps the console's copy (CONSOLE).

The pipe is opened for reading and writing, so it never reaches an end
of file when a writer closes it. This ends when QEMU closes the socket,
or with an error if QEMU hasn't made it after 60 seconds.
"""

import os
import select
import socket
import sys
import time

path, fifo = sys.argv[1], sys.argv[2]

conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
deadline = time.time() + 60
while True:
    try:
        conn.connect(path)
        break
    except (FileNotFoundError, ConnectionRefusedError):
        if time.time() > deadline:
            sys.exit("qemu-serial.py: no socket at " + path)
        time.sleep(0.5)
conn.setblocking(False)

pipe = os.open(fifo, os.O_RDWR | os.O_NONBLOCK)
pending = b""
while True:
    writers = [conn] if pending else []
    readable, writable, _ = select.select([conn, pipe], writers, [])
    if conn in readable:
        try:
            if not conn.recv(4096):
                break
        except BlockingIOError:
            pass
        except ConnectionResetError:
            break
    if pipe in readable:
        try:
            pending += os.read(pipe, 4096)
        except BlockingIOError:
            pass
    if conn in writable and pending:
        try:
            sent = conn.send(pending)
            pending = pending[sent:]
        except BlockingIOError:
            pass
        except (BrokenPipeError, ConnectionResetError):
            break
