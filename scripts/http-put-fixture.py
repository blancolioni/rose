#!/usr/bin/env python3
"""The PUT half of the boot tests' HTTP server (#1431).

scripts/http-fixture.sh reads the request line and the head of each
request with the shell's read, one byte at a time, so the body is still
on standard input when it runs this for a PUT, with the method, the
target and the Transfer-Encoding and Content-Length fields as arguments.
It reads the body, chunked or with a length, and answers:

    /upload/NAME     201 Created, and the body is saved as NAME in
                     $ROSE_PUT_DIR, which scripts/qemu-test-lib.sh sets
    /forbidden/NAME  403 Forbidden, once the body has been read
    anything else    404 Not Found

A body that ends before its last chunk, as when the client closes the
connection to drop the PUT (ADR 0057, section 7), saves nothing, as a
server that writes to a temporary file and moves it into place does.
"""

import os
import sys


def read_line(stream):
    line = b""
    while not line.endswith(b"\n"):
        byte = stream.read(1)
        if not byte:
            return None
        line += byte
    return line.rstrip(b"\r\n")


def read_chunked(stream):
    """The body, or None if it ended before its last chunk."""
    body = b""
    while True:
        line = read_line(stream)
        if line is None:
            return None
        size = int(line.split(b";")[0], 16)
        if size == 0:
            # The trailer fields, up to the blank line.
            while True:
                trailer = read_line(stream)
                if trailer is None or trailer == b"":
                    return body
        data = stream.read(size)
        if len(data) < size:
            return None
        body += data
        if read_line(stream) is None:
            return None


def answer(status, reason, text):
    out = sys.stdout.buffer
    data = text.encode() + b"\n"
    out.write(b"HTTP/1.1 %d %s\r\n" % (status, reason.encode()))
    out.write(b"Content-Type: text/plain\r\n")
    out.write(b"Content-Length: %d\r\n" % len(data))
    out.write(b"Connection: close\r\n\r\n")
    out.write(data)
    out.flush()


def main():
    target = sys.argv[1]
    encoding = sys.argv[2].lower() if len(sys.argv) > 2 else ""
    length = sys.argv[3] if len(sys.argv) > 3 else ""
    stream = sys.stdin.buffer

    if encoding == "chunked":
        body = read_chunked(stream)
    elif length:
        body = stream.read(int(length))
        if len(body) < int(length):
            body = None
    else:
        body = None

    if body is None:
        return

    if target.startswith("/upload/"):
        name = os.path.basename(target)
        put_dir = os.environ.get("ROSE_PUT_DIR")
        if not name or not put_dir:
            answer(500, "Internal Server Error", "nowhere to put it")
            return
        os.makedirs(put_dir, exist_ok=True)
        with open(os.path.join(put_dir, name + ".part"), "wb") as f:
            f.write(body)
        os.replace(os.path.join(put_dir, name + ".part"),
                   os.path.join(put_dir, name))
        answer(201, "Created", "created")
    elif target.startswith("/forbidden/"):
        answer(403, "Forbidden", "forbidden")
    else:
        answer(404, "Not Found", "not found")


main()
