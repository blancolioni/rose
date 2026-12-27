#!/usr/bin/env python3
"""The NTP servers of the NTP boot test (scripts/test-ntp-boot, #1885).

    python3 scripts/ntp-fixture.py DIR

It answers NTP requests on two UDP ports of the host's loopback, which the
kernel chooses, so that runs side by side don't share them. A guest under
QEMU's user-mode network reaches them as 10.0.2.2:PORT, since QEMU sends a
datagram to 10.0.2.2 to the host's loopback. The two ports are two servers
to ntp, which corrects the clock only when two agree.

It writes the ports to DIR/ports, as "PORT1 PORT2", once it is listening,
and a line to DIR/requests for each request that it answers. It reads
DIR/mode for each request, so that the test can change its answers
between requests:

    good          the host's time
    offset N      the host's time plus N seconds, which may be negative
    at N          N seconds after 1970, whatever the host's time
    stratum16     the host's time, with stratum 16: not synchronised
    kod CODE      a Kiss-o'-Death, stratum 0 with CODE, such as DENY

A missing or unreadable mode is "good". It runs until it is killed.
"""

import os
import select
import socket
import struct
import sys
import time

NTP_EPOCH = 2208988800  # 1900-01-01 to 1970-01-01, in seconds


def read_mode(directory):
    try:
        with open(os.path.join(directory, "mode")) as f:
            words = f.read().split()
    except OSError:
        words = []
    return words or ["good"]


def timestamp(seconds):
    whole = int(seconds // 1)
    fraction = int((seconds - whole) * 2 ** 32) & 0xFFFFFFFF
    return ((whole + NTP_EPOCH) & 0xFFFFFFFF) << 32 | fraction


def answer(request, mode):
    if len(request) < 48:
        return None
    first = request[0]
    version = (first >> 3) & 7
    if first & 7 != 3:
        return None
    origin = request[40:48]

    now = time.time()
    stratum = 2
    reference = b"\x7f\x00\x00\x01"
    if mode[0] == "offset":
        now += float(mode[1])
    elif mode[0] == "at":
        now = float(mode[1])
    elif mode[0] == "stratum16":
        stratum = 16
    elif mode[0] == "kod":
        stratum = 0
        reference = mode[1].encode("ascii")[:4].ljust(4, b"\0")

    stamp = timestamp(now)
    return struct.pack(
        "!BBbbII4sQ8sQQ",
        (0 << 6) | (version << 3) | 4,  # no leap warning, server
        stratum,
        request[2],  # poll
        -20,  # precision, about a microsecond
        0,  # root delay
        0x100,  # root dispersion
        reference,
        stamp,  # reference time
        origin,
        stamp,  # receive time
        stamp)  # transmit time


def main():
    directory = sys.argv[1]
    servers = []
    for _ in range(2):
        s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        s.bind(("127.0.0.1", 0))
        servers.append(s)

    ports = " ".join(str(s.getsockname()[1]) for s in servers)
    with open(os.path.join(directory, "ports.new"), "w") as f:
        f.write(ports + "\n")
    os.rename(os.path.join(directory, "ports.new"),
              os.path.join(directory, "ports"))

    while True:
        ready, _, _ = select.select(servers, [], [])
        for s in ready:
            request, peer = s.recvfrom(512)
            mode = read_mode(directory)
            reply = answer(request, mode)
            if reply is None:
                continue
            s.sendto(reply, peer)
            with open(os.path.join(directory, "requests"), "a") as f:
                f.write("%d %s\n" % (s.getsockname()[1], " ".join(mode)))


if __name__ == "__main__":
    main()
