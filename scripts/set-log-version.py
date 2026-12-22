#!/usr/bin/env python3
"""Change the version that the checkpoint log's root records, on a disk image.

    set-log-version.py IMAGE [--add N]

Adds N (1 by default, and it may be negative) to the version in both
copies of the log's root, with their checksums worked out again, and
prints the version before and after.  It is for testing that a release
leaves alone a log that a later release wrote, in a version of the log
that it can't read (#1953): scripts/test-refuse raises the version, and
then erases the disk.

The log is found as check-log.py does.  A later release's root keeps the
magic and the version where they are, so only they are relied on.
"""

import argparse
import importlib.util
import os
import struct
import sys

# Loading check-log.py as a module would leave its bytecode in
# scripts/__pycache__.
sys.dont_write_bytecode = True

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location(
    "check_log", os.path.join(HERE, "check-log.py"))
check_log = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_log)

VERSION_OFFSET = 8
CHECKSUM_OFFSET = 60


def main():
    parser = argparse.ArgumentParser(
        description="Change the version of the checkpoint log's root.")
    parser.add_argument("image")
    parser.add_argument("--add", type=int, default=1)
    args = parser.parse_args()

    with open(args.image, "r+b") as image:
        partition = check_log.find_log_partition(image)
        if partition is None:
            print("%s: no GPT log partition" % args.image)
            return 1
        log = check_log.Log(image, *partition)

        for copy in (0, 1):
            page = bytearray(log.page(copy))
            if check_log.u64(page, 0) != check_log.ROOT_MAGIC:
                print("root copy %d has no root's magic" % copy)
                return 1
            version = check_log.u32(page, VERSION_OFFSET)
            new_version = version + args.add
            if new_version < 0:
                print("root copy %d: version %d can't go below 0"
                      % (copy, version))
                return 1
            struct.pack_into("<I", page, VERSION_OFFSET, new_version)
            struct.pack_into("<I", page, CHECKSUM_OFFSET,
                             check_log.root_checksum(bytes(page)))
            image.seek(log.base + copy * check_log.PAGE_SIZE)
            image.write(page)
            print("root copy %d: version %d, now %d"
                  % (copy, version, new_version))
    return 0


if __name__ == "__main__":
    sys.exit(main())
