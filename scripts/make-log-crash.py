#!/usr/bin/env python3
"""Make a disk image's checkpoint log look as a crash would have left it.

    make-log-crash.py IMAGE before|after

A commit writes the open segment's summary and the new entry's header,
and then the root (ADR 0064, sections 3 and 4).  The root has two
copies, and a commit writes the one that isn't the newest, so a crash
before the root's write, or during it, leaves the other copy, which
names the entry before.  A commit can also free segments that the
memory server has cleaned (section 7), which the root it writes no
longer holds.

Given an image whose last commit freed segments, so that its oldest
entry that can be restored is its last, this makes the image as it would
be had the system stopped:

  before   before the last commit's root reached the disk: the newer
           copy of the root is spoiled, as a write cut short would leave
           it, so the log takes the older copy, which names the entry
           before the last, and holds the segments that the last commit
           freed;
  after    after it: the image is left as it is.

It prints the location of the entry that restore has to choose:

    expect checkpoint at LOCATION

It is for scripts/test-log-crash.  The layouts are those that
check-log.py reads.
"""

import argparse
import importlib.util
import os
import sys

# Loading check-log.py as a module would leave its bytecode in
# scripts/__pycache__.
sys.dont_write_bytecode = True
HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location(
    "check_log", os.path.join(HERE, "check-log.py"))
check_log = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check_log)

CHECKSUM_OFFSET = 60


def main():
    parser = argparse.ArgumentParser(
        description="Make a log look as a crash would have left it.")
    parser.add_argument("image")
    parser.add_argument("case", choices=("before", "after"))
    args = parser.parse_args()

    with open(args.image, "r+b") as image:
        partition = check_log.find_log_partition(image)
        if partition is None:
            print("%s: no GPT log partition" % args.image)
            return 1
        log = check_log.Log(image, *partition)
        root, copies = check_log.read_root(log)
        if root is None:
            print("the log has no valid root")
            return 1
        other = copies[1 - root.copy]

        if root.oldest_sequence != root.last_sequence:
            print("the last commit, of entry %d, freed no segments: the "
                  "oldest entry that can be restored is %d"
                  % (root.last_sequence, root.oldest_sequence))
            return 1
        if not other.valid or other.sequence != root.sequence - 1 \
           or other.last_sequence != root.last_sequence - 1:
            print("the other copy of the root is not the one before the "
                  "last commit")
            return 1

        freed = [s for s in range(1, root.segment_count)
                 if root.is_free(s) and not other.is_free(s)]
        taken = [s for s in range(1, root.segment_count)
                 if not root.is_free(s) and other.is_free(s)]
        if not freed:
            print("the two copies of the root free the same segments")
            return 1
        print("the commit of entry %d took segments %s and freed %s"
              % (root.last_sequence, taken, freed))

        # The freed segments still hold what they held, since nothing has
        # been written after the last commit.
        for segment in freed:
            summary = log.page(segment * check_log.SEGMENT_PAGES)
            if check_log.u64(summary, 0) != check_log.SUMMARY_MAGIC \
               or check_log.u64(summary, 8) >= root.last_sequence:
                print("segment %d, which the last commit freed, has been "
                      "written since" % segment)
                return 1

        if args.case == "before":
            page = bytearray(log.page(root.copy))
            page[CHECKSUM_OFFSET:CHECKSUM_OFFSET + 4] = bytes(
                b ^ 0xFF for b in page[CHECKSUM_OFFSET:CHECKSUM_OFFSET + 4])
            image.seek(log.base + root.copy * check_log.PAGE_SIZE)
            image.write(bytes(page))
            print("spoiled copy %d of the root, sequence %d: the log takes "
                  "copy %d, sequence %d, whose last entry is %d"
                  % (root.copy, root.sequence, other.copy, other.sequence,
                     other.last_sequence))
            expect = other.last_entry
        else:
            expect = root.last_entry

        print("expect checkpoint at %d" % expect)
    return 0


if __name__ == "__main__":
    sys.exit(main())
