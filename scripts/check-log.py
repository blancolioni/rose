#!/usr/bin/env python3
"""Check the checkpoint log on a Rose disk image.

Finds the log partition in the image's GPT and reads the log the way the
log server's startup does (ADR 0064): the newer valid copy of the root,
at log page 0 or 1, then the entry headers, from the root's last entry
back through each one's previous entry, as far as the oldest entry that
can be restored, which the root records.  An entry is a chain of
256-page segments, each with a summary page that tags its other pages.

Each entry should be a checkpoint: the kernel's tables, the storage
server's region table, then the memory server's tables and pages.
Each server's tables are found by the tags in the segments' summaries,
as restore finds them.  The check is that each part's header agrees
with what follows it, that the memory server's processes include the
kernel's, that their segments' regions are in the region table, that
the pages between the tables are the memory server's process pages and
index pages, and that its shared header pages (ADR 0025) and the pages
they list account for the rest of the entry.  An entry's segments have
to be its own and not free in the root.

The memory server may have saved processes that the kernel did not: the
kernel leaves out a process that is still starting or has been killed
(#543, #703), and the memory server doesn't know about those states.
Restore leaves such a process out, with its pages, so the check allows
them, and names them in the entry's description (#723).

If the oldest entry listed is not the log's first, the log has been
cleaned: the first listed entry is taken as it is, for the pages that
it doesn't hold itself, but every page of its index, and every page
it names, has to be in a segment of the log that is not free.  Each
entry after that is checked against the one before.

The last entry is the checkpoint that a restore reads: its index has to
name only pages in the log.  The script also says how many shared pages
that restore loads, which is the number that restore's "shared pages"
reports, for scripts/test-log-crash.

The checks of an entry count its pages from 0, not counting the
segments' summaries; an entry is named by the log page of its header.

The layouts are those of src/servers/log/src/log-header.ads,
src/base/rose-checkpoints.ads and
src/library/kernelapi/devices/rose-devices-gpt.adb.

Usage: check-log.py [-v] [--table-margin PAGES] IMAGE

With -v, it also lists the processes in each entry's kernel tables and
its index pages, and counts each segment's tags.  At the end it lists
each segment that isn't free, as

    segment SEGMENT holds entry SEQUENCE, LIVE live pages

where SEQUENCE is from the segment's summary, and LIVE is from the table
of segment usage in the last entry's memory tables (ADR 0064, section
5), or "?" if that entry has no such table.  scripts/test-log-clean
reads these lines.

With --table-margin, an entry whose tables, the kernel's, the storage
server's and the memory server's, take more than PAGES pages is
inconsistent: the log's reserve has room for that many
(Rose.Limits.Log_Table_Margin; ADR 0064, section 11).  Pages that an
entry's table map names in earlier entries count, since the first
checkpoint after a restore writes them all.

Exits with status 1 if the image has no valid log, or if any entry is
inconsistent.
"""

import argparse
import struct
import sys

BLOCK_SIZE = 512
PAGE_SIZE = 4096

GPT_MAGIC = 0x5452415020494645
LOG_TYPE = (0xE4BA963D64FDCF54, 0x4091DD328E257A2F)

ROOT_MAGIC = 0x524F4F544C4F4734
ENTRY_MAGIC = 0x7E753634A3568547
LOG_VERSION = 5                 # Rose.Checkpoints.Log_Format_Version
OLDEST_LOG_VERSION = 4          # and Oldest_Log_Format_Version
SEGMENT_PAGES = 256             # Rose.Limits.Segment_Pages
SUMMARY_MAGIC = 0x5345474D53554D31

# Rose.Checkpoints.Log_Tag_Kind.
TAG_UNUSED = 0
TAG_PROCESS_PAGE = 1
TAG_INDEX_PAGE = 2
TAG_SHARED_PAGE = 3
TAG_TABLES = 4
TAG_LISTING = 5
TAG_ENTRY_HEADER = 6
TAG_NAMES = ["unused", "process", "index", "shared", "tables", "listing",
             "header"]
TABLES_OF_KERNEL = 0
TABLES_OF_MEM = 1
TABLES_OF_MAP = 2

# An entry's table map (Rose.Checkpoints.Table_Map_Page, ADR 0064,
# section 10).
TABLE_MAP_MAGIC = 0x5441424C454D4150
MAP_ENTRIES_PER_PAGE = (PAGE_SIZE - 24) // 8
MAX_MAPPED_PAGES = 4 * MAP_ENTRIES_PER_PAGE
MAP_INDEX_BITS = 24
IS_LAST_HEADER_PAGE = 0x0001
INDEX_ENTRIES_PER_PAGE = 1024
DIRECTORY_SLOT = 0xFFFF
SHARED_HEADER_MAGIC = 0x5348415245445031
MAX_SHARED_REFERENCES = (PAGE_SIZE - 16) // 12
SHARED_PAGE_SAVED = 1
SHARED_PAGE_RELEASED = 2

STORE_TABLE_MAGIC = 0x53544F5245544231
STORE_TABLE_VERSION = 9
OLDEST_STORE_TABLE_VERSION = 8
VERSION_8_SLOTS = 1023          # Rose.Checkpoints.Version_8_Slots (#1444)
GENERATIONS_PER_PAGE = PAGE_SIZE // 2
RETIRED_GENERATION = 2 ** 15 - 1  # Rose.Checkpoints.Retired_Generation
MAX_PROCESSES = 96              # Rose.Limits.Max_Processes
REGIONS_PER_PAGE = PAGE_SIZE // 32
BANKS_PER_PAGE = PAGE_SIZE // 32
MAX_TREE_HEIGHT = 7
MAX_STORE_PAGES = 2 ** 20

MEM_TABLE_MAGIC = 0x4D454D5441424C31
MEM_TABLE_VERSION = 3
MEM_HAS_SHARED_PAGES = 0x0001
MEM_HAS_INDEX = 0x0002
MEM_PROCESS_MAGIC = 0x4D50524F43455331
MAX_SAVED_SEGMENTS = 32

KERNEL_TABLE_MAGIC = 0x4B5441424C455331
KERNEL_TABLE_VERSION = 20
MAX_SAVED_INTERRUPTS = 32
RECORDS_PER_PAGE = PAGE_SIZE // 4
MAX_RECORD_PAGES = 4
MAX_RECORD_DEPTH = 8
BOOT_ENDPOINTS_PER_PAGE = PAGE_SIZE // 16
MAX_BOOT_ENDPOINT_PAGES = 4
RECORD_USED = 1
PROCESS_RECORD_MAGIC = 0x50524F4345535331
MEMBER_PAGE_MAGIC = 0x4D454D4245525331   # Rose.Checkpoints.Member_Page_Magic
CAPS_PER_PAGE = PAGE_SIZE // 20

# Rose.Kernel.Processes.Process_State, in order.
PROCESS_STATES = ["available", "starting", "ready", "running", "blocked",
                  "interrupted", "faulted", "killed"]


def u32(data, offset):
    return struct.unpack_from("<I", data, offset)[0]


def u64(data, offset):
    return struct.unpack_from("<Q", data, offset)[0]


def find_log_partition(image):
    """Return (first block, last block) of the log partition, or None."""
    image.seek(BLOCK_SIZE)
    header = image.read(BLOCK_SIZE)
    if u64(header, 0) != GPT_MAGIC:
        return None
    # Rose.Devices.GPT always keeps the entries in block 2, and leaves
    # the header's partition entry LBA as zero.
    count = u32(header, 80)
    entry_size = u32(header, 84)
    image.seek(2 * BLOCK_SIZE)
    table = image.read(count * entry_size)
    for i in range(count):
        entry = table[i * entry_size:(i + 1) * entry_size]
        if (u64(entry, 0), u64(entry, 8)) == LOG_TYPE:
            return u64(entry, 32), u64(entry, 40)
    return None


class Log:

    def __init__(self, image, first_block, last_block):
        self.image = image
        self.base = first_block * BLOCK_SIZE
        self.page_count = ((last_block - first_block + 1) * BLOCK_SIZE
                           // PAGE_SIZE)
        self.segment_count = self.page_count // SEGMENT_PAGES

    def page(self, location):
        """The log page at location."""
        self.image.seek(self.base + location * PAGE_SIZE)
        return self.image.read(PAGE_SIZE)

    absolute = page


def root_checksum(page):
    """FNV-1a over the page's 32-bit words, with the checksum's word,
    the 16th, as 0 (Log.Server.Checksum)."""
    value = 0x811C9DC5
    for i, word in enumerate(struct.unpack_from("<1024I", page)):
        value = ((value ^ (0 if i == 15 else word)) * 0x01000193) \
            & 0xFFFFFFFF
    return value


class Root:

    def __init__(self, page):
        self.magic = u64(page, 0)
        self.version = u32(page, 8)
        self.copy = u32(page, 12)
        self.generation = u64(page, 16)
        self.sequence = u64(page, 24)
        self.last_entry = u64(page, 32)
        self.last_sequence = u64(page, 40)
        self.oldest_sequence = u64(page, 48)
        self.segment_count = u32(page, 56)
        self.checksum = u32(page, 60)
        self.valid = (self.magic == ROOT_MAGIC
                      and OLDEST_LOG_VERSION <= self.version
                      <= LOG_VERSION
                      and self.checksum == root_checksum(page))
        bitmap = page[64:]
        # A packed array of Boolean has element 0 in the lowest bit.
        if self.segment_count > len(bitmap) * 8:
            self.valid = False
            self.segment_count = len(bitmap) * 8
        self.free = [bool(bitmap[s // 8] >> (s % 8) & 1)
                     for s in range(self.segment_count)]

    def is_free(self, segment):
        return segment >= self.segment_count or self.free[segment]


def read_root(log):
    """Return (the root the log server takes, the two copies), or None
    for the root if neither copy is valid."""
    copies = [Root(log.page(0)), Root(log.page(1))]
    valid = [root for root in copies if root.valid]
    if not valid:
        return None, copies
    return max(valid, key=lambda root: root.sequence), copies


class Entry:
    """An entry of the log, which the checks read as its pages from 0.

    From version 5, an entry's tables are written only where they changed
    (ADR 0064, section 10): its table map names, for some of its pages,
    a table page that an earlier entry wrote, or a copy made at commit.
    pages has the location of each of the entry's pages, as Log_Reader
    numbers them; physical_pages has the pages in its segments, which end
    with the copies and the map; mapped is {index from 0: (owner,
    location)}; and map_problem says what is wrong with the map, or is
    None."""

    def __init__(self, log, location, page):
        self.log = log
        self.location = location
        self.magic = u64(page, 0)
        self.version = u32(page, 8)
        self.flags = u32(page, 12)
        self.generation = u64(page, 16)
        self.sequence = u64(page, 24)
        self.previous = u64(page, 32)
        self.pages_in_header = u64(page, 40)
        self.start_sequence = u64(page, 48)
        self.segment_count = u32(page, 56)
        self.map_count = u32(page, 60)
        self.segments = []
        self.physical_pages = []
        for value in struct.unpack_from(
                "<%dI" % min(self.segment_count, 1008), page, 64):
            segment, count = value // SEGMENT_PAGES, value % SEGMENT_PAGES
            self.segments.append((segment, count))
            self.physical_pages.extend(segment * SEGMENT_PAGES + slot
                                       for slot in range(1, count + 1))
        self.page_count = log.page_count
        self.tags = {}
        self.mapped = {}
        self.map_problem = None
        self.map_pages = 0
        self.pages = list(self.physical_pages)
        if self.map_count:
            self.read_map()

    def read_map(self):
        """Read the entry's table map, and number its pages as the log
        server does."""
        count = self.map_count
        self.map_pages = (count + MAP_ENTRIES_PER_PAGE - 1) \
            // MAP_ENTRIES_PER_PAGE
        if count > MAX_MAPPED_PAGES or count > self.pages_in_header \
           or self.map_pages > len(self.physical_pages):
            self.map_problem = "its map of %d pages doesn't fit" % count
            return
        entries = []
        for at in self.physical_pages[-self.map_pages:]:
            page = self.log.page(at)
            if u64(page, 0) != TABLE_MAP_MAGIC or u64(page, 8) != \
               self.sequence:
                self.map_problem = "log page %d is not its map" % at
                return
            used = u32(page, 16)
            if used > MAP_ENTRIES_PER_PAGE:
                self.map_problem = "map page %d has %d entries" % (at, used)
                return
            entries.extend(struct.unpack_from("<%dI" % (2 * used), page,
                                              24)[i:i + 2]
                           for i in range(0, 2 * used, 2))
        if len(entries) != count:
            self.map_problem = "its map has %d entries, not %d" \
                % (len(entries), count)
            return
        indexes = [value & ((1 << MAP_INDEX_BITS) - 1)
                   for value, _ in entries]
        if indexes != sorted(set(indexes)) or not indexes[0] >= 1 \
           or indexes[-1] > self.pages_in_header:
            self.map_problem = "its map's indexes are out of order"
            return
        data = self.pages_in_header - count
        if data + self.map_pages > len(self.physical_pages):
            self.map_problem = ("its header counts %d pages, %d of them "
                                "mapped, but its segments have %d"
                                % (self.pages_in_header, count,
                                   len(self.physical_pages)))
            return
        self.mapped = {(value & ((1 << MAP_INDEX_BITS) - 1)) - 1:
                       (value >> MAP_INDEX_BITS, location)
                       for value, location in entries}
        pages = []
        physical = iter(self.physical_pages)
        for index in range(self.pages_in_header):
            if index in self.mapped:
                pages.append(self.mapped[index][1])
            else:
                pages.append(next(physical))
        self.pages = pages

    def is_entry(self, root, sequence):
        return (self.magic == ENTRY_MAGIC
                and OLDEST_LOG_VERSION <= self.version <= LOG_VERSION
                and self.generation == root.generation
                and self.sequence == sequence)

    def page(self, index):
        """The entry's page index, from 0, or None past its end."""
        if not 0 <= index < len(self.pages):
            return None
        return self.log.page(self.pages[index])

    def physical(self, index):
        """The log page of the entry's page index."""
        return self.pages[index]

    def absolute(self, location):
        return self.log.page(location)

    def tag(self, index):
        return self.tags.get(self.pages[index])


def walk_entries(log, root):
    """Return (the entries that the log server lists, oldest first, a
    description of why the walk stopped early or None): from the root's
    last entry back to its oldest that can be restored."""
    entries = []
    location = root.last_entry
    sequence = root.last_sequence
    while location and sequence >= root.oldest_sequence:
        if not SEGMENT_PAGES <= location < log.page_count \
           or len(entries) > log.segment_count:
            return entries[::-1], ("entry %d names a header at %d, outside "
                                   "the log" % (sequence, location))
        entry = Entry(log, location, log.page(location))
        if not entry.is_entry(root, sequence):
            return entries[::-1], ("the header of entry %d, at %d, is not "
                                   "one" % (sequence, location))
        entries.append(entry)
        location = entry.previous
        sequence -= 1
    if location and sequence + 1 > root.oldest_sequence:
        return entries[::-1], ("the entries stop at sequence %d, before "
                               "the oldest that can be restored, %d"
                               % (sequence + 1, root.oldest_sequence))
    return entries[::-1], None


def read_tags(entry):
    """Read the summaries of entry's segments into entry.tags, and check
    them.  Returns a description of what is wrong, or None."""
    last = len(entry.segments) - 1
    for number, (segment, count) in enumerate(entry.segments):
        base = segment * SEGMENT_PAGES
        summary = entry.log.page(base)
        if u64(summary, 0) != SUMMARY_MAGIC:
            return "segment %d has no summary" % segment
        if u64(summary, 8) != entry.sequence:
            return ("segment %d: its summary is of entry %d"
                    % (segment, u64(summary, 8)))
        used = count + 1 if number == last else count
        for slot in range(1, SEGMENT_PAGES):
            kind, owner, item = struct.unpack_from("<IIQ", summary,
                                                   16 * slot)
            if slot <= count:
                if kind in (TAG_UNUSED, TAG_ENTRY_HEADER) \
                   or kind >= len(TAG_NAMES):
                    return ("log page %d: tagged %d, in the entry's pages"
                            % (base + slot, kind))
                entry.tags[base + slot] = (kind, owner, item)
            elif slot == used:
                if base + slot != entry.location:
                    return ("the header is at %d, not after the last page, "
                            "%d" % (entry.location, base + slot - 1))
                if (kind, item) != (TAG_ENTRY_HEADER, entry.sequence):
                    return "log page %d: the header is tagged %s" \
                        % (entry.location, (kind, owner, item))
            elif kind != TAG_UNUSED:
                return ("log page %d: tagged %d, after the entry's pages"
                        % (base + slot, kind))
    if entry.map_problem:
        return entry.map_problem
    for index, (owner, at) in sorted(entry.mapped.items()):
        segment, slot = divmod(at, SEGMENT_PAGES)
        summary = entry.log.page(segment * SEGMENT_PAGES)
        if slot == 0 or u64(summary, 0) != SUMMARY_MAGIC:
            return ("page %d: mapped to log page %d, not in a segment"
                    % (index, at))
        kind, tag_owner, item = struct.unpack_from("<IIQ", summary,
                                                   16 * slot)
        if kind != TAG_TABLES or tag_owner != owner:
            return ("page %d: mapped to log page %d, tagged %s, not as "
                    "tables of %d" % (index, at, (kind, tag_owner, item),
                                      owner))
        entry.tags[at] = (kind, tag_owner, item)
    return None


def check_segments(log, root, entries):
    """Check that each entry's segments are in the log, not free and its
    own, and that its header counts its pages.  Returns (problems,
    {segment: entry sequence})."""
    problems = []
    owner = {}
    for entry in entries:
        if not entry.segments:
            problems.append("entry %d has no segments" % entry.sequence)
            continue
        for segment, count in entry.segments:
            if not 1 <= segment < root.segment_count:
                problems.append("entry %d: segment %d is not in the log"
                                % (entry.sequence, segment))
            elif root.is_free(segment):
                problems.append("entry %d: segment %d is free"
                                % (entry.sequence, segment))
            if segment in owner:
                problems.append("entry %d: segment %d is entry %d's too"
                                % (entry.sequence, segment, owner[segment]))
            owner[segment] = entry.sequence
            if count >= SEGMENT_PAGES:
                problems.append("entry %d: segment %d has %d pages"
                                % (entry.sequence, segment, count))
        if entry.map_problem:
            problems.append("entry %d: %s" % (entry.sequence,
                                              entry.map_problem))
        elif entry.map_count == 0 \
                and entry.pages_in_header != len(entry.pages):
            problems.append("entry %d: its header counts %d pages, its "
                            "segments %d" % (entry.sequence,
                                             entry.pages_in_header,
                                             len(entry.pages)))
        for index, (_, at) in sorted(entry.mapped.items()):
            segment = at // SEGMENT_PAGES
            if not 1 <= segment < root.segment_count \
               or root.is_free(segment):
                problems.append("entry %d: its page %d is mapped to log "
                                "page %d, in a free segment"
                                % (entry.sequence, index, at))
                break
    return problems, owner


def describe_page(page):
    return "an empty page" if not any(page) else "something else"


def check_records(log, first, count):
    """Check the derivation records, in the pages that start at first.

    Returns a description of what is wrong, or None.  A record that is used
    is one level below its parent, which is used, with at most eight levels,
    as the kernel checks when it restores them."""
    records = []
    for i in range(count):
        if i % RECORDS_PER_PAGE == 0:
            page = log.page(first + i // RECORDS_PER_PAGE)
        parent, flags = struct.unpack_from("<HH", page,
                                           (i % RECORDS_PER_PAGE) * 4)
        records.append((parent, flags))

    for number, (parent, flags) in enumerate(records, 1):
        if not flags & RECORD_USED:
            continue
        current, steps = number, 0
        while current:
            if current > count or not records[current - 1][1] & RECORD_USED \
               or steps == MAX_RECORD_DEPTH:
                return "derivation record %d is not %d levels or fewer " \
                    "below a root" % (number, MAX_RECORD_DEPTH)
            steps += 1
            current = records[current - 1][0]
    return None


def check_kernel_tables(log, first, last, verbose):
    """Check the kernel's tables at the start of an entry whose pages are
    first .. last.

    Returns (ok, description, page count, object ids)."""
    oids = set()
    page = log.page(first)
    if u64(page, 0) != KERNEL_TABLE_MAGIC:
        return False, ("location %d: expected the kernel's tables, found %s"
                       % (first, describe_page(page))), 0, oids
    version = u32(page, 8)
    if not 2 <= version <= KERNEL_TABLE_VERSION:
        return False, "kernel tables version %d" % version, 0, oids
    page_count = u32(page, 12)
    process_count = u32(page, 16)
    if first + page_count - 1 > last:
        return False, ("kernel tables of %d pages run past the entry"
                       % page_count), 0, oids

    # Version 6 has the derivation records after the header page.
    record_pages = 0
    record_count = 0
    if version >= 6:
        record_pages = u32(page, 32)
        record_count = u32(page, 36)
        if record_pages > MAX_RECORD_PAGES \
           or record_pages != (record_count + RECORDS_PER_PAGE - 1) \
           // RECORDS_PER_PAGE:
            return False, ("kernel tables: %d derivation records do not "
                           "fit %d pages" % (record_count, record_pages)), \
                0, oids
        problem = check_records(log, first + 1, record_count)
        if problem:
            return False, "kernel tables: " + problem, 0, oids

    # Version 20 has the boot servers' endpoints after the derivation
    # records (ADR 0080): their page count and entry count follow
    # Saved_Tick in the header.
    boot_pages = 0
    if version >= 20:
        boot_pages = u32(page, 584)
        boot_count = u32(page, 588)
        if boot_pages > MAX_BOOT_ENDPOINT_PAGES \
           or boot_pages != (boot_count + BOOT_ENDPOINTS_PER_PAGE - 1) \
           // BOOT_ENDPOINTS_PER_PAGE:
            return False, ("kernel tables: %d boot server endpoints do "
                           "not fit %d pages" % (boot_count, boot_pages)), \
                0, oids

    # Version 18 has a page of open calls after the cap pages of a process
    # that has any (#1068). Its count is the record field after
    # Ignored_Signals, whose offset depends on the architecture that wrote
    # the checkpoint: zero there is i686 (Rose.Checkpoints.Written_For).
    architecture = u32(page, 568) or 3
    open_offset = 3676 if architecture == 3 else 3852

    # Version 19 has a page of member sets after that, or after the cap
    # pages, of a process that has declared members (ADR 0075). Its count
    # is the field after the open-call count.
    member_offset = open_offset + 4

    location = first + 1 + record_pages + boot_pages
    for i in range(process_count):
        record = log.page(location)
        if location > first + page_count - 1 \
           or u64(record, 0) != PROCESS_RECORD_MAGIC:
            return False, ("location %d: expected process record %d of %d"
                           % (location, i + 1, process_count)), 0, oids
        oid = u64(record, 8)
        oids.add(oid)
        name = record[16:32].decode("latin-1").rstrip(" \0")
        state = u32(record, 32)
        last_cap, cap_count, cap_pages = struct.unpack_from("<III",
                                                            record, 56)
        if cap_pages != (cap_count + CAPS_PER_PAGE - 1) // CAPS_PER_PAGE \
           or cap_count > last_cap:
            return False, ("process %d (%s): %d caps up to %d do not fit "
                           "%d cap pages"
                           % (oid, name, cap_count, last_cap,
                              cap_pages)), 0, oids
        if verbose:
            print("    process %d %-16s %-11s %3d caps"
                  % (oid, name or "(no name)",
                     PROCESS_STATES[state] if state < len(PROCESS_STATES)
                     else "state %d" % state, cap_count))
        open_pages = u32(record, open_offset) if version >= 18 else 0
        if open_pages > 1:
            return False, ("process %d (%s): %d open-call pages"
                           % (oid, name, open_pages)), 0, oids
        member_pages = u32(record, member_offset) if version >= 19 else 0
        if member_pages > 1:
            return False, ("process %d (%s): %d member pages"
                           % (oid, name, member_pages)), 0, oids
        if member_pages == 1:
            member_page = log.page(location + 1 + cap_pages + open_pages)
            if u64(member_page, 0) != MEMBER_PAGE_MAGIC:
                return False, ("process %d (%s): its member page has no "
                               "magic" % (oid, name)), 0, oids
        location += 1 + cap_pages + open_pages + member_pages

    if location != first + page_count:
        return False, ("kernel tables hold %d pages of records, header "
                       "says %d" % (location - first, page_count)), 0, oids

    interrupt_count = u32(page, 20)
    if interrupt_count > MAX_SAVED_INTERRUPTS:
        return False, "kernel tables: %d interrupts" % interrupt_count, \
            0, oids

    # Version 3 has the next object id before the interrupts, and version 4
    # the FPU state in each process record, which isn't checked.  It must be
    # a process's object id, past every saved process's.
    next_oid = None
    interrupts_offset = 24
    if version >= 3:
        next_oid = u64(page, 24)
        interrupts_offset = 32 if version < 6 else 40
        if not 0 < next_oid <= 0xFFFF_FFFF \
           or any(oid >= next_oid for oid in oids):
            return False, ("kernel tables: next object id %d is not past "
                           "every process's" % next_oid), 0, oids

    for i in range(interrupt_count):
        vector, cap, oid = struct.unpack_from("<IIQ", page,
                                              interrupts_offset + i * 16)
        if oid not in oids:
            return False, ("interrupt %d goes to process %d, which is not "
                           "in the kernel tables" % (vector, oid)), 0, oids
        if verbose:
            print("    interrupt %d -> process %d cap %d" % (vector, oid, cap))

    # Version 9 has the interfaces of the boot set that wrote it after the
    # interrupts (#375).
    interfaces = ""
    if version >= 9:
        major, minor, level, digest = struct.unpack_from(
            "<HHIQ", page, 40 + MAX_SAVED_INTERRUPTS * 16)
        interfaces = ", interfaces %d.%d level %d" % (major, minor, level)

    return True, ("kernel: %d process%s in %d pages, %d interrupt%s%s%s%s"
                  % (process_count, "" if process_count == 1 else "es",
                     page_count, interrupt_count,
                     "" if interrupt_count == 1 else "s",
                     "" if next_oid is None
                     else ", next object id %d" % next_oid,
                     "" if not record_count
                     else ", %d derivation records" % record_count,
                     interfaces)), \
        page_count, oids


def check_store_tables(log, first, last, verbose):
    """Check the storage server's region table and banks, which start at
    page first.  The block map is a tree on the swap partition (ADR 0038),
    which this doesn't read: only its root, height and image copy, in the
    header.

    Returns (ok, description, page count, set of (base, bound))."""
    regions = set()
    page = log.page(first)
    if page is None or first > last or u64(page, 0) != STORE_TABLE_MAGIC:
        return False, ("location %d: expected the storage server's tables, "
                       "found %s" % (first, describe_page(page or b""))), \
            0, regions
    next_page = u64(page, 8)
    version, page_count, region_count, tree_height, image_copy, \
        bank_count, bank_pages, _ = struct.unpack_from("<IIIIIIII", page, 16)
    tree_root = u64(page, 48)
    if not OLDEST_STORE_TABLE_VERSION <= version <= STORE_TABLE_VERSION:
        return False, "storage tables version %d" % version, 0, regions
    region_pages = (region_count + REGIONS_PER_PAGE - 1) // REGIONS_PER_PAGE
    # The pages of generations after the header: one in version 8, and in
    # version 9 the rest, half for the regions' slots and half for the
    # banks' (Rose.Checkpoints.Store_Generation_Pages, #1534).
    if version == 8:
        gen_pages = 1
    else:
        gen_pages = max(page_count - 1 - region_pages - bank_pages, 0)
    header_pages = 1 + gen_pages
    if not 1 <= tree_height <= MAX_TREE_HEIGHT \
            or image_copy > 1 \
            or not 0 < tree_root < MAX_STORE_PAGES:
        return False, ("storage tables: block map root %d, height %d, "
                       "image copy %d" % (tree_root, tree_height,
                                          image_copy)), 0, regions
    if bank_count == 0 \
            or bank_pages != (bank_count + BANKS_PER_PAGE - 1) \
            // BANKS_PER_PAGE \
            or gen_pages == 0 \
            or (version != 8 and gen_pages % 2 != 0) \
            or page_count != header_pages + region_pages \
            + bank_pages \
            or first + page_count - 1 > last:
        return False, ("storage tables: %d pages for %d regions and %d "
                       "banks (%d pages)"
                       % (page_count, region_count, bank_count,
                          bank_pages)), 0, regions

    # Each slot's generation (#967), on the pages after the header (#1444,
    # #1534), which no region or bank in the tables can have retired.
    if version == 8:
        generations = struct.unpack_from("<%dH" % (2 * VERSION_8_SLOTS),
                                         log.page(first + 1))
        region_generations = generations[:VERSION_8_SLOTS]
        bank_generations = generations[VERSION_8_SLOTS:]
    else:
        generations = ()
        for i in range(gen_pages):
            generations += struct.unpack_from(
                "<%dH" % GENERATIONS_PER_PAGE, log.page(first + 1 + i))
        half = len(generations) // 2
        region_generations = generations[:half]
        bank_generations = generations[half:]
    slots = len(region_generations)
    retired = sum(1 for g in region_generations + bank_generations
                  if g >= RETIRED_GENERATION)

    # The banks come last (#518).  Each one's parent must be another bank
    # in the table, and the root bank, 1, has none.
    banks = {}
    for i in range(bank_count):
        record = log.page(first + header_pages + region_pages
                          + i // BANKS_PER_PAGE)
        index, parent, page_limit, region_limit, _, flags, _ = \
            struct.unpack_from("<IIQIIII", record,
                               (i % BANKS_PER_PAGE) * 32)
        if index == 0 or index in banks or index > slots:
            return False, ("storage bank %d of %d: index %d"
                           % (i + 1, bank_count, index)), 0, regions
        if bank_generations[index - 1] >= RETIRED_GENERATION:
            return False, ("storage bank %d is in a retired slot"
                           % index), 0, regions
        banks[index] = parent
        if verbose:
            print("    bank %3d: parent %d, limits %d pages, %d regions%s"
                  % (index, parent, page_limit, region_limit,
                     ", transient" if flags & 1 else ""))
    if banks.get(1, None) != 0:
        return False, "storage banks: no root bank", 0, regions
    for index, parent in banks.items():
        if index != 1 and (parent not in banks or parent == index):
            return False, ("storage bank %d has parent %d, which is not in "
                           "the tables" % (index, parent)), 0, regions

    indices = set()
    roots = {}
    mapped = 0
    for i in range(region_count):
        record = log.page(first + header_pages
                          + i // REGIONS_PER_PAGE)
        index, root, base, bound, pages, bank = \
            struct.unpack_from("<IIQQII", record,
                               (i % REGIONS_PER_PAGE) * 32)
        if index == 0 or index in indices or index > slots \
                or bound < base or bound > next_page:
            return False, ("storage region %d of %d: index %d, pages "
                           "%x..%x, next page %x"
                           % (i + 1, region_count, index, base, bound,
                              next_page)), 0, regions
        if region_generations[index - 1] >= RETIRED_GENERATION:
            return False, ("storage region %d is in a retired slot"
                           % index), 0, regions
        if bank not in banks:
            return False, ("storage region %d is charged to bank %d, which "
                           "is not in the tables" % (index, bank)), \
                0, regions
        if pages > bound - base or (root != index and pages != 0):
            return False, ("storage region %d: %d pages with space, of "
                           "%d" % (index, pages, bound - base)), 0, regions
        indices.add(index)
        roots[index] = root
        regions.add((base, bound))
        mapped += pages
        if verbose:
            print("    region %3d: %x..%x, %d pages with space, bank %d%s"
                  % (index, base, bound, pages, bank,
                     "" if root == index else " subregion of %d" % root))
    for index, root in roots.items():
        if root not in indices:
            return False, ("storage region %d is a subregion of region %d, "
                           "which is not in the tables" % (index, root)), \
                0, regions

    return True, ("storage: %d region%s, %d page%s with space, block map "
                  "height %d, %d bank%s%s"
                  % (region_count, "" if region_count == 1 else "s",
                     mapped, "" if mapped == 1 else "s", tree_height,
                     bank_count, "" if bank_count == 1 else "s",
                     ", %d retired slot%s" % (retired,
                                              "" if retired == 1 else "s")
                     if retired else "")), \
        page_count, regions


def check_mem_tables(log, first, last, regions, verbose, info):
    """Check the memory server's tables, which start at page first.  The
    regions of their segments must be among regions.  Sets info's
    "has_index" and "directories" ({mem process id: log page of its index
    directory}).

    Returns (ok, description, page count, {mem process id: object id},
    whether the pages of shared segments follow)."""
    processes = {}
    page = log.page(first)
    if page is None or first > last or u64(page, 0) != MEM_TABLE_MAGIC:
        return False, ("location %d: expected the memory server's tables, "
                       "found %s" % (first, describe_page(page or b""))), \
            0, processes, False
    version = u32(page, 8)
    if version != MEM_TABLE_VERSION:
        return False, "memory tables version %d" % version, 0, processes, \
            False
    page_count = u32(page, 12)
    process_count = u32(page, 16)
    has_shared = bool(u32(page, 20) & MEM_HAS_SHARED_PAGES)
    info["has_index"] = bool(u32(page, 20) & MEM_HAS_INDEX)
    info["directories"] = {}
    log_segments, usage_pages = struct.unpack_from("<II", page, 24)
    info["stamped"] = u64(page, 32)
    if page_count != process_count + 1 + usage_pages \
       or first + page_count - 1 > last \
       or usage_pages * (PAGE_SIZE // 4) < log_segments:
        return False, ("memory tables: %d pages for %d processes and %d "
                       "segments" % (page_count, process_count,
                                     log_segments)), 0, processes, False

    for i in range(process_count):
        location = first + 1 + i
        record = log.page(location)
        if u64(record, 0) != MEM_PROCESS_MAGIC:
            return False, ("location %d: expected memory process record %d "
                           "of %d" % (location, i + 1, process_count)), \
                0, processes, False
        oid = u64(record, 8)
        mem_pid, state, segment_count, directory = \
            struct.unpack_from("<IIII", record, 16)
        if segment_count > MAX_SAVED_SEGMENTS:
            return False, ("memory process %d: %d segments"
                           % (mem_pid, segment_count)), 0, processes, False
        if directory >= log.page_count:
            return False, ("memory process %d: index directory at log page "
                           "%d, past the log" % (mem_pid, directory)), \
                0, processes, False
        processes[mem_pid] = oid
        info["directories"][mem_pid] = directory
        if verbose:
            print("    memory process %d: object %d, %s, %d segments%s"
                  % (mem_pid, oid, "faulted" if state == 2 else "active",
                     segment_count,
                     ", index directory at log page %d" % directory
                     if directory else ""))
        for s in range(segment_count):
            base, bound, limit, flags, r_base, r_bound, r_offset = \
                struct.unpack_from("<IIIIQQQ", record, 32 + s * 40)
            if (r_base or r_bound) and (r_base, r_bound) not in regions \
                    and oid not in info.get("store_ended", ()):
                return False, ("memory process %d: segment %05x..%05x uses "
                               "region %x..%x, which the storage server "
                               "doesn't have"
                               % (mem_pid, base, bound, r_base, r_bound)), \
                    0, processes, False
            if verbose:
                print("      %05x..%05x %s region %s"
                      % (base, bound,
                         "".join(c if flags & bit else "-" for c, bit in
                                 (("r", 1), ("w", 2), ("x", 4), ("e", 8),
                                  ("p", 16)))
                         + ("P" if flags & 32 else "-")
                         + ("S" if flags & 64 else "-"),
                         "%x..%x +%d" % (r_base, r_bound, r_offset)
                         if r_base or r_bound else "none"))

    # The table of segment usage (ADR 0064, section 5): for each
    # segment, its live pages in the low byte and the entry that wrote it
    # in the other three.
    usage = []
    for i in range(usage_pages):
        usage.extend(struct.unpack_from(
            "<1024I", log.page(first + 1 + process_count + i)))
    info["usage"] = [(word & 0xFF, word >> 8)
                     for word in usage[:log_segments]]
    used = sum(1 for live, written in info["usage"] if written)
    return True, ("memory tables: %d process%s, %d segment%s in use"
                  % (process_count, "" if process_count == 1 else "es",
                     used, "" if used == 1 else "s")), \
        page_count, processes, has_shared


def find_tables(entry, first, last, owner):
    """The first of pages first .. last of entry that is tagged as tables
    of owner, as Log_Reader.Find_Tables finds it, or None."""
    for index in range(first, last + 1):
        tag = entry.tag(index)
        if tag is not None and tag[0] == TAG_TABLES and tag[1] == owner:
            return index
    return None


def check_pages(entry, first, last, processes, verbose, paged_out):
    """Check pages first .. last of entry, which are the memory server's:
    each is tagged as a page of one of its processes, or, unless
    paged_out, as an index page (ADR 0028), after the process pages.
    Pages paged out between checkpoints, before the kernel's tables, may
    belong to processes that are gone (ADR 0028, section 4).  Each log
    page that an index page names has to be in the log.

    Returns (ok, message, [(mem process id, virtual page, log page)],
    index pages, pages of processes that are gone)."""
    pages = []
    index_pages = 0
    gone = 0
    for index in range(first, last + 1):
        tag = entry.tag(index)
        kind, owner, item = tag if tag is not None else (None, 0, 0)
        if kind == TAG_PROCESS_PAGE and not index_pages:
            if owner not in processes:
                if not paged_out:
                    return False, ("page %d: page %05x of memory process "
                                   "%d, which is not in the tables"
                                   % (index, item, owner)), [], 0, 0
                gone += 1
            pages.append((owner, item, entry.physical(index)))
        elif kind == TAG_INDEX_PAGE and not paged_out:
            if owner not in processes:
                return False, ("page %d: index page for memory process %d, "
                               "which is not in the tables"
                               % (index, owner)), [], 0, 0
            if item != DIRECTORY_SLOT and item >= INDEX_ENTRIES_PER_PAGE:
                return False, ("page %d: index page for slot %d"
                               % (index, item)), [], 0, 0
            for named in struct.unpack_from(
                    "<%dI" % INDEX_ENTRIES_PER_PAGE, entry.page(index)):
                if named >= entry.page_count:
                    return False, ("page %d: index page names log page %d, "
                                   "past the log" % (index, named)), \
                        [], 0, 0
            if verbose:
                print("      %s of memory process %d at %d"
                      % ("directory" if item == DIRECTORY_SLOT
                         else "leaf %d" % item, owner,
                         entry.physical(index)))
            index_pages += 1
        else:
            return False, ("page %d: tagged %s, among the memory server's "
                           "%s" % (index, tag,
                                   "paged out pages" if paged_out
                                   else "pages and index pages")), \
                [], 0, 0
    return True, None, pages, index_pages, gone


def check_entry(log, first, last, verbose, info):
    """Check the checkpoint stored in pages first .. last of the entry
    log.  Sets info's "processes" ({mem process id: object id}), "pages"
    ([(mem process id, virtual page, log page)], in order),
    "leading_pages" (how many of those were paged out before the
    checkpoint) and what check_mem_tables sets, for
    check_index_contents.

    Returns (ok, description)."""
    # Pages paged out between checkpoints come before the kernel's
    # tables (ADR 0028, section 4), and each server's tables are found by
    # their tags (ADR 0064, section 2).
    kernel_first = find_tables(log, first, last, TABLES_OF_KERNEL)
    if kernel_first is None:
        return False, "no page is tagged as the kernel's tables"

    ok, kernel, kernel_pages, oids = check_kernel_tables(
        log, kernel_first, last, verbose)
    if not ok:
        return False, kernel
    ok, store, store_pages, regions = check_store_tables(
        log, kernel_first + kernel_pages, last, verbose)
    if not ok:
        return False, kernel + "; " + store
    # The processes the store has queued to end, whose banks and regions
    # are gone, but which the kernel and mem still have (#1174).
    store_page = log.page(kernel_first + kernel_pages)
    ended_count = min(u32(store_page, 44), MAX_PROCESSES)
    info["store_ended"] = set(
        struct.unpack_from("<%dQ" % ended_count, store_page, 56))
    if ended_count:
        store += "; %d process%s to end" % (
            ended_count, "" if ended_count == 1 else "es")
    kernel = kernel + "; " + store

    # The memory server's tables come after its pages and index pages.
    pages_first = kernel_first + kernel_pages + store_pages
    mem_first = find_tables(log, pages_first, last, TABLES_OF_MEM)
    if mem_first is None:
        return False, (kernel + "; no page after the storage tables is "
                       "tagged as the memory server's tables")

    ok, tables, table_pages, processes, has_shared = check_mem_tables(
        log, mem_first, last, regions, verbose, info)
    info["processes"] = processes
    info["table_pages"] = kernel_pages + store_pages + table_pages
    if not ok:
        return False, kernel + "; " + tables
    missing = oids - set(processes.values())
    if missing:
        # The memory server's tables are whole, so the next entry's
        # indexes still carry on from this one's (#1174).
        info["tables_disagree"] = True
        return False, ("%s; %s: the kernel's processes %s are not in the "
                       "memory server's %s"
                       % (kernel, tables, sorted(missing),
                          sorted(processes.values())))
    unsaved = sorted(set(processes.values()) - oids)
    if unsaved:
        tables += ("; %d process%s not saved by the kernel: %s"
                   % (len(unsaved), "" if len(unsaved) == 1 else "es",
                      ", ".join(str(oid) for oid in unsaved)))
    description = kernel + "; " + tables

    # A page before the kernel's tables was paged out between
    # checkpoints, maybe before a checkpoint that failed (#971), and may
    # belong to a process gone by this checkpoint.
    ok, message, leading, _, gone = check_pages(
        log, first, kernel_first - 1, processes, verbose, True)
    if not ok:
        return False, description + "; " + message
    ok, message, saved, index_pages, _ = check_pages(
        log, pages_first, mem_first - 1, processes, verbose, False)
    if not ok:
        return False, description + "; " + message
    info["pages"] = leading + saved
    info["leading_pages"] = len(leading)

    description += ("; memory: %d page%s"
                    % (len(leading) + len(saved),
                       "" if len(leading) + len(saved) == 1 else "s"))
    if leading:
        description += "; %d paged out before the checkpoint" % len(leading)
    if gone:
        description += ("; %d page%s of processes that are gone"
                        % (gone, "" if gone == 1 else "s"))
    if index_pages:
        description += ("; index: %d page%s"
                        % (index_pages, "" if index_pages == 1 else "s"))

    end = mem_first + table_pages
    if has_shared:
        ok, shared, shared_headers, saved = check_shared(log, end, last,
                                                         verbose, info)
        if not ok:
            return False, description + "; " + shared
        description += "; " + shared
        end += shared_headers + saved

    if end != last + 1:
        return False, ("%s: expected %d pages, entry has %d"
                       % (description, end - first, last - first + 1))
    return True, description


def read_index(log, directory):
    """Return {virtual page: log page} from the index whose directory is
    at log page directory, or {} if directory is 0."""
    pages = {}
    if not directory:
        return pages
    leaves = struct.unpack_from("<%dI" % INDEX_ENTRIES_PER_PAGE,
                                log.absolute(directory))
    for slot, leaf in enumerate(leaves):
        if not leaf:
            continue
        entries = struct.unpack_from("<%dI" % INDEX_ENTRIES_PER_PAGE,
                                     log.absolute(leaf))
        for i, log_page in enumerate(entries):
            if log_page:
                pages[slot * INDEX_ENTRIES_PER_PAGE + i] = log_page
    return pages


def index_pages(log, directory):
    """The log pages of the index whose directory is at log page
    directory: the directory and its leaves."""
    if not directory:
        return []
    leaves = struct.unpack_from("<%dI" % INDEX_ENTRIES_PER_PAGE,
                                log.absolute(directory))
    return [directory] + [leaf for leaf in leaves if leaf]


def check_index_contents(log, info, previous, inside=None):
    """Check that the index of each process in the entry that info
    describes names the latest copy of each of its pages: the copies its
    index in the previous entry named, updated by the pages of this
    entry.  previous is the info of the previous entry, or None.

    A process's index carries on from the previous entry if it was there
    with the same memory process id, and its object id was there too: a
    process that took over another's object id with a replacement (ADR
    0032) keeps its slot and its pages.  That is only so if the object
    id the slot had before is gone: a replacement can also start in a
    slot that another replacement's predecessor freed, in the same
    interval, and the object that slot had is then still running in
    another slot (#1117).  A process that is new to its slot starts with
    nothing.  Each process's index is read into info's "indexes", for the
    next entry.

    inside is given for the first entry of a cleaned log (#953): the
    entries before it can't be restored, so their indexes aren't
    checked, and each process starts with the pages of its index that
    the entry doesn't hold itself, which are counted in info's
    "baseline_pages".  inside tells whether a log page is in the log;
    each of those pages has to be.

    A slot can have a new process between a page paged out before the
    checkpoint and the checkpoint itself, and the memory server forgets
    the old process's pages then (#974).  So, for a process that is new
    to its slot, a page paged out before the checkpoint that its index
    doesn't name is taken to be an earlier process's, and is counted in
    info's "earlier_pages".

    Returns a description of what is wrong, or None."""
    info["indexes"] = {}
    carried = previous is not None and previous.get("has_index")
    old_oids = set(previous["processes"].values()) if carried else set()
    new_oids = set(info["processes"].values())
    expected = {}
    new_to_slot = set()
    for pid, oid in info["processes"].items():
        before = previous["processes"].get(pid) if carried else None
        if before is not None and oid in old_oids \
                and (before == oid or before not in new_oids):
            expected[pid] = dict(previous["indexes"].get(pid, {}))
        else:
            expected[pid] = {}
            new_to_slot.add(pid)
    maybe_earlier = {pid: set() for pid in expected}
    leading = info.get("leading_pages", 0)
    for number, (pid, virtual, location) in enumerate(info["pages"]):
        if pid in expected:
            expected[pid][virtual] = location
            if number < leading and pid in new_to_slot:
                maybe_earlier[pid].add(virtual)
            else:
                maybe_earlier[pid].discard(virtual)

    problems = []
    info["earlier_pages"] = 0
    info["baseline_pages"] = 0
    for pid in sorted(info["processes"]):
        actual = read_index(log, info["directories"].get(pid, 0))
        info["indexes"][pid] = actual
        if inside is not None:
            for virtual, location in actual.items():
                if virtual not in expected[pid]:
                    if not inside(location):
                        problems.append(
                            "memory process %d (object %d): its index "
                            "names page %05x at %d, which is not in the log"
                            % (pid, info["processes"][pid], virtual,
                               location))
                        break
                    expected[pid][virtual] = location
                    info["baseline_pages"] += 1
        for virtual in maybe_earlier[pid]:
            if virtual not in actual:
                del expected[pid][virtual]
                info["earlier_pages"] += 1
        if actual == expected[pid]:
            continue
        wrong = sorted(set(actual) | set(expected[pid]),
                       key=lambda v: (actual.get(v) == expected[pid].get(v),
                                      v))
        virtual = wrong[0]
        count = sum(1 for v in wrong
                    if actual.get(v) != expected[pid].get(v))
        problems.append("memory process %d (object %d): %d page%s differ, "
                        "such as %05x: index has log page %s, the log %s"
                        % (pid, info["processes"][pid], count,
                           "" if count == 1 else "s", virtual,
                           actual.get(virtual), expected[pid].get(virtual)))
    if problems:
        return "index: " + "; ".join(problems)
    return None


def check_shared(log, first, last, verbose, info):
    """Check the shared header pages, which start at page first, and set
    info's "shared" to {store page: True if saved, False if released}.

    Returns (ok, description, header pages, saved pages)."""
    info["shared"] = {}
    header_pages = 0
    saved = 0
    released = 0
    location = first
    while True:
        page = log.page(location)
        if page is None or location > last:
            return False, ("shared header pages run past the entry at "
                           "location %d" % location), 0, 0
        if u64(page, 0) != SHARED_HEADER_MAGIC:
            return False, ("location %d: expected a shared header page, "
                           "found %s" % (location, describe_page(page))), \
                0, 0
        count = u32(page, 12)
        if count > MAX_SHARED_REFERENCES:
            return False, ("location %d: shared header page lists %d pages"
                           % (location, count)), 0, 0
        header_pages += 1
        if verbose:
            print("    shared header page at %d lists %d pages"
                  % (location, count))
        for i in range(count):
            store_page, flags = struct.unpack_from("<QI", page, 16 + i * 12)
            info["shared"][store_page] = flags == SHARED_PAGE_SAVED
            if flags == SHARED_PAGE_SAVED:
                saved += 1
            elif flags == SHARED_PAGE_RELEASED:
                released += 1
            else:
                return False, ("location %d: shared page %x has flags %d"
                               % (location, store_page, flags)), 0, 0
            if verbose:
                print("      shared page %x %s"
                      % (store_page, "saved" if flags == SHARED_PAGE_SAVED
                         else "released"))
        if u32(page, 8) & IS_LAST_HEADER_PAGE:
            break
        location += 1

    return True, ("shared: %d header page%s, %d saved, %d released"
                  % (header_pages, "" if header_pages == 1 else "s",
                     saved, released)), header_pages, saved


def main():
    parser = argparse.ArgumentParser(
        description="Check the checkpoint log on a Rose disk image.")
    parser.add_argument("image")
    parser.add_argument("-v", "--verbose", action="store_true",
                        help="list each entry's processes, memory "
                        "checkpoint header pages and segments' tags")
    parser.add_argument("--table-margin", type=int, metavar="PAGES",
                        help="fail an entry whose tables take more than "
                        "PAGES pages")
    args = parser.parse_args()

    with open(args.image, "rb") as image:
        partition = find_log_partition(image)
        if partition is None:
            print("%s: no GPT log partition" % args.image)
            return 1

        log = Log(image, *partition)
        root, copies = read_root(log)
        if root is None:
            print("log partition (blocks %d..%d) has no valid root: %s"
                  % (partition + ("; ".join(
                      "copy %d: magic %x, version %d, checksum %s"
                      % (n, copy.magic, copy.version,
                         "right" if copy.checksum == root_checksum(
                             log.page(n)) else "wrong")
                      for n, copy in enumerate(copies)),)))
            return 1

        print("log: blocks %d..%d, %d pages, %d segments, generation %d; "
              "root copy %d, sequence %d"
              % (partition + (log.page_count, root.segment_count,
                              root.generation, root.copy, root.sequence)))
        failures = 0
        if root.segment_count > log.segment_count:
            print("the root has %d segments, the partition room for %d"
                  % (root.segment_count, log.segment_count))
            return 1
        other = copies[1 - root.copy]
        if not other.valid:
            print("the other copy of the root is not valid")

        entries, stopped = walk_entries(log, root)
        if stopped:
            print(stopped)
            failures += 1
        problems, owner = check_segments(log, root, entries)
        for problem in problems:
            print(problem)
        failures += len(problems)

        free = sum(1 for s in range(1, root.segment_count)
                   if root.is_free(s))
        held = root.segment_count - 1 - free - len(owner)
        print("segments: %d free, %d in the entries listed%s"
              % (free, len(owner),
                 "" if not held else ", %d held by older entries" % held))
        if entries:
            print("the root lists entries %d to %d; the oldest that can be "
                  "restored is %d"
                  % (entries[0].sequence, entries[-1].sequence,
                     root.oldest_sequence))

        def inside(at):
            """True if log page at is a page of a segment of the log that
            isn't free."""
            segment, slot = divmod(at, SEGMENT_PAGES)
            return 1 <= segment < root.segment_count \
                and not root.is_free(segment) and slot >= 1

        cleaned = bool(entries) and entries[0].sequence > 1
        baseline = cleaned
        indexed = 0
        previous = None
        last_info = None
        shared = {}
        checkpoint = 0
        shared_to_load = 0

        for number, entry in enumerate(entries, 1):
            info = {}
            problem = read_tags(entry)
            if problem:
                ok, description = False, problem
            else:
                if args.verbose:
                    for segment, count in entry.segments:
                        kinds = {}
                        for slot in range(1, count + 1):
                            kind = entry.tags[segment * SEGMENT_PAGES
                                              + slot][0]
                            kinds[kind] = kinds.get(kind, 0) + 1
                        print("    segment %d: %d page%s: %s"
                              % (segment, count, "" if count == 1 else "s",
                                 ", ".join("%d %s" % (n, TAG_NAMES[k])
                                           for k, n in sorted(
                                               kinds.items()))))
                ok, description = check_entry(entry, 0,
                                              len(entry.pages) - 1,
                                              args.verbose, info)
                if ok and args.table_margin is not None \
                   and info["table_pages"] > args.table_margin:
                    ok = False
                    description += ("; its tables take %d pages, more "
                                    "than the margin of %d"
                                    % (info["table_pages"],
                                       args.table_margin))
            outside = 0
            if ok and info["has_index"] and cleaned:
                # An entry's index is all in the log: cleaning writes
                # again the index pages that it frees.
                outside = sum(
                    1 for directory in info["directories"].values()
                    for at in index_pages(entry, directory)
                    if not inside(at))
            if outside:
                ok = False
                description += ("; %d of its index pages are not in the log"
                                % outside)
            elif ok and info["has_index"]:
                # An entry's index has to agree with the log's pages
                # (ADR 0028): a restore that reads only the last entry
                # gets what one that reads every entry would.
                problem = check_index_contents(
                    entry, info, previous,
                    inside=inside if baseline else None)
                baseline = False
                if problem:
                    ok, description = False, description + "; " + problem
                else:
                    indexed += 1
                if info.get("baseline_pages"):
                    description += ("; %d page%s of its index taken as "
                                    "they are" % (info["baseline_pages"],
                                                  "" if info["baseline_pages"]
                                                  == 1 else "s"))
                if info.get("earlier_pages"):
                    description += ("; %d page%s of earlier processes in "
                                    "reused slots"
                                    % (info["earlier_pages"],
                                       "" if info["earlier_pages"] == 1
                                       else "s"))
            # A page that the map names in the entry's own segments is one
            # the log server copied at commit, from a segment it freed.
            own = set(entry.physical_pages)
            copied = sum(1 for _, at in entry.mapped.values() if at in own)
            mapped = ("" if not entry.mapped else
                      " (%d mapped from earlier entries%s)"
                      % (len(entry.mapped) - copied,
                         "" if not copied else ", %d copied" % copied))
            print("entry %d at %d: sequence %d, %d page%s%s in %d segment%s: "
                  "%s%s"
                  % (number, entry.location, entry.sequence,
                     len(entry.pages), "" if len(entry.pages) == 1 else "s",
                     mapped, len(entry.segments),
                     "" if len(entry.segments) == 1 else "s",
                     description, "" if ok else "  ** BAD"))
            if not ok:
                failures += 1
            if not ok and info.get("tables_disagree") \
                    and info.get("has_index"):
                # Only the process tables disagree, so the next entry's
                # indexes are checked against this one's, rather than
                # against nothing (#1174).
                info["indexes"] = {
                    pid: read_index(entry, info["directories"].get(pid, 0))
                    for pid in info["processes"]}
            previous = info if "indexes" in info else None
            last_info = info if ok else None

            # Restore collects the newest copy of each shared page from
            # the oldest entry to the checkpoint, the last entry that is
            # consistent, and loads the saved ones.
            if ok:
                shared.update(info.get("shared", {}))
                checkpoint = entry.location
                shared_to_load = sum(1 for saved in shared.values()
                                     if saved)

        print("%d entr%s, %d with an index that agrees with the log"
              % (len(entries), "y" if len(entries) == 1 else "ies",
                 indexed))

        # The last entry's index is what a restore reads: every page it
        # names has to be in the log, not in a segment that was freed.
        if last_info is not None and "indexes" in last_info:
            outside = [(pid, virtual, at)
                       for pid, index in sorted(last_info["indexes"].items())
                       for virtual, at in sorted(index.items())
                       if not inside(at)]
            if outside:
                pid, virtual, at = outside[0]
                print("the last entry's index names %d page%s outside the "
                      "log, such as memory process %d page %05x at %d"
                      % (len(outside), "" if len(outside) == 1 else "s",
                         pid, virtual, at))
                failures += 1

        if args.verbose:
            usage = (last_info or {}).get("usage")
            for segment in range(1, root.segment_count):
                if root.is_free(segment):
                    continue
                summary = log.page(segment * SEGMENT_PAGES)
                held = (u64(summary, 8)
                        if u64(summary, 0) == SUMMARY_MAGIC else 0)
                live = (str(usage[segment][0])
                        if usage is not None and segment < len(usage)
                        else "?")
                print("segment %d holds entry %d, %s live pages"
                      % (segment, held, live))

        if checkpoint:
            print("restore reads the entry at %d, and loads %d shared "
                  "page%s"
                  % (checkpoint, shared_to_load,
                     "" if shared_to_load == 1 else "s"))
        elif entries:
            print("no entry can be restored")
            failures += 1

        if failures:
            print("%d inconsistent entr%s"
                  % (failures, "y" if failures == 1 else "ies"))
            return 1
        return 0


if __name__ == "__main__":
    sys.exit(main())
