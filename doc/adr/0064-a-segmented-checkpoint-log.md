# 64. A segmented checkpoint log

- **Status:** Accepted
- **Date:** 2026-12-13
- **Related:** #1608 (the tracking issue), #1599 (the log that never recovers, which led to this decision), #951 (the log wraps around), #952 (cleaning), #953 (which entries can be restored), #989 (a batch that wraps round the log), #1029 (the log's reserve), #356 (consolidation), #1558 (the change that showed the limit), [ADR 0028](0028-paging-to-the-log.md) (paging to the log), [ADR 0030](0030-copy-before-write-during-a-checkpoint.md) (copy before write during a checkpoint), [ADR 0025](0025-shared-regions.md) (shared regions), [ADR 0019](0019-encrypted-checkpoints.md) (encrypted checkpoints)
- **Amends:** [ADR 0028](0028-paging-to-the-log.md), sections 4 and 12 (the layout of an entry, and the log interface that `mem` holds)
- **Amended by:** #1750, where a round below the reserve cleans until `Clean_Free_Segments` are free, not just the reserve (section 6); #1951, where an entry's tables are written only where they changed (section 10); #2122, where the dirty limit follows the free log, so that a log below its reserve recovers (section 11)

## Context

The checkpoint log is a circular buffer in its partition (#951). Entries are written one after another, and the log starts at its oldest entry, which `log` records in its header as `First_Entry`. Space comes back only when the start moves on, and the start can only be an entry's header. `mem` cleans the log (#952): it walks the oldest entries, copies their live pages forward into the open entry, and asks `log` to start at the first entry it hasn't finished (`Page_Log.Free_Before`).

The log keeps a reserve (`Rose.Limits.Log_Reserve_Pages`, #1029), which `mem` never pages out into:

```
Max_Dirty_Pages + Checkpoint_Written_Pages + Log_Table_Margin + Clean_Copy_Limit
     8,192      +          256             +       512        +       512        = 9,472
```

That's one checkpoint and one round of cleaning. It doesn't cover freeing the oldest entry, because nothing bounds how many live pages the oldest entry holds.

### #1599: a log that never recovers

test-log-full shrinks the log until 1,000 pages more than the reserve are free after the install. It has failed every night since #1558. In boot 1:

| Entry | Pages | What it is |
|---|---|---|
| 1 | 2,602 to 4,248, depending on the install | the install's first checkpoint, now the oldest entry |
| 28 | 6,925 to 7,194 | boot 1's first commit: hold_pages writes 6,144 pages again. About 3,000 pages are left |
| 29 on | | cleaning rounds, which copy entry 1's live pages forward |
| | | the log is full, and entry 1 was never freed |

- **Each round costs more than the pages it copies.** Copies go out in batches of 7 pages after a header page (`Page_Out_Batch_Pages`), and each commit writes the tables and the index again, about 280 pages.
- **With a limit of 512 copies a round,** four rounds used about 3,200 pages to copy about 1,700 of entry 1's live pages.
- **Without the limit** (branch `1599-clean-copy-limit`), one round copied 2,056 pages, up to half the table of changes. But that install's entry 1 had 3,652 data pages, and copying them all would take about 4,200 pages, with about 3,000 free.

The test passed before #1558 with about 300 pages to spare. #1558 made the install a little bigger, and used them up.

### What the circular log costs

- **The guarantee depends on the oldest entry.** The log recovers from going below its reserve only if the live pages of its oldest entry, with their batch headers and the tables of each commit on the way, fit in what is left. An entry's size isn't bounded: the install writes entries of 11,000 to 12,000 pages, and a restore with many changed pages writes one of 6,000 or more.
- **Cold pages are copied on every lap.** Pages that never change, such as the library's files and the install's programs, are in the oldest entries. Cleaning has to copy all of them forward before it can free anything, then copies them again on the next lap, however little else in the entry is live.
- **Cleaning must finish an entry within one run of the system.** Where it is in the walk isn't saved, so after a restore it starts from the first entry again. An entry with 456 header pages needed `Clean_Read_Limit` raised to 256 (`Rose.Limits`).
- **Wrapping has its own cases.** A batch can be on both sides of the wrap (#989), `Append_Batch` returns where it wrapped, and test-log-wrap needs `set-log-start.py` to make the wrap happen at all.

Log-structured file systems found the same problem, and the same answer: divide the log into segments, and clean whichever segments give back the most space for the least copying, not the oldest one.

## Decision

### 1. The log partition is divided into segments

- **A segment is `Segment_Pages` pages,** 256 to begin with (1 MiB), aligned in the partition. The first segment is the log's root (section 4), and the rest hold entries.
- **A segment is free, open or full.** `log` writes into one open segment at a time, and takes the next free segment when it fills.
- **Which segments are free is in the root,** as a bitmap, written at each commit. A segment that a commit frees can be written again only once that commit's root is on the disk.
- **Pages are numbered across the partition from 0, as now,** so a log page still names a page in one 32-bit number. The page at `N` is in segment `N / Segment_Pages`.

A partition of 784,379 pages, as the install makes now, has 3,063 segments.

### 2. Each segment says what it holds

The first page of a segment is its **summary**. It gives each of the segment's other 255 pages a 16-byte tag:

| Kind | Tag |
|---|---|
| process page | the process and its virtual page |
| index page | the process and its directory slot, or its directory |
| shared page | the region and its page |
| tables | whose tables (the kernel's, the store's or `mem`'s), and the entry's sequence number |
| entry header | the entry's sequence number |
| unused | nothing: the segment was closed before it was full |

- **Every append carries its pages' tags.** `Page_Log.Append_Batch` and `Append_Page` take them, and so does the checkpoint server's append for the kernel's tables.
- **`log` writes a segment's summary when it closes the segment:** when it fills, and at each commit (section 3).
- **Batch header pages and index header pages go,** since the summary says what every page is. A page paged out costs one page of the log, plus a 256th of a summary page, not 8/7.
- **The tables still have headers of their own** (`Kernel_Table_Magic` and so on), which count their pages. `restore` reads them as it does now.

A batch is still appended in one call (ADR 0028, section 4), so a checkpoint can't start in the middle of it. A batch never spans two segments: if the open segment hasn't room for it, `log` closes that segment and starts the batch in the next one. This wastes at most `Page_Out_Batch_Pages` pages of a segment. The tables and the last batch of a checkpoint may span segments.

### 3. An entry is a chain of segments

- **An entry's pages are the pages of its segments, in order,** not counting their summaries. `Checkpoints.Log_Reader` still numbers an entry's pages from 1 to `Page_Count`, so `restore` reads an entry as it does now.
- **The entry header is written at commit,** in the entry's last segment. It gives the entry's sequence number, the location of the previous entry's header, and the entry's segments in order. A page of segment numbers holds 1,000 or more of them, enough for an entry of a quarter of a million pages. A longer entry continues the list on more pages.
- **At a commit, `log` closes the open segment.** The next entry starts in a free segment. A commit's unused pages are cheap to clean, since they hold nothing.

How a commit reaches the disk:

1. the open segment's summary and the entry header;
2. the root (section 4), which names that entry header as the last entry and lists the free segments.

A crash before step 2 leaves the previous root, which names the previous entry, and the segments the new entry used are still free in it. So a crash loses only the uncommitted entry, as now. `log` no longer has to scan forward from `First_Entry` at start, checking generations and sequence numbers: it reads the root, then follows the entry headers back.

### 4. The root

The first segment holds two copies of the root, in its first two pages. Each copy has:

- the magic number, the log's version and its generation;
- a sequence number, which goes up by one with each commit, and a checksum;
- the location of the last committed entry's header;
- the oldest entry that can be restored (section 7);
- the bitmap of free segments.

A commit writes the copy that isn't the newest valid one. At start, `log` reads both, and takes the valid copy with the higher sequence number. A write cut short by a crash leaves the other copy, which names the previous commit. A bitmap of 3,063 segments takes 383 bytes, so one page is enough for partitions of up to about 32 GiB.

### 5. `mem` keeps a table of segment usage

- **For each segment, `mem` counts its live pages,** and records the sequence number of the latest entry that wrote to it. A copy is live while the index or the table of changes names it, as for cleaning now.
- **The counts change with the index:**
  - an append adds the new copy to its segment's count;
  - when a checkpoint adds the table of changes to the index, the copy it replaces is subtracted from its segment's count;
  - an index page replaced by a new copy is subtracted from its segment's count;
  - a commit makes the previous entry's tables dead. Amended by #1951: a table page stays live while the last committed entry's map names it, and `log` copies it if its segment is freed (section 10).
- **The table is saved with `mem`'s tables in each entry,** at 4 bytes a segment, so 12 KiB for 3,063 segments. A restore gets it back with the rest of `mem`'s state.
- **The counts can be too high, never too low.** When a process goes, its pages die. Counting them all down would mean walking its index. So `mem` leaves its counts as they are, and cleaning finds those pages dead. That way a segment is never thought fuller than it is, only emptier.

The counts only choose which segment to clean. Whether a page is live is still decided by the index, when cleaning gets to it.

### 6. Cleaning chooses its segments

- **A round cleans whole segments.** For each one, `mem` reads the summary, and copies forward the pages the index still names there: a process page with `Copy_Forward`, an index page by writing it again (`Mem.Log_Index.Rewrite`). Then it asks `log` to free the segment when the next checkpoint commits.
- **Which segment:** the one with the highest benefit for its cost, as in LFS: (1 − u) × age ÷ (1 + u), where u is the segment's live pages over `Segment_Pages`, and age is how many commits ago the segment was written. A full segment (u = 1) is never chosen, so cold data stays where it is.
- **When cleaning runs:** whenever fewer than `Clean_Free_Segments` segments are free. This replaces `Clean_Start_Percent`. A round stops at `Clean_Segment_Limit` segments, unless fewer than the reserve's segments are free. Then it cleans until `Clean_Free_Segments` will be free, or until the table of changes is half full (`Can_Copy`).

  Amended by #1750. This said "until the reserve is whole again". A log cleaned only back to the reserve goes below it again at the next checkpoint, so it never got above the reserve, where a round cleans more. The nightly's test-log-clean found the log ending every boot below the reserve, with segments of no live pages left uncleaned, until a boot's first checkpoint filled it. A round below the reserve now cleans as far as a round above it aims to, and isn't held to `Clean_Segment_Limit`. A segment with no live pages costs nothing to clean, so the round frees those first.
- **Where cleaning is isn't kept across a restore,** and needn't be. A segment is cleaned within one round, and the next round chooses again from the restored counts. Nothing has to finish within one run of the system.
- **Shared pages are not copied,** as now. A checkpoint that frees segments first saves every shared page that has been written again (`Mem.Cleaning.Prepare_Checkpoint`). So the shared pages in the segments it frees are dead, and `restore` finds every shared page in the entries since the last freeing commit (section 7).

### 7. Freeing and restoring

- **`Page_Log.Free_Before` becomes `Free_Segment`.** It names a segment to free when the open entry commits. A checkpoint that doesn't commit forgets what it was asked to free, as now. `log` refuses to free the open segment, and refuses to free a segment that holds the last committed entry's tables or header.
- **Only the entries since the last commit that freed segments can be restored** (#953). An older entry's index or tables can name pages in a segment that has since been freed. The root records the oldest entry that can be restored, which is the first entry committed with a freeing.
- **`restore` reads shared pages** from the entries it reaches by following the headers back from the last entry, as far as the oldest that can be restored. Every written shared page was saved again at that commit (section 6).
- **The log is full only when its live pages fill it.** `mem` pages nothing out that would take free segments below the reserve. Cleaning always gets space back from a segment that isn't full of live pages, because a round can clean as many segments as it needs. If every segment that isn't in the reserve is full of live pages, the persistent state has outgrown the partition. That is the log's real limit, as a full disk is a file system's, and ADR 0028, section 11 says what `mem` does then.

### 8. The reserve

```
Log_Reserve_Segments = ceiling ((Max_Dirty_Pages + Checkpoint_Written_Pages
                                 + Handover_Written_Pages + Log_Table_Margin)
                                / (Segment_Pages - 1))
                       + Clean_Margin_Segments + 1 + Log_Commit_Segments

Log_Commit_Segments  = ceiling (Log_Table_Margin / (Segment_Pages - 1)) + 1
```

That's one checkpoint, room to clean, and the open segment. With 256-page segments and a `Clean_Margin_Segments` of 2, it is 39 segments, or 9,984 pages, close to today's 9,472. What it covers is different, though. A segment cleaned while the log is low gives back its dead pages, whatever its entry and whatever the oldest entry holds. So the reserve no longer has to cover copying an unbounded entry. It only has to cover copying the live pages of a segment before that segment is freed: at most `Segment_Pages` - 1.

Amended by #2122. `Handover_Written_Pages` is room for the pages that a replacement writes past the dirty limit (section 11), and `Log_Table_Margin` is 1,536, not 512, because a checkpoint's tables written in full take more than 512 pages: 536 after an update, and 1,070 in an install with 264 processes. `Log_Commit_Segments` is room for the commit after that checkpoint, of tables alone, which frees the segments that cleaning copied: cleaning copies no page that would leave less (`Copy_Forward`). Without it, a checkpoint could leave too little for cleaning to copy anything, and no commit would free a segment again. The reserve is 59 segments. It guarantees one checkpoint from the reserve, and the commit after it, and nothing below it: section 11 says what does.

### 9. Interfaces, formats and tools

- **`Checkpoints.Page_Log`:**
  - `Append_Page` and `Append_Batch` take the pages' tags, and `Append_Batch` loses `Wrap`;
  - `Free_Before` becomes `Free_Segment`;
  - `Get_Space` gives the free segments, the open segment and `Segment_Pages`;
  - `Entry_Last` goes;
  - a new `Read_Summary` reads a segment's summary for cleaning.
- **`Checkpoints.Log_Reader`:** keeps its operations. `log` builds the list of entries at start by following the headers back from the root, and `First_Entry` and `Next_Entry` walk that list.
- **`Rose.Checkpoints`:**
  - the summary page and its tags, the entry header and the root;
  - no more batch header pages, or headers for index pages;
  - the segment usage table in `mem`'s tables, with `Mem_Table_Version` at 3.
- **`Log.Header`:** the root replaces `Log_Header_Type`, and the entry header gains the previous entry and its segments. `Log_Version` goes to 4.
- **`Rose.Limits`:**
  - `Segment_Pages`, `Clean_Free_Segments`, `Clean_Segment_Limit`, `Clean_Margin_Segments` and `Log_Reserve_Segments`;
  - `Clean_Start_Percent`, `Clean_Read_Limit`, `Clean_Copy_Limit` and `Log_Reserve_Pages` go.
- **Scripts:**
  - `check-log.py` reads the root, the entry headers and the summaries, and checks the segment bitmap against them;
  - `set-log-size.py` shrinks the partition to a whole number of segments;
  - `set-log-start.py` and test-log-wrap go, since nothing wraps. Their place is taken by a test that the log reuses freed segments out of order, and that cold segments are left alone;
  - test-log-full keeps its purpose, and has to pass however large the install's entries are.

Compatibility is not kept. A disk with a version 3 log isn't restored, and is installed again.

### 10. Tables are written only where they changed

Amended by #1951. Every commit wrote all the tables again: the kernel's (with the store's) and `mem`'s. On the live instance, idle with 151 persistent processes, an entry was 492 pages: 329 of the kernel's tables, 155 of `mem`'s, 3 of the index and 5 of memory. Between two consecutive entries, 166 of 167 cap pages and 152 of 155 of `mem`'s table pages were the same. Since #1955 (kernel tables version 17), 164 of 165 process records are the same too. So about 480 of the 492 pages repeat the entry before.

- **`log` finds the unchanged pages by their contents.** It keeps the SHA-256 digest of each table page of the last committed entry, with the page's location. When a table page is appended and its digest is one of those, `log` doesn't write it, and names the earlier copy instead. Nothing else changes for the writers: the checkpoint server and `mem` append their tables as before. SHA-256 rather than a faster hash because a table page holds values that programs choose, such as registers and invocation words: with a hash that isn't built against deliberate collisions, a program could make a page that collides with another, and a restore would bring back the wrong one. `log` already had it (`Rose.Crypto.SHA_256`).
- **Each entry has a table map.** It lists, for each of the entry's pages that an earlier entry wrote, the page's index in the entry, the owner of its tables, and its location: 8 bytes, so 509 to a page, and at most 4 pages. A page that would go past them is written. The map's pages are the last of the pages in the entry's segments, and the entry header's `Map_Count` says how many it names. The entry's pages are numbered as before, counting the mapped ones, so `Checkpoints.Log_Reader` reads an entry's tables through its map, and `restore` doesn't change. `mem` reads its own tables from the last entry at start (`Mem.Cleaning.Load_Usage`), through the map too.
- **A table page is live while the last committed map names it,** and cleaning counts it. `mem`'s segment usage doesn't count table pages, as before. Instead, when `mem` cleans after a new commit, it reads that entry's map (1 to 4 pages, through `Page_Log.Read`, as it reads its own tables) and counts the pages it names in each segment. When cleaning chooses, it adds them to the segment's live count. Without them, a segment of mapped pages looks empty: cleaning chooses it first, `log` copies its pages to a new segment (the next bullet), and that segment looks empty in turn, so cleaning gives back nothing and goes on to segments that are full. Testing found this. Nothing about the counts is saved, and no interface changes.
- **`log` copies the mapped pages of a segment being freed.** `mem` asks `log` to free a segment at the end of its part of a checkpoint (`Free_Segment`), after the kernel's tables are appended, so the open entry's map may already name pages in it. At commit, `log` reads each of those and writes it again after the entry's other pages, and the map names the copy. A segment being freed is never mapped again: its pages' digests are passed over. This replaces the draft's refusal: `Free_Segment` doesn't return a result, so `mem` would count a refused segment as free, and never ask again.
- **After a restore, the first checkpoint writes all its tables,** since `log` starts with no hashes. It could instead read the last entry's tables at start to rebuild them. That costs about 500 reads at each boot to save about 500 writes once, so it isn't done.
- **Which entries can be restored is unchanged** (section 7). An older entry's map can name a page in a segment freed since, as its index already can, and that entry is older than the last commit that freed segments.

An idle checkpoint is then about 20 pages: the few changed table pages, each table's header, the map, the index and memory. The reserve (section 8) is unchanged: `Checkpoint_Written_Pages` still has to allow for a checkpoint in which everything changed, such as the first after a restore.

**Formats.** `Log_Version` goes to 5: the entry header's reserved word becomes `Map_Count`, and the map's pages end the entry. The kernel's, the store's and `mem`'s tables keep their versions, since only where their pages are changes. `log` still reads a version 4 entry, which has no map and its tables in place, so 0.6.0 reads 0.5.N's log without converting it (ADR 0031, section 7; #1953). `check-log.py` reads maps, and checks that every location a map names is in a segment the root doesn't list as free.

**Alternatives considered.**

- **Marking pages dirty where they change.** The kernel would mark a process record whenever any field that it saves changes, and `mem` its table entries. That needs no hashing, but a field that is missed leaves a stale record that is restored without any sign of it. Comparing contents can't miss a change.
- **Reading the earlier copy back to compare,** in place of a hash. Exact, but about 500 reads at each checkpoint to save writes, on a disk where `ata` is already the bottleneck.
- **Entries holding only what changed since the last,** with `restore` applying them in turn. `restore` would then read a chain of entries back to a full one, and cleaning would have to keep the chain. The map gives the same writes with one entry to read.
- **Taking checkpoints less often.** Fewer, larger entries, and more work lost in a crash.

**Open questions.**

- **Whether `mem`'s segment usage table, which changes at every checkpoint, should be split** so that only its changed pages are written. It is 3 pages now, and grows with the partition.

### 11. Below the reserve

Amended by #2122. Section 8 guarantees one checkpoint once the log reaches its reserve. That checkpoint can leave the log below it, and nothing guaranteed the next. An update made that happen: the first update of the live disk left its log at 28 free segments, with a reserve of 39, and test-update-low-log, which updates a disk whose log is just above its reserve, found what goes wrong below it:

- **A checkpoint no longer fits.** After the second update, a test program wrote 6,144 pages under the dirty limit of 8,192. The first checkpoint then needed about 32 segments, with 27 free, and the log filled.
- **Checkpoints ran back to back** (#2142). `mem` asked for one whenever it had stopped paging out, and each wrote its tables and freed nothing: 1,959 in one update.
- **A handover deadlocked.** The old process of a replacement took a write fault at the dirty limit, and `mem` held it for a checkpoint. The kernel refuses checkpoints during a handover (ADR 0032, section 5), so the handover never finished.
- **The tables were larger than their margin.** The first checkpoint after a restore writes all its tables (section 10). The kernel's took 526 to 627 pages, with 512 allowed for everyone's.
- **A checkpoint left too little to clean.** Cleaning copies pages forward only while the room for a commit of tables is free (`Copy_Forward`), 8 segments with these margins. A checkpoint that took the log below that left cleaning unable to copy, so no commit freed a segment again.
- **A commit's notice was lost.** `log` tells `mem` of a commit with a send that doesn't wait (`Log_Committed`), and the send is lost if `mem` isn't receiving then. Below the reserve, with faults held, it rarely is. `mem` then never cleaned again, and asked at each checkpoint to free the segments it had cleaned before, after `log` had freed them and used them again. So `log` freed segments of live pages, and the index named pages in free segments: the disk could no longer be restored.
- **Nothing waited before the first checkpoint.** A write fault past the dirty limit waits only if `mem` can ask for a checkpoint, and `mem` had the checkpoint server's cap for that only from the first checkpoint's call, about 30 seconds into a boot. On each boot of a new set, a `file` server writes about 6,160 pages before then. One such boot started with 39 free segments, under a limit of 3,272 pages; its first checkpoint wrote 6,636, left 9 free, and the log filled.
- **Cleaning rewrote index pages of processes that had ended.** `End_Process` forgot a process's table of changes but not its index, and `check-log.py` found an index page for a process that wasn't in the tables.

The decision:

- **The dirty limit follows the free log.** It is not `Max_Dirty_Pages` but the pages a checkpoint can write into the free segments, after room to clean and the open segment:

  ```
  Dirty_Limit = min (Max_Dirty_Pages,
                     (Free_Segments - Clean_Margin_Segments - 1 - Log_Commit_Segments)
                       * (Segment_Pages - 1)
                     - Checkpoint_Written_Pages - Handover_Written_Pages - Log_Table_Margin)
  ```

  or 0 if that is negative. At or above the reserve it is `Max_Dirty_Pages`, so section 8 is the case where the log is full enough. `mem` works it out again when it opens the log and after each round of cleaning, once the round's copies are written. A checkpoint at the limit leaves room for cleaning to copy, and for the commit that frees what it copied. A write fault that would pass it is held, and asks for a checkpoint, as at `Max_Dirty_Pages` before. So every checkpoint fits in what is free, not only the first one below the reserve. Its commit frees the segments the previous round cleaned, the next round cleans until `Clean_Free_Segments` will be free (section 6), and the limit rises again.
- **`mem` knows the free log before restored processes run.** It opens the log when `init` connects it, before `restore` starts any process. It no longer waits for its first page out. Otherwise a process restored into a low log writes under the full limit before `mem` has read how much is free, which is how the 6,144 pages above got in.
- **`mem` can ask for a checkpoint from the start of a boot** (#2233). The checkpoint server gives it its `Request_Checkpoint` cap with `Memory.Set_Checkpointer` when it starts, and not only with the first checkpoint, so a write that would pass the limit waits before then too. Without it, a new set's first checkpoint in test-update-low-log left the log with 6 to 10 free segments, below room to clean and commit again.
- **Below the reserve, only what needs a checkpoint asks for one** (#2142): a held fault, a full table of changes, or a replacement waiting for room. Changes that have stopped don't ask by themselves. The processes that write wait while the log climbs back, and the others go on.
- **Handovers have a margin of their own** (#2122). During a replacement, the old process and the processes it launched may write past the dirty limit, up to `Handover_Written_Pages` (2,048). Most handovers write about 30 pages, and `file`'s wrote 1,054. `mem` refuses `Replace_Process` with `Request_Would_Block`, and asks for a checkpoint, unless that much is left under the limit. `restore` tries again every 100 ms, for up to two minutes, so a replacement starts after a commit has made room for it. Nor does it start while a checkpoint has yet to commit (#2233): until then the limit is the one from before that checkpoint, and its commit could take it to 0 during the handover, where a write of a process outside the replacement, such as `exec` launching the new version, would wait for ever. No checkpoint, and so no commit, comes during a handover, so the limit doesn't change before it ends.
- **`Log_Table_Margin` covers tables written in full,** the kernel's, the store's and `mem`'s, at 1,536 pages. They grow with the processes, about three pages each in the kernel's; the largest seen is 1,070, during an install. test-log-full and test-update-low-log fail if an entry's tables take more.
- **`mem` goes by the log's sequence, not by its message.** The segments that `mem` asked to free in its part of an entry are free once the log's last committed entry is that one or later. And if no `Log_Committed` has come since its part of a checkpoint, `mem` looks at the log's last committed entry before it next waits, and does what follows a commit: it pages out again, and cleans.
- **A process that ends is taken out of the index** (`Mem.Log_Index.Forget`), as well as the table of changes. Its pages are still counted in their segments until cleaning finds them dead (section 5), but cleaning no longer copies them forward.

test-update-low-log updates twice, checks the log with `check-log.py` after each update, and fails an update that takes more than three checkpoints in each 30 seconds, plus 10. It also fails if a commit leaves the log with fewer free segments than room to clean and commit again, `Clean_Margin_Segments + 1 + Log_Commit_Segments`, as `log` reports each time a commit leaves it below the reserve.

**Alternatives considered.**

- **A larger reserve.** It still guarantees only the first checkpoint below it, and a log that falls further is where it was.
- **`restore` taking a checkpoint before each replacement.** It doesn't help a log too low for the checkpoint, and costs a checkpoint for each server on every update.
- **Refusing to update a disk whose log is below its reserve.** The live disk runs there after one update, so it couldn't be updated again until it was idle for long enough to recover.
- **Asking for a checkpoint whenever cleaning has segments to free.** This was tried, and ran more checkpoints back to back than before: 2,582 in the same update.

**Open questions.**

- **A limit of 0.** When the log is low enough, any write by a persistent process waits for a commit. That keeps the log safe. Whether interactive programs stay usable that way hasn't been measured.
- **Whether `log` should report the size of the last tables written in full,** so that `mem` uses that size rather than a constant `Log_Table_Margin`.

## Consequences

- **A low log always recovers,** as long as the live pages fit in the partition outside the reserve. #1599 goes, and test-log-full no longer depends on the size of the install's first checkpoint.
- **Cold data stays put.** A segment that is all live is never cleaned, so the library's files and the install's programs are written once, not once a lap.
- **Paging out costs less of the log:** one page for a page, not 8/7, as the summaries replace the batch headers.
- **Each commit costs a write of the root,** of one page, and closes a segment, which can leave pages unused in it. Those pages are cheap to clean, since they hold nothing. Whether that's worth it, and the segment size, are open questions.
- **`mem` holds a table of segment usage,** of 12 KiB for today's partition, which grows with the partition and is saved in each entry.
- **Restores and faults are unchanged,** apart from how `log` finds an entry's pages. `restore` still reads one entry and the shared pages, and a fault still reads the page that the index names.
- **The log's format, `mem`'s tables and four interfaces change together,** with `log`, `mem`, `restore`, the checkpoint server and the scripts. An installed system has to be installed again.
- **Wrapping goes,** and with it #989's case of a batch on both sides of the wrap, `Append_Batch`'s `Wrap`, and `set-log-start.py`.
- **Encryption (ADR 0019) is unaffected.** `crypt` tweaks by block address, and segments are ranges of blocks.

## Alternatives considered

- **Lifting the copy limit when the log is low** (branch `1599-clean-copy-limit`). One round then copies up to half the table of changes, which saves a commit's tables for each round it avoids. It wasn't enough: an entry with 3,652 live pages still didn't fit in 3,000 free. However large the limit, the guarantee still depends on the oldest entry.
- **Freeing part of an entry.** `log` could start the log at any page, not only at an entry's header, and free exactly what cleaning has walked. This fixes the guarantee, as the reserve then only has to cover a round. But the log is still cleaned oldest first, so cold data is still copied on every lap. And the log's start and the first whole entry have to be tracked separately. It is the special case of this decision with one-page segments, cleaned in order.
- **Bounding the size of an entry,** so that the reserve covers the largest. Every writer would have to keep to the bound, the install and a restore with many changed pages included, and the guarantee would break when one doesn't. The cost of cold data stays the same.
- **A larger reserve, or a larger margin in test-log-full.** These make the nightly pass, and leave a running system able to fill its log in the same way.

## Open questions

- **The segment size.** 256 pages makes a summary fit in one page, and a commit's tables (about 280 pages now) take about one segment. Larger segments waste less at each commit, and make cleaning coarser.
- **Whether a commit has to close its segment.** Writing the summary at each commit and going on in the same segment would waste nothing. But the summary would then be rewritten in place, so it needs two copies, or a log of its own.
- **Indexing shared pages** (ADR 0028, open questions). With an index for shared pages, `restore` would read only the last entry, and a freeing checkpoint wouldn't have to save every written shared page again. That cost grows with the display server's surfaces, and every round that frees segments pays it. Until then, rounds that free segments may have to be spaced out when the log isn't low.
- **Counting down the pages of a process that has gone.** The counts stay high until cleaning finds them dead (section 5). If that makes cleaning choose badly, `mem` could walk a gone process's index when it is idle.
- **Who pays for log space** (ADR 0028, open questions), which segments make easier to count by bank.
