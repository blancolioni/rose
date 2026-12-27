package Rose.Limits is

   Max_Processes : constant := 65_535;
   --  The most processes there can be at once, boot modules included: as
   --  many as a process id holds, so in practice there is no fixed limit
   --  (#1468). The kernel's and mem's process tables grow as processes
   --  are added (#1464, #1466), and a launch is refused when the kernel's
   --  heap, mem's tables or the launcher's bank have no room for it.
   --
   --  It was 64 until #913, 80 until #1437, and 96 until #1468. A
   --  checkpoint doesn't depend on it, so one made with an old limit
   --  restores.
   --
   --  Nothing refuses a launch because physical memory is full: the
   --  launch goes ahead, and the processes there are thrash, as mem drops
   --  pages that they then fault on again. How to refuse instead, and what
   --  was tried, is in #1552; mem making progress while it thrashes is
   --  #1550.

   Mem_Boot_Entries : constant := 24;
   --  The memory server's table keeps entries 1 to Mem_Boot_Entries for
   --  boot modules, and gives launched processes the rest, so that a boot
   --  module never takes the entry of a process that a restore brings
   --  back (#873). The install media boots about 19 modules.
   --
   --  The table grows, a chunk of entries at a time, as mem has more
   --  processes (Mem.Processes, #1466), so mem has room for every process
   --  the kernel can run while it has memory for their entries, and the
   --  kernel's limit is reached first (#1090). Until #1466 it had
   --  Mem_Boot_Entries + Max_Processes entries. A checkpoint keeps each
   --  process's entry number as a word, so the format didn't change.

   Cap_Page_Quota : constant := 64;
   --  The pages of capabilities a process can have (#1465). A page holds
   --  252 capabilities and their active bits (Rose.Kernel.Cap_Slots), and
   --  the kernel takes one from its heap only when every capability in the
   --  others is in use. Until #1465 every process had at most 16 pages of
   --  256. This is the quota for every process for now, until a process's
   --  bank pays for its pages (ADR 0014/0015, #1440).

   Max_Process_Caps : constant := 252 * Cap_Page_Quota - 1;
   --  The highest capability a process can have, 16,127: capability 0 is
   --  no capability, though its slot is counted. Rose.Kernel.Cap_Tables
   --  checks that this agrees with its pages.

   Page_Size : constant := 2 ** 12;

   Max_Command_Metadata : constant := 16_384;
   --  The most bytes of a command's metadata, the .rose_command section
   --  that idle writes in its executable (ADR 0002), that exec serves
   --  and that a reader reads: restore, for a "previous cap" line, and
   --  petal, to bind a command and write its help. Exec says at install
   --  when a program's metadata is longer, and serves its first
   --  Max_Command_Metadata bytes. It was 4096 until #1904, which cut off
   --  trellis's 8,163, and with them the "previous cap" line that idle
   --  writes near the end, so an update never replaced trellis.
   --
   --  A reader lends the server a buffer of this size, page aligned:
   --  four of the server's eight shared pages (Max_Shared_Pages in
   --  Rose.Kernel.Processes) for the call.

   Max_Physical_Pages : constant := 2 ** 20 - 1;
   Max_Virtual_Pages : constant := 2 ** 20 - 1;

   Min_Memory_MB : constant :=
                     (if Standard'Address_Size = 32 then 96 else 128);
   --  The least memory, in MB, that Rose runs in (#1345): 96 on i686,
   --  and 128 on x86_64, whose processes take more of the kernel's heap
   --  for their page tables (#1769). It was 64 on i686 until #2358: an
   --  install on 64 MB could change nearly every page before its first
   --  checkpoint, leaving the memory server no page to drop but those
   --  of the process that was faulting, and stall. The kernel refuses
   --  to boot a machine with less (#1346), so the install media
   --  refuses to install, and a disk refuses to restore, on it.
   --  scripts/arch.sh has the same figures, as MIN_MEMORY, for the boot
   --  tests.

   Min_Mapped_Pages : constant := Min_Memory_MB * 2 ** 20 / Page_Size;
   --  The fewest pages the memory server's table of mapped pages
   --  (Mem.Page_Table) has room for: as many as a machine with
   --  Min_Memory_MB has, 24,576 on i686. The memory server sizes the table
   --  when it starts, at twice its physical pages, since processes can
   --  map a shared or cached page more than once, and at least this many
   --  (#998). It takes the table's pages from its own memory, not from
   --  the kernel's reservation for boot modules. If the table still
   --  fills, the memory server frees pages, as it does when free pages
   --  run low (Reserve_Low_Pages and Reserve_High_Pages). A page that
   --  still doesn't fit is mapped and then not tracked, and a later fault
   --  on it fails the process (#591).

   Max_Dirty_Pages : constant := 8192;
   --  The persistent pages that the memory server lets be changed since
   --  the last checkpoint, and so the most that a checkpoint writes of
   --  them. A write that would change one more pages out a batch of
   --  changed pages first, or else waits for a checkpoint (#998). This
   --  bounds the log's reserve (Log_Reserve_Segments), however large the
   --  table of mapped pages is. A page that a restore or a replayed fault
   --  changes, which can't wait, can take it past the limit, and the
   --  memory server says so in the kernel's log.

   Checkpoint_Written_Pages : constant := 256;
   --  The pages that persistent processes can write during a checkpoint
   --  without the memory server: the kernel makes them writable itself,
   --  and gives the list to the memory server at End_Page_Copies (ADR
   --  0030, sections 3 and 5). A writer past the limit waits for the
   --  end. The memory server marks them changed then, even past
   --  Max_Dirty_Pages, so the log's reserve has room for them too.

   Handover_Written_Pages : constant := 2048;
   --  The pages that the memory server lets be changed past
   --  Max_Dirty_Pages while a replacement is in progress (ADR 0032). The
   --  kernel takes no checkpoint during a handover, so a write fault held
   --  for one would never be released, and the handover would never end
   --  (#2122). The log's reserve has room for them too.

   Replacement_Room_Wait_Milliseconds : constant := 100;
   Replacement_Room_Waits             : constant := 1_200;
   --  How long a client of the memory server's Replacer waits before it
   --  asks again, when Replace_Process failed with Request_Would_Block
   --  because the changed pages left no room for a handover (#2122), and
   --  how many times: about two minutes in all. Every client waits, not
   --  only the updater's (#2263).

   Checkpoint_Copy_Frames : constant := 512;
   --  The frames the memory server gives the kernel at start-up, for
   --  copies of pages written during a checkpoint before they are saved
   --  (ADR 0030, section 6): 2 MiB. 64 ran out about 100 ms into the
   --  first checkpoint after a restore on the framebuffer, where the
   --  console draws into its surface and the install's tests write
   --  their pages again, and then the screen driver waited for the
   --  rest of the checkpoint to write its own stack, with the keys
   --  behind it (#2055).

   Reserve_Low_Pages  : constant := 64;
   Reserve_High_Pages : constant := 128;
   --  The memory server's reserve of free pages: when fewer than
   --  Reserve_Low_Pages are free, it frees pages that it can read again,
   --  cached pages that nothing maps and then clean pages of processes,
   --  until Reserve_High_Pages are free (ADR 0028, section 5; #973).

   Change_Table_Entries : constant := 4096;
   Change_Table_Bytes   : constant := Change_Table_Entries * 12;
   --  The memory server's table of changes: for each page it has paged
   --  out since the last checkpoint, the process, the page and the log
   --  page it went to (ADR 0028, sections 3 and 6; #974). Part of its
   --  writable data, like Mapped_Page_Table_Bytes.

   Max_Buffer_Pages : constant := 16;
   --  The most pages that a call can lend another process as its buffer,
   --  64 KiB: the pages that the buffer touches, from its first byte to
   --  its last, so a buffer of 64 KiB that doesn't start a page is
   --  refused. The receiver maps the buffer in its shared slots, which
   --  all of its callers share (Rose.Kernel.Processes.Max_Shared_Pages, 32
   --  slots, room for two such buffers). A call to another process that
   --  lends more fails with Buffer_Too_Large, and reaches nobody. Calls
   --  to the kernel read their buffers in place, and aren't limited by
   --  this (#1910).

   Page_Out_Batch_Pages : constant := 7;
   --  The changed pages that the memory server pages out in one batch,
   --  after a listing page, from which the log tags them without writing
   --  it (ADR 0064, section 2). It maps them next to each other to append
   --  them in one call, in a window of its writable data (#974). The
   --  listing and the pages are lent to the log. It was chosen when the
   --  kernel shared at most 8 pages with a process at once; a lent buffer
   --  can now have Max_Buffer_Pages (#1910), but the batch stays as it is.

   Segment_Pages : constant := 256;
   --  The checkpoint log is divided into segments of Segment_Pages pages,
   --  1 MiB, each starting with a summary page that tags the others (ADR
   --  0064, sections 1 and 2). A summary holds 255 tags of 16 bytes after
   --  a 16-byte header, so this is the most that fits one page. A batch
   --  never spans two segments.

   Log_Table_Margin : constant := 1536;
   --  Room for a checkpoint's tables written in full: the kernel's, the
   --  storage server's and the memory server's, as the first checkpoint
   --  after a restore writes them (ADR 0064, sections 10 and 11).
   --  check-log.py --table-margin fails an entry whose tables take more.

   Clean_Margin_Segments : constant := 2;

   Log_Commit_Segments : constant :=
                           (Log_Table_Margin + Segment_Pages - 2)
                           / (Segment_Pages - 1) + 1;
   --  Room for a commit of tables alone, and its open segment. Cleaning
   --  copies no page that would leave less (Mem.Virtual_Map.Copy_Forward),
   --  so that the commit that frees the segments it cleaned always fits
   --  (ADR 0064, section 11).

   Log_Reserve_Segments : constant :=
                            (Max_Dirty_Pages + Checkpoint_Written_Pages
                             + Handover_Written_Pages
                             + Log_Table_Margin + Segment_Pages - 2)
                            / (Segment_Pages - 1)
                            + Clean_Margin_Segments + 1
                            + Log_Commit_Segments;
   --  The checkpoint log keeps Log_Reserve_Segments free for checkpoints
   --  and cleaning (ADR 0064, section 8; #1029). Only a commit frees
   --  segments, so a log too full for a checkpoint would stay full. The
   --  memory server pages nothing out that would leave fewer than the
   --  reserve, so once the log is that low, a checkpoint's pages are only
   --  the changed pages in memory, at most Max_Dirty_Pages, the pages
   --  written during the last checkpoint and those changed past the
   --  limit during a replacement, and its tables, which take
   --  less than Log_Table_Margin: the first term, rounded up to whole
   --  segments of 255 pages. Clean_Margin_Segments is room to copy the
   --  live pages of the segments being cleaned, then the open segment,
   --  and Log_Commit_Segments is room for the commit after it, which
   --  frees the segments cleaned. It doesn't grow with the machine's
   --  memory, since the changed pages are limited, not the mapped ones
   --  (#998).

   Clean_Free_Segments : constant := 2 * Log_Reserve_Segments;
   Clean_Segment_Limit : constant := 4;
   --  The memory server cleans the log whenever fewer than
   --  Clean_Free_Segments segments are free (ADR 0064, section 6). A
   --  round, after each commit, cleans at most Clean_Segment_Limit
   --  segments, unless fewer than Log_Reserve_Segments are free: then it
   --  cleans until Clean_Free_Segments will be free (#1750), or until its
   --  table of changes is half full.

   Max_Open_Calls : constant := 24;
   --  The calls a process may have open at once (Open_Call, ADR 0043,
   --  section 3; #1068). Each takes a slot in the kernel's entry for the
   --  process, with room for its reply, whether or not it is used. A
   --  checkpoint saves them in a page of their own, which holds 24 on
   --  x86_64 (Rose.Checkpoints.Open_Call_Page).

end Rose.Limits;
