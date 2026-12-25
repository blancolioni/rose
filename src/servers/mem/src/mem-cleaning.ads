with Mem.Page_Log;

package Mem.Cleaning is

   --  Cleaning the checkpoint log by segment (ADR 0064, section 6).
   --  After each commit, if fewer than Rose.Limits.Clean_Free_Segments
   --  segments are free, mem chooses the segments that give back most
   --  for their cost, by the table of segment usage (Mem.Segment_Usage):
   --  (1 - u) * age / (1 + u), where u is how full of live pages a
   --  segment is, and age how many commits ago it was written. A segment
   --  full of live pages, or written by the last committed entry, is
   --  never chosen.
   --
   --  For each one, mem reads its summary, and copies forward the pages
   --  its tags say are still live: a process page that the index, or
   --  the table of changes, names there, with Copy_Forward, and an index
   --  page that a committed directory names, by writing it again at the
   --  next checkpoint (Mem.Log_Index.Rewrite). Then it asks the log to
   --  free the segment when that checkpoint commits. Shared pages are
   --  not copied: a checkpoint that frees segments saves every shared
   --  page that has been written again (Prepare_Checkpoint).
   --
   --  A round cleans at most Rose.Limits.Clean_Segment_Limit segments,
   --  unless fewer than Rose.Limits.Log_Reserve_Segments are free: then
   --  it cleans until Clean_Free_Segments will be free, not just the
   --  reserve, since the next checkpoint would take the log below the
   --  reserve again (#1750). It stops when the table of changes is half
   --  full (Mem.Virtual_Map.Can_Copy), or when Max_Freeing segments wait
   --  to be freed. Where it is isn't saved: after a restore, it chooses
   --  again.

   procedure Load_Usage;
   --  The log is open: if it has a committed entry, which is the
   --  checkpoint that was restored, read the table of segment usage from
   --  mem's tables in it, which its segments' summaries tag.

   procedure Clean;
   --  A round of cleaning, after the log server has committed an entry.

   procedure Prepare_Checkpoint;
   --  Before mem writes its part of a checkpoint: if segments are freed,
   --  every shared page that has been written is saved again.

   procedure Free_Cleaned;
   --  mem has written its part of a checkpoint: ask the log server to
   --  free the segments that have been cleaned when it commits.

   procedure Follow_Log_Space (Space : Mem.Page_Log.Log_Space);
   --  Set mem's limit of changed pages to what a checkpoint can save in
   --  the log's free segments (ADR 0064, section 11). The log's reserve
   --  has room for Rose.Limits.Max_Dirty_Pages, but once the log is below
   --  it, as after an update that left two versions of each program in
   --  the log, a checkpoint of that many would fill the log, and none
   --  could commit again (#2122). The rest of the reserve's terms keep
   --  their room: the pages written during a checkpoint and during a
   --  handover, the tables, the cleaning margin, the open segment, and
   --  the commit after the checkpoint, which frees what cleaning copied
   --  (Rose.Limits.Log_Commit_Segments). A
   --  log with no segments, as before an install adds its device, leaves
   --  the limit as it is.

end Mem.Cleaning;
