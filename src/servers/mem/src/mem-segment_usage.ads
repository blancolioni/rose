with System;

with Rose.Words;

package Mem.Segment_Usage is

   --  The table of segment usage (ADR 0064, section 5): for each segment
   --  of the checkpoint log, how many of its pages are live copies that
   --  mem wrote, process pages and index pages, and the sequence number
   --  of the latest committed entry that wrote to it. Cleaning chooses
   --  its segments from it (Mem.Cleaning). The counts can be too high,
   --  never too low: the pages of a process that has gone are not
   --  counted down, and cleaning finds them dead.
   --
   --  A segment is numbered as the log server numbers it, so that log
   --  page N is in segment N / Rose.Limits.Segment_Pages.

   procedure Start
     (Segment_Count : Rose.Words.Word_32;
      Success       : out Boolean);
   --  Make room for Segment_Count segments, which mem counts as free to
   --  begin with. Success is False if mem has no memory for them, or if
   --  the log has more segments than a root can say are free.

   function Segment_Count return Natural;
   --  The segments that the table has room for, or 0 before Start.

   function Segment_Of (Log_Page : Rose.Words.Word_32) return Natural;

   procedure Add_Page (Log_Page : Rose.Words.Word_32);
   --  mem has appended a copy of a process page or an index page at
   --  Log_Page.

   procedure Remove_Page (Log_Page : Rose.Words.Word_32);
   --  The copy at Log_Page is no longer named by anything: the table of
   --  changes had it, and has a newer copy now.

   procedure Remove_At_Commit (Log_Page : Rose.Words.Word_32);
   --  The copy at Log_Page is no longer needed once the checkpoint being
   --  written commits, since its index names another.

   procedure End_Checkpoint (Committed : Boolean);
   --  mem's part of a checkpoint is done. If Committed, the copies given
   --  to Remove_At_Commit are counted down, and otherwise forgotten.

   function Live (Segment : Natural) return Natural;
   --  The live pages of Segment.

   function Written (Segment : Natural) return Rose.Words.Word_64;
   --  The sequence number of the latest committed entry that wrote to
   --  Segment, or 0 if mem counts it as free or the open entry's.

   procedure Stamp
     (Segment  : Natural;
      Sequence : Rose.Words.Word_64);
   --  The committed entry Sequence wrote to Segment.

   function Stamped return Rose.Words.Word_64;
   procedure Set_Stamped (Sequence : Rose.Words.Word_64);
   --  The latest entry whose segments have been stamped.

   procedure Free (Segment : Natural);
   --  The log has freed Segment.

   Max_Freeing : constant := 64;

   procedure Mark_Freeing (Segment : Natural);
   --  Segment has been cleaned: mem asks the log to free it at each
   --  checkpoint until one commits (Mem.Cleaning), and its tables count
   --  it as free. At most Max_Freeing are marked.

   procedure Commit_Freeing;
   --  The segments marked are free.

   function Is_Freeing (Segment : Natural) return Boolean;

   function Freeing_Count return Natural;

   function Freeing_Segment (Index : Positive) return Natural;
   --  The segment marked Index, from 1 to Freeing_Count.

   function Page_Count return Natural;
   --  The pages that the table takes in mem's tables.

   procedure Save_Page
     (Index : Positive;
      Page  : System.Address);
   --  Fill the page at Page with page Index of the table, as it will be
   --  once the checkpoint being written commits.

   procedure Restore_Page
     (Index : Positive;
      Page  : System.Address);
   --  Page Index of the table, from the checkpoint that was restored
   --  (Mem.Cleaning.Load_Usage).

end Mem.Segment_Usage;
