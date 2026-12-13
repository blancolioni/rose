with Rose.Checkpoints;

private package Log.Header is

   --  The layout of the segmented log (ADR 0064). The log partition is
   --  divided into segments of Rose.Limits.Segment_Pages pages. Segment 0
   --  holds the root, in two copies at log pages 0 and 1, and the other
   --  segments hold entries. Each segment that holds entries starts with
   --  a summary page (Rose.Checkpoints.Summary_Page).

   Root_Magic  : constant Rose.Words.Word_64 := 16#524F_4F54_4C4F_4734#;
   Entry_Magic : constant Rose.Words.Word_64 :=
                   Rose.Checkpoints.Log_Entry_Magic;

   --  The root says where the log's entries are, and which segments are
   --  free. A commit writes the copy that isn't the newest valid one, so
   --  a write that a crash cuts short leaves the other copy, which names
   --  the commit before. At start, the log server takes the valid copy
   --  with the higher Sequence.
   --
   --  Generation goes up by one at each reset, so that entries written
   --  before a reset are never taken for entries of the new log. Sequence
   --  goes up by one at each commit. Last_Entry is the location of the
   --  last committed entry's header, or 0 if there is none, and
   --  Last_Sequence its sequence number. Oldest_Sequence is the oldest
   --  entry that can be restored: the entry of the last commit that freed
   --  segments, or the log's first entry (ADR 0064, section 7). Checksum
   --  is the checksum of the whole page with Checksum as 0. Free (S) is
   --  set if segment S is free; segment 0 never is, and nor is a segment
   --  at or after Segment_Count.

   Max_Segments : constant := (Log_Page_Size - 64) * 8;

   type Segment_Bitmap is array (0 .. Max_Segments - 1) of Boolean
     with Pack, Size => Max_Segments;

   type Log_Root_Type is
      record
         Magic           : Rose.Words.Word_64 := Root_Magic;
         Version         : Rose.Words.Word_32 := Log_Version;
         Copy            : Rose.Words.Word_32 := 0;
         Generation      : Rose.Words.Word_64 := 0;
         Sequence        : Rose.Words.Word_64 := 0;
         Last_Entry      : Log_Location_Id := 0;
         Last_Sequence   : Rose.Words.Word_64 := 0;
         Oldest_Sequence : Rose.Words.Word_64 := 1;
         Segment_Count   : Rose.Words.Word_32 := 0;
         Checksum        : Rose.Words.Word_32 := 0;
         Free            : Segment_Bitmap := (others => False);
      end record
     with Pack, Size => Log_Page_Bits;

   --  An entry's header (Rose.Checkpoints.Log_Entry_Header), which the
   --  memory server reads too.

   subtype Entry_Header_Type is Rose.Checkpoints.Log_Entry_Header;

   Max_Entry_Segments : constant := Rose.Checkpoints.Max_Entry_Segments;

end Log.Header;
