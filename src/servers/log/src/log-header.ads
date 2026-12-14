private package Log.Header is

   --  The layout of the segmented log (ADR 0064). The log partition is
   --  divided into segments of Rose.Limits.Segment_Pages pages. Segment 0
   --  holds the root, in two copies at log pages 0 and 1, and the other
   --  segments hold entries. Each segment that holds entries starts with
   --  a summary page (Rose.Checkpoints.Summary_Page).

   Root_Magic  : constant Rose.Words.Word_64 := 16#524F_4F54_4C4F_4734#;
   Entry_Magic : constant Rose.Words.Word_64 := 16#7E75_3634_A356_8547#;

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

   --  An entry is a chain of segments. Its pages are the pages of its
   --  segments, in order, not counting their summaries: element J of
   --  Segments is Segment * 256 + Count, where Count is how many of the
   --  segment's pages after its summary are the entry's, from its page 1
   --  on. The header is written at commit, as the page after the last
   --  segment's pages, and names the header of the entry before, or 0.
   --  Page_Count is the number of the entry's pages, not counting the
   --  header.
   --
   --  Start_Sequence is the root's Oldest_Sequence once the entry is
   --  committed (#953).

   Max_Entry_Segments : constant := (Log_Page_Size - 64) / 4;

   type Segment_Entry_Array is
     array (1 .. Max_Entry_Segments) of Rose.Words.Word_32
     with Pack, Size => Max_Entry_Segments * 32;

   type Entry_Flags is new Rose.Words.Word_32;

   Is_Active_Entry : constant Entry_Flags := 1;

   type Entry_Header_Type is
      record
         Magic          : Rose.Words.Word_64 := Entry_Magic;
         Version        : Rose.Words.Word_32 := Log_Version;
         Flags          : Entry_Flags := 0;
         Generation     : Rose.Words.Word_64 := 0;
         Sequence       : Rose.Words.Word_64 := 0;
         Previous       : Log_Location_Id := 0;
         Page_Count     : Rose.Words.Word_64 := 0;
         Start_Sequence : Rose.Words.Word_64 := 0;
         Segment_Count  : Rose.Words.Word_32 := 0;
         Reserved       : Rose.Words.Word_32 := 0;
         Segments       : Segment_Entry_Array := (others => 0);
      end record
     with Pack, Size => Log_Page_Bits;

end Log.Header;
