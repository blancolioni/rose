with System;

with Rose.Capabilities;
with Rose.Checkpoints;
with Rose.Words;

package Mem.Page_Log is

   --  The log server's Page_Log (ADR 0028), which init gives mem once the
   --  log server is running (Processes.Memory.Set_Page_Log). It is
   --  opened the first time it is used, rather than when it is given, so
   --  that mem doesn't wait for the log server while init does.

   procedure Set_Cap (Cap : Rose.Capabilities.Capability);

   function Is_Available return Boolean;
   --  Init has given mem the cap. Opens the client the first time.

   function Append
     (Page : System.Address;
      Tag  : Rose.Checkpoints.Log_Tag)
      return Rose.Words.Word_32;
   --  Append the page at Page, which is page aligned, to the open entry
   --  with the tag Tag (ADR 0064, section 2), and return its log page,
   --  or 0 if the entry has failed. The page is sent from where it is,
   --  rather than copied into an invocation buffer.

   procedure Append_Batch
     (Pages : System.Address;
      Count : Positive;
      First : out Rose.Words.Word_32);
   --  Append the Count pages at Pages, next to each other and page
   --  aligned, to the open entry in one call (Page_Log.Append_Batch,
   --  #974): a listing page and the pages it lists, which the log server
   --  tags from it. The listing isn't written. They are sent from where
   --  they are. First is the log page of the first listed page, or 0 if
   --  the batch wasn't appended. A batch never spans two segments, so
   --  listed page I from 1 is at First + I - 1.

   procedure Read
     (Log_Page : Rose.Words.Word_32;
      Page     : System.Address);
   --  Read log page Log_Page into the page at Page.

   procedure Fail_Checkpoint;
   --  Tell the log server to drop the checkpoint's pages when it commits.
   --  The pages appended before the checkpoint stay in the open entry.

   procedure Discard_Pages (From : Rose.Words.Word_32);
   --  Between checkpoints, drop log page From of the open entry, and
   --  every page after it, after an append of a batch failed. From is
   --  the log page of the batch's first page, or 0 if that append failed.

   type Log_Space is
      record
         Free_Segments : Rose.Words.Word_32;
         Open_Segment  : Rose.Words.Word_32;
         Segment_Count : Rose.Words.Word_32;
         Free_Pages    : Rose.Words.Word_32;
         Last_Entry    : Rose.Words.Word_32;
         Last_Sequence : Rose.Words.Word_32;
      end record;

   function Space return Log_Space;
   --  How the log's segments are used (Page_Log.Get_Space), or all 0 if
   --  init hasn't given mem the log: how many segments are free, the
   --  open entry's segment or 0, how many segments the log has, how many
   --  pages can still be appended, and the log page and sequence number
   --  of the last committed entry's header. It opens the client, but
   --  doesn't load the table of segment usage, as Is_Available does.

   function Free_Segments return Rose.Words.Word_32;
   --  How many of the log's segments are free, or 0 if it isn't
   --  available.

   procedure Free_Segment (Segment : Rose.Words.Word_32);
   --  When the open entry commits, free Segment (Page_Log.Free_Segment,
   --  ADR 0064, section 7).

   --  Where the pages of a checkpoint's batch went. They are appended one
   --  at a time, at consecutive log pages until a segment fills and the
   --  next goes after the summary of another, so the map is a run of
   --  consecutive log pages for each segment the batch is in.

   Max_Batch_Runs : constant := 128;

   type Batch_Map is private;

   procedure Clear (Map : in out Batch_Map);
   --  Make Map the map of a batch with no pages.

   procedure Add
     (Map      : in out Batch_Map;
      Log_Page : Rose.Words.Word_32;
      Success  : out Boolean);
   --  The batch's next page went to Log_Page. Success is False if Map
   --  has no room for another run.

   function Log_Page_Of
     (Map   : Batch_Map;
      Index : Rose.Words.Word_32)
      return Rose.Words.Word_32;
   --  The log page of the batch's page Index, from 0, or 0 if the batch
   --  has no such page.

private

   type Batch_Run is
      record
         First_Index : Rose.Words.Word_32 := 0;
         Log_Page    : Rose.Words.Word_32 := 0;
      end record;

   type Batch_Run_Array is array (1 .. Max_Batch_Runs) of Batch_Run;

   type Batch_Map is
      record
         Count : Rose.Words.Word_32 := 0;
         Last  : Natural := 0;
         Runs  : Batch_Run_Array;
      end record;
   --  Count pages, in runs 1 .. Last: run J is the pages from its
   --  First_Index on, at consecutive log pages from its Log_Page.

end Mem.Page_Log;
