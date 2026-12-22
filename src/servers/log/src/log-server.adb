with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Console_IO;
with Rose.Crypto.SHA_256;
with Rose.Invocation;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Storage.Block_Array.Client;
with Rose.Interfaces.Checkpoints.Kernel_Log.Server;
with Rose.Interfaces.Checkpoints.Log_Observer.Server;
with Rose.Interfaces.Checkpoints.Log_Reader.Server;
with Rose.Interfaces.Checkpoints.Page_Log.Server;
with Rose.Interfaces.Checkpoints.State.Server;

with Rose.Server;
with Rose.System_Calls.Client;

with Log.Header;

package body Log.Server is

   --  The log is divided into segments (ADR 0064). Segment 0 holds the
   --  root, and every other segment is free, or holds pages of one entry:
   --  the open entry, or a committed one. A segment's first page is its
   --  summary, which tags its other pages, and is written when the
   --  segment fills or its entry commits. An entry is a chain of segments,
   --  and its header, written at commit after its pages, lists them and
   --  names the entry before. The root names the last entry, and says
   --  which segments are free.

   use type System.Storage_Elements.Storage_Count;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;

   use Rose.Interfaces.Storage.Block_Array;
   subtype Block_Array_Client is
     Rose.Interfaces.Storage.Block_Array.Client.Block_Array_Client;

   Segment_Pages : constant := Rose.Limits.Segment_Pages;
   Usable_Pages  : constant := Segment_Pages - 1;
   --  The pages of a segment after its summary.

   Max_Log_Devices : constant := 4;

   type Log_Device_Count is range 0 .. Max_Log_Devices;
   subtype Log_Device_Index is
     Log_Device_Count range 1 .. Log_Device_Count'Last;

   type Log_Device_Record is
      record
         Block_Count    : Block_Address_Type;
         Block_Size     : Block_Size_Type;
         Multiplier     : Positive;
         Client         : Block_Array_Client;
         First_Location : Log_Location_Id;
         Last_Location  : Log_Location_Id;
         First_Segment  : Natural;
         Segment_Count  : Natural;
      end record;
   --  A device's segments are aligned to its first location, and never
   --  span two devices. The pages after its last whole segment are not
   --  used.

   Log_Devices : array (Log_Device_Index) of Log_Device_Record;
   Last_Log_Device : Log_Device_Count := 0;

   Total_Segments : Natural := 0;
   --  The segments of every device, the root's segment 0 included.

   Log_Server   : Rose.Server.Server_Context;

   Active             : Boolean := False;
   Newer              : Boolean := False;
   --  Set at start when a root on the device is a later release's, with
   --  a version above Log_Version (#1953). The log then writes nothing,
   --  and doesn't start, until the log is reset.
   Writing            : Boolean := False;
   Entry_Failed       : Boolean := False;
   --  Set when a write to the disk fails.  log can't tell which of the
   --  entry's pages reached the disk, so Commit leaves the whole entry
   --  out of the log, and the previous entry is still the last one.

   Append_Failed      : Boolean := False;
   --  Set when an append fails, because the log is full or the page is
   --  the wrong size, or when the memory server fails the checkpoint.
   --  Only the pages since the checkpoint started, or since the memory
   --  server's batch started, are lost (ADR 0028, section 11): Commit
   --  rolls the entry back to Checkpoint_Mark, and between checkpoints
   --  the memory server drops its batch with Page_Log.Discard_Pages.
   --  Appends fail until then.

   Full_Reported      : Boolean := False;
   Below_Reserve      : Boolean := False;
   --  Commit has said that the log is full, or that fewer segments than
   --  Rose.Limits.Log_Reserve_Segments are free, and hasn't said yet that
   --  this is over. Each is said once, and not at every checkpoint
   --  (#1029).

   Checkpoint_Started : Boolean := False;
   Checkpoint_Mark    : Natural := 0;
   --  Whether a checkpoint is being written, and how many pages the open
   --  entry had when it started.

   --  Nothing is reported to the console when a problem happens.  The
   --  kernel's Append and Create, and Page_Log, are on the checkpoint's
   --  path, and mem calls Page_Log while it handles a fault.  A message
   --  can wait on a persistent console that checkpoint mode has blocked,
   --  or that is waiting for mem, and the system would hang (#971).
   --  Commit reports them instead, when the kernel is leaving checkpoint
   --  mode.

   type Problem_Type is
     (No_Problem, No_Open_Entry, Bad_Page_Size, Log_Full,
      Failed_By_Memory_Server, No_Checkpoint_To_Fail,
      Cannot_Write_Pages, Cannot_Write_Header, Cannot_Write_Root,
      Entry_Too_Long, No_Checkpoint_Started,
      Unreported_Failed_Append, Bad_Read, Bad_Discard,
      Discard_During_Checkpoint, Bad_Free, Cannot_Copy_Table);

   Failure       : Problem_Type := No_Problem;
   --  Why the open entry or the checkpoint failed, if it did.

   Other_Problem : Problem_Type := No_Problem;
   Problem_Page  : Log_Location_Id := 0;
   --  The first problem since the last commit that failed nothing, and
   --  the log page or segment it was about, or 0.

   --  The root, in two copies. Roots (Current_Root) is the one on the
   --  medium that names the last commit, and a commit writes the other.

   type Root_Index is range 0 .. 1;

   Roots        : array (Root_Index) of Log.Header.Log_Root_Type;
   Current_Root : Root_Index := 0;

   Free_Map   : Log.Header.Segment_Bitmap := (others => False);
   Free_Count : Natural := 0;
   --  The segments that can be taken for the open entry: the root's free
   --  segments, less those the open entry has taken already.

   Pending_Free  : Log.Header.Segment_Bitmap := (others => False);
   Pending_Count : Natural := 0;
   --  The segments that Free_Segment asked the next commit to free.

   Take_Cursor : Natural := 1;
   --  Where the search for a free segment starts.

   Open_Header  : Log.Header.Entry_Header_Type;
   Open_Summary : Rose.Checkpoints.Summary_Page;
   Open_Segment : Natural := 0;
   Open_Slot    : Natural := 0;
   --  The open entry's header, built as it grows, and the summary of the
   --  segment it is writing, which is Open_Segment, or 0 if it has none
   --  yet; Open_Slot is how many of that segment's pages are written.

   Last_Header  : Log.Header.Entry_Header_Type;
   --  The last committed entry's header, if Roots (Current_Root) names
   --  one.

   Reader_Summary : Rose.Checkpoints.Summary_Page;
   --  A summary that Find_Tables reads.

   Max_Listed : constant := 2048;
   Entry_List : array (1 .. Max_Listed) of Log_Location_Id :=
                  (others => 0);
   Listed     : Natural := 0;
   --  The entries that Log_Reader reads, oldest first: those from the
   --  root's Oldest_Sequence on, which can all be restored (ADR 0064,
   --  section 7). If there are more than Max_Listed, the oldest are not
   --  listed.

   Pages_Read    : Rose.Words.Word_64 := 0;
   Pages_Written : Rose.Words.Word_64 := 0;
   --  The log pages that Operate has read and written since boot, which
   --  Log_Observer serves (#1930).

   Cached_Location : Log_Location_Id := 0;
   Cached_Header   : Log.Header.Entry_Header_Type;
   Cursor_Segment  : Natural := 1;
   Cursor_Before   : Natural := 0;
   --  The header of the listed entry at Cached_Location, if that is not
   --  0, so that reading an entry's pages doesn't read its header each
   --  time; and where the last read was in its segments: Cursor_Before
   --  is the number of its pages before segment Cursor_Segment.

   Log_Page_Buffer_Count : constant := 8;
   type Page_Buffer_Count is range 0 .. Log_Page_Buffer_Count;
   subtype Page_Buffer_Index is
     Page_Buffer_Count range 1 .. Page_Buffer_Count'Last;

   subtype Log_Page is
     System.Storage_Elements.Storage_Array (1 .. Log_Page_Size);

   Page_Buffer           : array (Page_Buffer_Index) of Log_Page;
   Page_Buffer_Last      : Page_Buffer_Count := 0;
   Page_Buffer_Loc       : Log_Location_Id := 0;
   --  Pages of the open segment, at consecutive locations from
   --  Page_Buffer_Loc, that are not on the disk yet.

   Invoke_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Log_Page_Buffer_Count * Log_Page_Size)
     with Alignment => 4096;

   --  A checkpoint's tables are written only where they changed (ADR
   --  0064, section 10, #1951). Committed_Hashes has the SHA-256 digest
   --  and the location of each table page of the last committed entry,
   --  and Lookup finds them by digest. Open_Hashes has the open entry's,
   --  with each page's index in the entry, and becomes Committed_Hashes
   --  when the entry commits. A table page appended with the digest of a
   --  committed one isn't written: Open_Map names the committed copy for
   --  its index instead. An entry's first Max_Hashed table pages are
   --  hashed, and its map has room for Max_Mapped_Pages: the pages past
   --  either are written.
   --
   --  The hashes start empty at each boot, so the first checkpoint after
   --  one writes all its tables.

   Max_Hashed : constant := 2048;

   type Hashed_Page is
      record
         Digest   : Rose.Crypto.SHA_256.Digest;
         Location : Log_Location_Id;
         Index    : Natural;
      end record;

   type Hashed_Page_Array is array (1 .. Max_Hashed) of Hashed_Page;

   Committed_Hashes : Hashed_Page_Array;
   Committed_Count  : Natural := 0;
   Open_Hashes      : Hashed_Page_Array;
   Open_Hash_Count  : Natural := 0;

   Lookup_Size : constant := 2 * Max_Hashed;
   Lookup      : array (0 .. Lookup_Size - 1) of Natural :=
                   (others => 0);
   --  The indexes in Committed_Hashes of the committed pages, each at
   --  Slot_Of its digest, or the first slot after that is free, round to
   --  the start. A free slot is 0.

   function Slot_Of (Digest : Rose.Crypto.SHA_256.Digest) return Natural
   is ((Natural (Digest (1)) * 256 + Natural (Digest (2)))
       mod Lookup_Size);

   type Map_Entry_Array is
     array (1 .. Rose.Checkpoints.Max_Mapped_Pages)
     of Rose.Checkpoints.Table_Map_Entry;

   Open_Map    : Map_Entry_Array;
   Open_Mapped : Natural := 0;
   --  The open entry's table map, in order of index.

   Cached_Map    : Map_Entry_Array;
   Cached_Mapped : Natural := 0;
   --  The table map of the entry at Cached_Location.

   Map_Page : Rose.Checkpoints.Table_Map_Page;
   --  A page of a table map, being written or read.

   Copy_Buffer : Log_Page
     with Alignment => 4096;
   --  A table page being copied at commit.

   function Index_Of
     (Item : Rose.Checkpoints.Table_Map_Entry)
      return Natural
   is (Natural (Item.Index and Rose.Checkpoints.Map_Index_Mask));

   function Owner_Of
     (Item : Rose.Checkpoints.Table_Map_Entry)
      return Rose.Words.Word_32
   is (Item.Index / 2 ** Rose.Checkpoints.Map_Index_Bits);

   function Segment_Of_Entry (Value : Rose.Words.Word_32) return Natural
   is (Natural (Value / Segment_Pages));

   function Count_Of_Entry (Value : Rose.Words.Word_32) return Natural
   is (Natural (Value mod Segment_Pages));

   function Make_Entry
     (Segment : Natural;
      Count   : Natural)
      return Rose.Words.Word_32
   is (Rose.Words.Word_32 (Segment) * Segment_Pages
       + Rose.Words.Word_32 (Count));
   --  An element of an entry header's Segments.

   procedure Add_Log_Device
     (Id     : Rose.Objects.Capability_Identifier;
      Device : Rose.Capabilities.Capability);

   procedure Append
     (Id   : Rose.Objects.Capability_Identifier;
      Data : System.Storage_Elements.Storage_Array);
   --  Kernel_Log.Append: a page of the kernel's tables, or the store's.

   procedure Append_Batch
     (Id    : Rose.Objects.Capability_Identifier;
      Pages : System.Storage_Elements.Storage_Array;
      First : out Rose.Words.Word);
   --  Page_Log.Append_Batch.

   function Append_Data
     (Data    : System.Storage_Elements.Storage_Array;
      Tag     : Rose.Checkpoints.Log_Tag;
      Counted : Boolean := True)
      return Log_Location_Id;
   --  Append Data to the open entry, tagged with Tag, and return the
   --  location it was written to, or 0 if it wasn't.

   function Append_Page
     (Id    : Rose.Objects.Capability_Identifier;
      Page  : System.Storage_Elements.Storage_Array;
      Kind  : Rose.Words.Word;
      Owner : Rose.Words.Word;
      Thing : Rose.Words.Word_64)
      return Rose.Words.Word;

   function Append_Table
     (Data  : System.Storage_Elements.Storage_Array;
      Owner : Rose.Words.Word_32)
      return Log_Location_Id;
   --  Append a page of Owner's tables to the open entry, or map the copy
   --  that the last committed entry has, if it is the same (ADR 0064,
   --  section 10). Returns its location, or 0 if it can't be appended.
   --  Page_Log.Append_Page.

   function Checksum
     (Root : Log.Header.Log_Root_Type)
      return Rose.Words.Word_32;
   --  The checksum of Root, as if its Checksum field were 0.

   procedure Close_Segment;
   --  Write the open segment's summary, and leave the open entry with no
   --  open segment: the next append takes a new one.

   procedure Commit
     (Id          : in     Rose.Objects.Capability_Identifier);

   procedure Commit_Root
     (Header_Location : Log_Location_Id;
      Success         : out Boolean);
   --  Write the copy of the root that isn't current, naming the open
   --  entry, whose header is at Header_Location, as the last, and freeing
   --  the segments in Pending_Free. If it reaches the medium, it becomes
   --  the current root.

   procedure Create
     (Id          : in     Rose.Objects.Capability_Identifier);

   procedure Discard_After (Keep : Natural);
   --  Drop the open entry's pages after its page Keep, as numbered by
   --  Page_Count, and its map's entries for them.

   function Find_Committed
     (Digest : Rose.Crypto.SHA_256.Digest)
      return Log_Location_Id;
   --  The location of a table page of the last committed entry with
   --  Digest, in a segment that isn't free or being freed, or 0.

   procedure Finish_Tables;
   --  Copy the mapped table pages that are in segments this commit frees,
   --  and append the open entry's table map.
   --  Drop the open entry's pages after its first Keep, and give back
   --  the segments that it no longer uses.

   procedure Discard_Pages
     (Id   : Rose.Objects.Capability_Identifier;
      From : Rose.Words.Word);
   --  Page_Log.Discard_Pages.

   procedure Fail_Append (Problem : Problem_Type);
   --  Fail appends until the checkpoint commits or the memory server
   --  discards its batch.

   procedure Fail_Checkpoint
     (Id : Rose.Objects.Capability_Identifier);
   --  Page_Log.Fail_Checkpoint.

   procedure Fail_Entry (Problem : Problem_Type);
   --  Leave the whole open entry out of the log, because a write to the
   --  disk failed.

   function Find_Tables
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64;
      Owner    : Rose.Words.Word)
      return Natural;
   --  Log_Reader.Find_Tables.

   function First_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64;

   function First_Entry
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64;

   procedure Flush;
   --  Write the buffered pages to the disk.

   function Free_Pages return Log_Location_Id;
   --  How many pages can be appended before the log is full, leaving a
   --  page for the open entry's header.

   procedure Free_Segment
     (Id      : Rose.Objects.Capability_Identifier;
      Segment : Rose.Words.Word);
   --  Page_Log.Free_Segment.

   procedure Get_Space
     (Id            : Rose.Objects.Capability_Identifier;
      Free_Segments : out Rose.Words.Word;
      Open_Segment  : out Rose.Words.Word;
      Segment_Count : out Rose.Words.Word;
      Free_Pages    : out Rose.Words.Word;
      Last_Entry    : out Rose.Words.Word;
      Last_Sequence : out Rose.Words.Word);
   --  Page_Log.Get_Space.

   procedure Get_Transfers
     (Id     : Rose.Objects.Capability_Identifier;
      Reads  : out Rose.Words.Word_64;
      Writes : out Rose.Words.Word_64);
   --  Log_Observer.Get_Transfers.

   function Has_Segment
     (Header  : Log.Header.Entry_Header_Type;
      Segment : Natural)
      return Boolean;
   --  True if Segment is one of Header's segments.

   function Last_Entry
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64;

   procedure List_Entry (Location : Log_Location_Id);
   --  Add the entry at Location to the end of the listed entries,
   --  dropping the oldest if the list is full.

   function Load_Entry (Location : Log_Location_Id) return Boolean;
   --  If Location is a listed entry, put its header in Cached_Header and
   --  return True.

   procedure Load_Log;
   --  At start: read the root, and list the entries from the last one
   --  back to the oldest that can be restored. Reset the log if there is
   --  no valid root.

   function Locate (Index : Positive) return Log_Location_Id;

   function Locate_Physical (Index : Positive) return Log_Location_Id;
   --  The location of the cached entry's page Index, counting only the
   --  pages in its segments.

   function Physical_Count
     (Header : Log.Header.Entry_Header_Type)
      return Natural;
   --  The pages in the segments of the entry with Header.

   procedure Rebuild_Lookup;
   --  The location of page Index of the entry in Cached_Header, or 0.

   function Next_Entry
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64)
      return Rose.Words.Word_64;

   procedure Note_Problem
     (Problem : Problem_Type;
      Page    : Log_Location_Id := 0);
   --  Keep Problem for Commit to report, if it is the first.

   procedure Notify_Mem_Committed;
   --  Tell the memory server that an entry is committed, without
   --  waiting: it cleans the log then, and calls the log server to
   --  do it (#952).

   procedure Notify_Store_Committed;
   --  Tell the store that the entry is committed, and wait for it.

   procedure Open_Entry;
   --  Open the next entry.  An entry is open from one commit to the next
   --  (ADR 0028, section 4), so that the memory server can append pages
   --  between checkpoints. It takes its first segment at its first
   --  append.

   function Open_Index (Location : Log_Location_Id) return Natural;
   --  If Location is a page of the open entry, its index in the entry
   --  from 1, and otherwise 0.

   type Device_Operation is (Read, Write);

   procedure Operate
     (Location   : Log_Location_Id;
      Addr       : System.Address;
      Operation  : Device_Operation;
      Page_Count : Natural;
      Success    : out Boolean);

   function Page_Count
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64)
      return Natural;

   procedure Put_Problem (Problem : Problem_Type);
   --  Write a description of Problem, with no new line.

   procedure Read
     (Location : Log_Location_Id;
      Addr     : System.Address;
      Success  : out Boolean);

   procedure Read_Log_Page
     (Id       : Rose.Objects.Capability_Identifier;
      Log_Page : Rose.Words.Word;
      Page     : out System.Storage_Elements.Storage_Array);
   --  Page_Log.Read_Page.

   procedure Read_Page
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64;
      Index    : Positive;
      Page     : out System.Storage_Elements.Storage_Array);
   --  Log_Reader.Read_Page.

   function Readable (Location : Log_Location_Id) return Boolean;
   --  True if Location is a page of a segment in use: a summary, or a
   --  page that has been written.

   procedure Release_Open_Segments;
   --  Give back every segment that the open entry has taken, as when it
   --  fails: they were never committed.

   procedure Report_Problems;
   --  Report the failure and the other problem, if any, and forget them.

   procedure Report_Space;
   --  After a commit: say once that the log has room again after it was
   --  full, and once when the free pages go below the reserve or back
   --  above it (#1029).

   procedure Reset
     (Id          : in     Rose.Objects.Capability_Identifier);

   function Segment_Location (Segment : Natural) return Log_Location_Id;
   --  The location of Segment's first page, its summary.

   procedure Segment_Of
     (Location : Log_Location_Id;
      Segment  : out Natural;
      Slot     : out Natural);
   --  The segment that Location is in, and its page in that segment; or
   --  Segment 0 and Slot 0 if Location is not in one.

   procedure Start_Segment (Segment : Natural);
   --  Make Segment, taken from the free ones, the open segment, as the
   --  open entry's next segment.

   procedure Sync_Devices;
   --  Return when everything written to the log devices is on the medium,
   --  and not only in a disk's write cache (#505).

   function Take_Segment return Natural;
   --  Take a free segment for the open entry, or return 0 if none is
   --  free.

   function Valid_Root (Root : Log.Header.Log_Root_Type) return Boolean;

   function Newer_Log
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  Log_Reader.Newer_Log.

   procedure Reset_Log
     (Id : in Rose.Objects.Capability_Identifier);
   --  Checkpoints.State.Reset: reset the log, and start it if a newer
   --  log had kept it from starting.

   procedure Start_Log;
   --  Open the first entry, and give the kernel the log's caps.
   --  True if Root is a root of this version whose checksum is right.

   procedure Write
     (Location : Log_Location_Id;
      Addr     : System.Address;
      Success  : out Boolean);

   --------------------
   -- Add_Log_Device --
   --------------------

   procedure Add_Log_Device
     (Id     : Rose.Objects.Capability_Identifier;
      Device : Rose.Capabilities.Capability)
   is
   begin
      if Last_Log_Device < Log_Device_Count'Last then
         Last_Log_Device := Last_Log_Device + 1;

         declare
            Client         : Block_Array_Client;
            Block_Count    : Block_Address_Type;
            Block_Size     : Block_Size_Type;
            First_Location : Log_Location_Id := 0;
            Last_Location  : Log_Location_Id := 0;
            Page_Count     : Log_Location_Id := 0;
            Segment_Count  : Natural;
         begin
            Rose.Interfaces.Storage.Block_Array.Client.Open (Client, Device);
            Rose.Interfaces.Storage.Block_Array.Client.Get_Parameters
              (Item        => Client,
               Block_Count => Block_Count,
               Block_Size  => Block_Size);

            Page_Count := Log_Location_Id (Block_Count)
              * Log_Location_Id (Block_Size) / Log_Page_Size;

            if Last_Log_Device > 1 then
               First_Location :=
                 Log_Devices (Last_Log_Device - 1).Last_Location + 1;
            end if;

            Last_Location := First_Location + Page_Count - 1;

            Segment_Count :=
              Natural'Min
                (Natural (Page_Count) / Segment_Pages,
                 Log.Header.Max_Segments - Total_Segments);

            Log_Devices (Last_Log_Device) :=
              Log_Device_Record'
                (Block_Count    => Block_Count,
                 Block_Size     => Block_Size,
                 Multiplier     =>
                   Natural'Max (1, 4096 / Natural (Block_Size)),
                 Client         => Client,
                 First_Location => First_Location,
                 Last_Location  => Last_Location,
                 First_Segment  => Total_Segments,
                 Segment_Count  => Segment_Count);

            --  A device added after the log has started brings free
            --  segments, unless the root already counted them.

            for Segment in Total_Segments
              .. Total_Segments + Segment_Count - 1
            loop
               if Active
                 and then Segment
                   >= Natural (Roots (Current_Root).Segment_Count)
               then
                  Free_Map (Segment) := True;
                  Free_Count := Free_Count + 1;
               end if;
            end loop;

            Total_Segments := Total_Segments + Segment_Count;

            Rose.Console_IO.Put ("log: added device ");
            Rose.Console_IO.Put (Natural (Last_Log_Device));
            Rose.Console_IO.Put (": block size ");
            Rose.Console_IO.Put (Natural (Block_Size));
            Rose.Console_IO.Put ("/");
            Rose.Console_IO.Put (Log_Devices (Last_Log_Device).Multiplier);
            Rose.Console_IO.Put ("; count ");
            Rose.Console_IO.Put (Natural (Block_Count));
            Rose.Console_IO.Put ("; range ");
            Rose.Console_IO.Put (Natural (First_Location));
            Rose.Console_IO.Put ("..");
            Rose.Console_IO.Put (Natural (Last_Location));
            Rose.Console_IO.Put ("; ");
            Rose.Console_IO.Put (Segment_Count);
            Rose.Console_IO.Put (" segments");
            Rose.Console_IO.New_Line;

         end;

         if Last_Log_Device = 1 then

            Load_Log;
            if Newer then
               Rose.Console_IO.Put_Line
                 ("log: the log on this device was written by a later "
                  & "release; it is left as it is");
            else
               if not Active then
                  Rose.Console_IO.Put_Line ("log: creating new log");
                  Reset (Id);
               end if;
               Start_Log;
            end if;

         end if;

         Rose.Console_IO.Put_Line ("log: ready");

      end if;
   end Add_Log_Device;

   ------------
   -- Append --
   ------------

   procedure Append
     (Id   : Rose.Objects.Capability_Identifier;
      Data : System.Storage_Elements.Storage_Array)
   is
      pragma Unreferenced (Id);
   begin
      --  A failed entry has said so already, and is left out when the
      --  checkpoint commits.
      if Append_Table (Data, Rose.Checkpoints.Tables_Of_Kernel) = 0 then
         null;
      end if;
   end Append;

   ------------------
   -- Append_Batch --
   ------------------

   procedure Append_Batch
     (Id    : Rose.Objects.Capability_Identifier;
      Pages : System.Storage_Elements.Storage_Array;
      First : out Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      use System.Storage_Elements;
      Count : constant Storage_Count := Pages'Length / Log_Page_Size;
      Start : constant Natural := Natural (Open_Header.Page_Count);
      --  Where the batch is dropped back to if an append fails.
      Location : Log_Location_Id;
   begin
      First := 0;

      --  A checkpoint being written owns the end of the entry, and the
      --  memory server's batch waits for the next one. That is not a
      --  problem to report.

      if not Writing or else Checkpoint_Started then
         return;
      end if;

      if Count < 2 or else Count - 1 > Usable_Pages
        or else Pages'Length mod Log_Page_Size /= 0
      then
         Note_Problem (Bad_Page_Size);
         return;
      end if;

      --  A batch never spans two segments, so that its pages are at
      --  consecutive locations. Its first page lists the others, and
      --  gives their tags: it isn't written (ADR 0064, section 2).

      if Open_Segment /= 0
        and then Usable_Pages - Open_Slot < Natural (Count - 1)
      then
         Close_Segment;
      end if;

      declare
         Batch_Header : constant Rose.Checkpoints.Header_Page
           with Import, Address => Pages'Address;
      begin
         for Index in 1 .. Count - 1 loop
            declare
               Tag : Rose.Checkpoints.Log_Tag :=
                       (Kind  => Rose.Checkpoints.Tag_Process_Page,
                        Owner => 0,
                        Item  => 0);
            begin
               if Rose.Words.Word_32 (Index) <= Batch_Header.Count then
                  declare
                     Reference : Rose.Checkpoints.Page_Reference renames
                                   Batch_Header.Pages
                                     (Rose.Words.Word_32 (Index));
                  begin
                     Tag :=
                       (Kind  => Rose.Checkpoints.Tag_Process_Page,
                        Owner => Rose.Words.Word_32 (Reference.Process),
                        Item  => Rose.Words.Word_64 (Reference.Page));
                  end;
               end if;

               Location :=
                 Append_Data
                   (Pages (Pages'First + Index * Log_Page_Size
                           .. Pages'First + (Index + 1) * Log_Page_Size - 1),
                    Tag);
            end;

            if Location = 0 then

               --  As Discard_Pages does: the batch is dropped, and its
               --  failure fails nothing else, unless a write to the disk
               --  failed, which fails the entry.

               if Writing and then not Entry_Failed then
                  Discard_After (Start);
               end if;
               if Append_Failed and then not Entry_Failed then
                  Note_Problem (Failure);
                  Failure := No_Problem;
                  Append_Failed := False;
               end if;
               First := 0;
               return;
            end if;

            if Index = 1 then
               First := Rose.Words.Word (Location);
            end if;
         end loop;
      end;
   end Append_Batch;

   -----------------
   -- Append_Data --
   -----------------

   function Append_Data
     (Data    : System.Storage_Elements.Storage_Array;
      Tag     : Rose.Checkpoints.Log_Tag;
      Counted : Boolean := True)
      return Log_Location_Id
   is
      Location : Log_Location_Id;
   begin
      if not Writing then
         Note_Problem (No_Open_Entry);
         return 0;
      end if;

      if Entry_Failed or else Append_Failed then
         return 0;
      end if;

      if Data'Length /= Log_Page_Size then
         Fail_Append (Bad_Page_Size);
         return 0;
      end if;

      --  The entry's header needs a page when it commits: the last page
      --  of the open segment, if no segment is free, is kept for it.

      if Open_Segment /= 0
        and then Open_Slot = Usable_Pages - 1
        and then Free_Count = 0
      then
         Fail_Append (Log_Full);
         return 0;
      end if;

      if Open_Segment = 0 or else Open_Slot = Usable_Pages then
         if Open_Segment /= 0 then
            Close_Segment;
            if Entry_Failed then
               return 0;
            end if;
         end if;

         declare
            Segment : constant Natural := Take_Segment;
         begin
            if Segment = 0 then
               Fail_Append (Log_Full);
               return 0;
            end if;

            if Natural (Open_Header.Segment_Count)
              = Log.Header.Max_Entry_Segments
            then
               Free_Map (Segment) := True;
               Free_Count := Free_Count + 1;
               Fail_Append (Entry_Too_Long);
               return 0;
            end if;

            Start_Segment (Segment);
         end;
      end if;

      Open_Slot := Open_Slot + 1;
      Location := Segment_Location (Open_Segment)
        + Log_Location_Id (Open_Slot);
      Open_Summary.Tags (Rose.Words.Word_32 (Open_Slot)) := Tag;
      Open_Header.Segments (Natural (Open_Header.Segment_Count)) :=
        Make_Entry (Open_Segment, Open_Slot);
      if Counted then
         Open_Header.Page_Count := Open_Header.Page_Count + 1;
      end if;

      --  The buffer is written to the disk in one go, so its pages have
      --  to be next to each other in one segment.

      if Page_Buffer_Last = Log_Page_Buffer_Count
        or else (Page_Buffer_Last > 0
                 and then Location
                   /= Page_Buffer_Loc + Log_Location_Id (Page_Buffer_Last))
      then
         Flush;
         if Entry_Failed then
            return 0;
         end if;
      end if;

      if Page_Buffer_Last = 0 then
         Page_Buffer_Loc := Location;
      end if;

      Page_Buffer_Last := Page_Buffer_Last + 1;
      Page_Buffer (Page_Buffer_Last) := Data;

      return Location;
   end Append_Data;

   -----------------
   -- Append_Page --
   -----------------

   function Append_Page
     (Id    : Rose.Objects.Capability_Identifier;
      Page  : System.Storage_Elements.Storage_Array;
      Kind  : Rose.Words.Word;
      Owner : Rose.Words.Word;
      Thing : Rose.Words.Word_64)
      return Rose.Words.Word
   is
      pragma Unreferenced (Id);
      use type Rose.Checkpoints.Log_Tag_Kind;
   begin
      --  A log page fits in a word: a partition of 2 ** 32 pages would be
      --  16 TiB.

      if Rose.Checkpoints.Log_Tag_Kind (Kind) = Rose.Checkpoints.Tag_Tables
        and then Rose.Words.Word_32 (Owner) = Rose.Checkpoints.Tables_Of_Mem
      then
         return Rose.Words.Word
           (Append_Table (Page, Rose.Checkpoints.Tables_Of_Mem));
      end if;

      return Rose.Words.Word
        (Append_Data
           (Page,
            (Kind  => Rose.Checkpoints.Log_Tag_Kind (Kind),
             Owner => Rose.Words.Word_32 (Owner),
             Item  => Thing)));
   end Append_Page;

   ------------------
   -- Append_Table --
   ------------------

   function Append_Table
     (Data  : System.Storage_Elements.Storage_Array;
      Owner : Rose.Words.Word_32)
      return Log_Location_Id
   is
      Tag      : constant Rose.Checkpoints.Log_Tag :=
                   (Kind  => Rose.Checkpoints.Tag_Tables,
                    Owner => Owner,
                    Item  => Open_Header.Sequence);
      Index    : constant Natural := Natural (Open_Header.Page_Count) + 1;
      Location : Log_Location_Id := 0;
   begin
      if not Writing or else Entry_Failed or else Append_Failed
        or else Data'Length /= Log_Page_Size
      then
         return Append_Data (Data, Tag);
      end if;

      declare
         Digest : constant Rose.Crypto.SHA_256.Digest :=
                    Rose.Crypto.SHA_256.Hash (Data);
      begin
         if Open_Mapped < Rose.Checkpoints.Max_Mapped_Pages then
            Location := Find_Committed (Digest);
         end if;

         if Location /= 0 then
            Open_Mapped := Open_Mapped + 1;
            Open_Map (Open_Mapped) :=
              (Index    => Rose.Words.Word_32 (Index)
                 + Owner * 2 ** Rose.Checkpoints.Map_Index_Bits,
               Location => Rose.Words.Word_32 (Location));
            Open_Header.Page_Count := Open_Header.Page_Count + 1;
         else
            Location := Append_Data (Data, Tag);
            if Location = 0 then
               return 0;
            end if;
         end if;

         if Open_Hash_Count < Max_Hashed then
            Open_Hash_Count := Open_Hash_Count + 1;
            Open_Hashes (Open_Hash_Count) :=
              (Digest => Digest, Location => Location, Index => Index);
         end if;
      end;

      return Location;
   end Append_Table;

   --------------
   -- Checksum --
   --------------

   function Checksum
     (Root : Log.Header.Log_Root_Type)
      return Rose.Words.Word_32
   is
      Count : constant := Log_Page_Size / 4;
      type Word_Array is array (1 .. Count) of Rose.Words.Word_32;
      Words : constant Word_Array
        with Import, Address => Root'Address;
      Checksum_Word : constant := 16;
      --  Checksum is the 16th word: after 60 bytes of other fields.
      Hash : Rose.Words.Word_32 := 16#811C_9DC5#;
   begin
      --  FNV-1a over the page's words, which needs no 64-bit division.
      for Index in Words'Range loop
         Hash := (Hash xor (if Index = Checksum_Word then 0
                            else Words (Index)))
           * 16#0100_0193#;
      end loop;
      return Hash;
   end Checksum;

   -------------------
   -- Close_Segment --
   -------------------

   procedure Close_Segment is
      Success : Boolean;
   begin
      if Open_Segment = 0 then
         return;
      end if;

      Flush;
      if not Entry_Failed then
         Write (Segment_Location (Open_Segment), Open_Summary'Address,
                Success);
         if not Success then
            Fail_Entry (Cannot_Write_Pages);
         end if;
      end if;

      Open_Segment := 0;
      Open_Slot := 0;
   end Close_Segment;

   ------------
   -- Commit --
   ------------

   procedure Commit
     (Id          : in     Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
      Freed : constant Boolean := Pending_Count > 0;
   begin

      if not Writing then
         Rose.Console_IO.Put_Line ("log: commit: not writing");
         return;
      end if;

      if Checkpoint_Started
        and then not Entry_Failed
        and then not Append_Failed
      then
         Finish_Tables;
      end if;

      --  A checkpoint that failed loses only its own pages.  The pages
      --  appended before it started may hold the only copy of pages that
      --  the memory server has paged out, so the entry is rolled back to
      --  where the checkpoint started, and stays open for the next
      --  checkpoint to commit (ADR 0028, section 11).  A write to the
      --  disk that failed still fails the whole entry.

      if Append_Failed and then not Entry_Failed then
         if not Checkpoint_Started then
            Fail_Entry (No_Checkpoint_Started);
         else
            declare
               Repeated : constant Boolean :=
                            Failure = Log_Full and then Full_Reported;
               --  A full log is said once, not at each checkpoint that
               --  it fails (#1029).
            begin
               Discard_After (Checkpoint_Mark);
               Append_Failed := False;
               Checkpoint_Started := False;
               Checkpoint_Mark := 0;
               Pending_Free := (others => False);
               Pending_Count := 0;
               Report_Problems;
               if not Repeated then
                  Rose.Console_IO.Put
                    ("log: checkpoint not committed; the open entry keeps ");
                  Rose.Console_IO.Put (Natural (Open_Header.Page_Count));
                  Rose.Console_IO.Put_Line (" pages");
               end if;
            end;
            return;
         end if;
      end if;

      --  The entry's header goes in the page after its last, in a new
      --  segment if the open one is full. Append_Data always leaves room
      --  for it.

      if not Entry_Failed
        and then (Open_Segment = 0 or else Open_Slot = Usable_Pages)
      then
         Close_Segment;
         if not Entry_Failed then
            declare
               Segment : constant Natural := Take_Segment;
            begin
               if Segment = 0
                 or else Natural (Open_Header.Segment_Count)
                   = Log.Header.Max_Entry_Segments
               then
                  if Segment /= 0 then
                     Free_Map (Segment) := True;
                     Free_Count := Free_Count + 1;
                  end if;
                  Fail_Entry (Log_Full);
               else
                  Start_Segment (Segment);
               end if;
            end;
         end if;
      end if;

      --  The entry's pages, its last summary and its header go to the
      --  disk before the root that names it, so that the root only ever
      --  names an entry that is all there. A disk can report a write
      --  complete while it is still in its write cache, and write the
      --  cache in any order, so they are flushed to the medium first,
      --  and the root is too, before the entry counts as committed
      --  (#505).

      if not Entry_Failed then
         declare
            Header_Slot     : constant Natural := Open_Slot + 1;
            Header_Location : constant Log_Location_Id :=
                                Segment_Location (Open_Segment)
                                + Log_Location_Id (Header_Slot);
            Success         : Boolean;
         begin
            Open_Summary.Tags (Rose.Words.Word_32 (Header_Slot)) :=
              (Kind  => Rose.Checkpoints.Tag_Entry_Header,
               Owner => 0,
               Item  => Open_Header.Sequence);

            Open_Header.Start_Sequence :=
              (if Freed then Open_Header.Sequence
               else Roots (Current_Root).Oldest_Sequence);

            Flush;
            if not Entry_Failed then
               Write (Segment_Location (Open_Segment),
                      Open_Summary'Address, Success);
               if Success then
                  Write (Header_Location, Open_Header'Address, Success);
               end if;
               if Success then
                  Sync_Devices;
                  Commit_Root (Header_Location, Success);
               end if;
               if not Success then
                  Fail_Entry (Cannot_Write_Header);
               end if;
            end if;

            if not Entry_Failed then
               Last_Header := Open_Header;

               --  The next checkpoint's tables are compared with this
               --  entry's.

               for Index in 1 .. Open_Hash_Count loop
                  Committed_Hashes (Index) := Open_Hashes (Index);
               end loop;
               Committed_Count := Open_Hash_Count;
               Rebuild_Lookup;
               if Freed then
                  Listed := 0;
               end if;
               List_Entry (Header_Location);
               Cached_Location := 0;
            end if;
         end;
      end if;

      if Entry_Failed then
         Release_Open_Segments;
      end if;

      Pending_Free := (others => False);
      Pending_Count := 0;

      Report_Problems;

      if Entry_Failed then
         Rose.Console_IO.Put_Line ("log: checkpoint not committed");
      else
         Report_Space;
      end if;

      Page_Buffer_Last := 0;
      Writing := False;
      Checkpoint_Started := False;

      --  The store holds the space it freed before the checkpoint until
      --  the entry is committed (ADR 0038, section 6).  It is told here,
      --  and this waits for it, so that it hears of the commit before
      --  the next entry is created.

      if not Entry_Failed then
         Notify_Store_Committed;
      end if;

      --  The next entry opens now, not when the next checkpoint starts,
      --  so that the memory server can append to it in between.

      Open_Entry;

      --  The memory server is told after the entry opens: it may call
      --  back at once to append the pages it copies forward. It is
      --  sent without waiting, since the memory server may be waiting
      --  on the log server itself.

      if not Entry_Failed then
         Notify_Mem_Committed;
      end if;

   end Commit;

   -----------------
   -- Commit_Root --
   -----------------

   procedure Commit_Root
     (Header_Location : Log_Location_Id;
      Success         : out Boolean)
   is
      Next : constant Root_Index := 1 - Current_Root;
      Root : Log.Header.Log_Root_Type renames Roots (Next);
      Old  : Log.Header.Log_Root_Type renames Roots (Current_Root);
   begin
      Root.Magic := Log.Header.Root_Magic;
      Root.Version := Log_Version;
      Root.Copy := Rose.Words.Word_32 (Next);
      Root.Generation := Old.Generation;
      Root.Sequence := Old.Sequence + 1;
      Root.Last_Entry := Header_Location;
      Root.Last_Sequence := Open_Header.Sequence;
      Root.Oldest_Sequence := Open_Header.Start_Sequence;
      Root.Segment_Count := Rose.Words.Word_32 (Total_Segments);

      --  The open entry's segments were taken from Free_Map, so it is
      --  the new root's map once the segments to be freed are added.

      Root.Free := Free_Map;
      for Segment in 1 .. Total_Segments - 1 loop
         if Pending_Free (Segment) then
            Root.Free (Segment) := True;
         end if;
      end loop;

      Root.Checksum := Checksum (Root);

      Write (Log_Location_Id (Next), Root'Address, Success);
      if not Success then
         return;
      end if;

      Sync_Devices;
      Current_Root := Next;

      --  The segments are free once the root that frees them is on the
      --  medium.

      for Segment in 1 .. Total_Segments - 1 loop
         if Pending_Free (Segment) then
            Free_Map (Segment) := True;
            Free_Count := Free_Count + 1;
         end if;
      end loop;
   end Commit_Root;

   ------------
   -- Create --
   ------------

   procedure Create
     (Id : in Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
   begin

      if not Active then
         Rose.Console_IO.Put_Line ("log: create: not active");
         return;
      end if;

      --  The kernel calls this when a checkpoint starts. The entry that
      --  the checkpoint completes has been open since the last commit
      --  (ADR 0028, section 4), and may already hold pages.

      if not Writing then
         Open_Entry;
      end if;

      --  If the checkpoint fails, Commit rolls the entry back to here.
      --  A batch from the memory server is appended in one call, and
      --  dropped if it fails (Append_Batch, #974), so a failed append
      --  here is one that it never discarded, and this checkpoint fails
      --  too.

      Checkpoint_Started := True;
      Checkpoint_Mark := Natural (Open_Header.Page_Count);

      if Append_Failed then
         Note_Problem (Unreported_Failed_Append);
      end if;

   end Create;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is

      function Get_Cap (Index : Positive) return Rose.Capabilities.Capability
      is (Rose.System_Calls.Client.Get_Capability
          (Get_Cap_From_Set, (1 => Rose.Words.Word (Index))));

   begin

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      Rose.System_Calls.Use_Buffer
        (Buffer_Address => Invoke_Buffer'Address,
         Buffer_Size    => Invoke_Buffer'Length);

      Console_Cap := Get_Cap (1);
      Start_Log_Cap := Get_Cap (2);
      Store_Committed_Cap := Get_Cap (3);
      Mem_Committed_Cap := Get_Cap (4);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Rose.Console_IO.Open (Console_Cap);

      Rose.Console_IO.Put_Line ("log: starting");

      Rose.Interfaces.Checkpoints.Kernel_Log.Server.Create_Server
        (Server_Context => Log_Server,
         Create         => Create'Access,
         Append         => Append'Access,
         Commit         => Commit'Access,
         Add_Log_Device => Add_Log_Device'Access,
         Instanced      => False);

      Rose.Interfaces.Checkpoints.State.Server.Attach_Interface
        (Server_Context => Log_Server,
         Reset          => Reset_Log'Access);

      Rose.Interfaces.Checkpoints.Log_Reader.Server.Attach_Interface
        (Server_Context => Log_Server,
         First_Entry    => First_Entry'Access,
         Last_Entry     => Last_Entry'Access,
         First_Checkpoint => First_Checkpoint'Access,
         Next_Entry     => Next_Entry'Access,
         Page_Count     => Page_Count'Access,
         Find_Tables    => Find_Tables'Access,
         Read_Page      => Read_Page'Access,
         Newer_Log      => Newer_Log'Access);

      Rose.Interfaces.Checkpoints.Page_Log.Server.Attach_Interface
        (Server_Context  => Log_Server,
         Append_Page     => Append_Page'Access,
         Append_Batch    => Append_Batch'Access,
         Read_Page       => Read_Log_Page'Access,
         Fail_Checkpoint => Fail_Checkpoint'Access,
         Discard_Pages   => Discard_Pages'Access,
         Free_Segment    => Free_Segment'Access,
         Get_Space       => Get_Space'Access);

      --  Attached last, so that the endpoints of the interfaces above
      --  are where they were. Only init has it, for the observe server
      --  (ADR 0054, #1930).

      Rose.Interfaces.Checkpoints.Log_Observer.Server.Attach_Interface
        (Server_Context => Log_Server,
         Get_Transfers  => Get_Transfers'Access);

      for Page of Page_Buffer loop
         for Element of Page loop
            Element := 0;
         end loop;
      end loop;

   end Create_Server;

   -------------------
   -- Discard_After --
   -------------------

   procedure Discard_After (Keep : Natural) is
      Mapped        : Natural := 0;
      Physical_Keep : Natural;
      Segment_Index : Natural := 0;
      Before        : Natural := 0;
      --  How many of the pages up to Keep the map names, and so how many
      --  of them are in the entry's segments; the segment of the open
      --  entry that holds the last of those, and how many of the entry's
      --  pages in its segments come before that segment.
   begin
      for Item of Open_Map (1 .. Open_Mapped) loop
         exit when Index_Of (Item) > Keep;
         Mapped := Mapped + 1;
      end loop;
      Physical_Keep := Keep - Mapped;

      if Keep >= Natural (Open_Header.Page_Count)
        and then Physical_Keep >= Physical_Count (Open_Header)
      then
         return;
      end if;

      Open_Mapped := Mapped;
      while Open_Hash_Count > 0
        and then Open_Hashes (Open_Hash_Count).Index > Keep
      loop
         Open_Hash_Count := Open_Hash_Count - 1;
      end loop;
      Open_Header.Map_Count := 0;

      if Physical_Keep > 0 then
         for Index in 1 .. Natural (Open_Header.Segment_Count) loop
            declare
               Count : constant Natural :=
                         Count_Of_Entry (Open_Header.Segments (Index));
            begin
               if Physical_Keep <= Before + Count then
                  Segment_Index := Index;
                  exit;
               end if;
               Before := Before + Count;
            end;
         end loop;
      end if;

      --  The segments after it were taken since the last commit, so
      --  nothing on the medium names them: they are free again at once.

      for Index in Segment_Index + 1
        .. Natural (Open_Header.Segment_Count)
      loop
         declare
            Segment : constant Natural :=
                        Segment_Of_Entry (Open_Header.Segments (Index));
         begin
            Free_Map (Segment) := True;
            Free_Count := Free_Count + 1;
            Open_Header.Segments (Index) := 0;
         end;
      end loop;

      Open_Header.Segment_Count := Rose.Words.Word_32 (Segment_Index);
      Open_Header.Page_Count := Rose.Words.Word_64 (Keep);

      if Segment_Index = 0 then
         Open_Segment := 0;
         Open_Slot := 0;
         Page_Buffer_Last := 0;
         return;
      end if;

      declare
         Segment : constant Natural :=
                     Segment_Of_Entry (Open_Header.Segments (Segment_Index));
         Count   : constant Natural := Physical_Keep - Before;
         Success : Boolean;
      begin
         --  A segment that was closed has its summary on the disk, and
         --  becomes the open segment again.

         if Segment /= Open_Segment then
            Page_Buffer_Last := 0;
            Read (Segment_Location (Segment), Open_Summary'Address,
                  Success);
            if not Success then
               Fail_Entry (Cannot_Write_Pages);
            end if;
            Open_Segment := Segment;
         end if;

         Open_Slot := Count;
         Open_Header.Segments (Segment_Index) := Make_Entry (Segment, Count);
         for Slot in Count + 1 .. Usable_Pages loop
            Open_Summary.Tags (Rose.Words.Word_32 (Slot)) :=
              (Kind => Rose.Checkpoints.Tag_Unused, Owner => 0, Item => 0);
         end loop;

         --  The buffer holds pages of the open segment only. Pages after
         --  Keep that were written already stay on the disk until later
         --  pages overwrite them: nothing reads them, since the summary
         --  and the entry's header are written later, and name its end.

         if Page_Buffer_Last > 0 then
            declare
               Last : constant Log_Location_Id :=
                        Segment_Location (Segment)
                        + Log_Location_Id (Count);
            begin
               if Page_Buffer_Loc > Last then
                  Page_Buffer_Last := 0;
               elsif Page_Buffer_Loc + Log_Location_Id (Page_Buffer_Last)
                 > Last + 1
               then
                  Page_Buffer_Last :=
                    Page_Buffer_Count (Last - Page_Buffer_Loc + 1);
               end if;
            end;
         end if;
      end;
   end Discard_After;

   -------------------
   -- Discard_Pages --
   -------------------

   procedure Discard_Pages
     (Id   : Rose.Objects.Capability_Identifier;
      From : Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      Location : constant Log_Location_Id := Log_Location_Id (From);
   begin
      if not Writing then
         Note_Problem (No_Open_Entry);
         return;
      end if;

      --  During a checkpoint, a failed append fails the checkpoint, and
      --  only Commit rolls it back.

      if Checkpoint_Started then
         Note_Problem (Discard_During_Checkpoint);
         return;
      end if;

      if Location /= 0 then
         declare
            Index : constant Natural := Open_Index (Location);
         begin
            if Index = 0 then
               Note_Problem (Bad_Discard, Location);
               return;
            end if;

            if not Entry_Failed then
               Discard_After (Index - 1);
            end if;
         end;
      end if;

      --  After a failed write to the disk, the entry stays failed.
      --  Otherwise the batch's failure no longer fails anything, but is
      --  still worth reporting.

      if Append_Failed and then not Entry_Failed then
         Note_Problem (Failure);
         Failure := No_Problem;
      end if;

      Append_Failed := False;
   end Discard_Pages;

   -----------------
   -- Fail_Append --
   -----------------

   procedure Fail_Append (Problem : Problem_Type) is
   begin
      if not Append_Failed then
         Append_Failed := True;
         if Failure = No_Problem then
            Failure := Problem;
         end if;
      end if;
   end Fail_Append;

   ---------------------
   -- Fail_Checkpoint --
   ---------------------

   procedure Fail_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
   begin
      if Writing and then Checkpoint_Started then
         Fail_Append (Failed_By_Memory_Server);
      else
         Note_Problem (No_Checkpoint_To_Fail);
      end if;
   end Fail_Checkpoint;

   ----------------
   -- Fail_Entry --
   ----------------

   procedure Fail_Entry (Problem : Problem_Type) is
   begin
      if not Entry_Failed then
         Entry_Failed := True;
         Failure := Problem;
      end if;
   end Fail_Entry;

   -----------------
   -- Find_Tables --
   -----------------

   function Find_Committed
     (Digest : Rose.Crypto.SHA_256.Digest)
      return Log_Location_Id
   is
      use type System.Storage_Elements.Storage_Array;
      Slot : Natural := Slot_Of (Digest);
   begin
      while Lookup (Slot) /= 0 loop
         declare
            Page          : Hashed_Page renames
                              Committed_Hashes (Lookup (Slot));
            Segment, Item : Natural;
         begin
            if Page.Digest = Digest then
               Segment_Of (Page.Location, Segment, Item);
               if Segment /= 0
                 and then not Free_Map (Segment)
                 and then not Pending_Free (Segment)
               then
                  return Page.Location;
               end if;
            end if;
         end;
         Slot := (Slot + 1) mod Lookup_Size;
      end loop;
      return 0;
   end Find_Committed;

   -----------------
   -- Find_Tables --
   -----------------

   function Find_Tables
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64;
      Owner    : Rose.Words.Word)
      return Natural
   is
      pragma Unreferenced (Id);
      use type Rose.Checkpoints.Log_Tag_Kind;
      Before     : Natural := 0;
      Data_Pages : Natural;
      Mapped     : Natural := 0;
      Success    : Boolean;

      function Found (Physical : Positive) return Natural;
      --  The entry's index of its page Physical in its segments, or
      --  Mapped if that comes first.

      -----------
      -- Found --
      -----------

      function Found (Physical : Positive) return Natural is
         Index : Natural := Physical;
      begin
         for Item of Cached_Map (1 .. Cached_Mapped) loop
            exit when Index_Of (Item) > Index;
            Index := Index + 1;
         end loop;
         return (if Mapped /= 0 and then Mapped < Index
                 then Mapped else Index);
      end Found;

   begin
      if not Load_Entry (Log_Location_Id (Location)) then
         return 0;
      end if;

      --  The first page the map names for Owner, then the first in the
      --  entry's segments, before the copies and the map that end them.

      for Item of Cached_Map (1 .. Cached_Mapped) loop
         if Owner_Of (Item) = Rose.Words.Word_32 (Owner) then
            Mapped := Index_Of (Item);
            exit;
         end if;
      end loop;

      Data_Pages := Natural (Cached_Header.Page_Count) - Cached_Mapped;

      for Index in 1 .. Natural (Cached_Header.Segment_Count) loop
         exit when Index > Log.Header.Max_Entry_Segments
           or else Before >= Data_Pages;
         declare
            Value : constant Rose.Words.Word_32 :=
                      Cached_Header.Segments (Index);
            Count : constant Natural := Count_Of_Entry (Value);
         begin
            Read (Segment_Location (Segment_Of_Entry (Value)),
                  Reader_Summary'Address, Success);
            if not Success
              or else Reader_Summary.Magic /= Rose.Checkpoints.Summary_Magic
              or else Reader_Summary.Sequence /= Cached_Header.Sequence
            then
               return 0;
            end if;

            for Slot in 1 .. Natural'Min (Count, Data_Pages - Before) loop
               declare
                  Tag : Rose.Checkpoints.Log_Tag renames
                          Reader_Summary.Tags (Rose.Words.Word_32 (Slot));
               begin
                  if Tag.Kind = Rose.Checkpoints.Tag_Tables
                    and then Tag.Owner = Rose.Words.Word_32 (Owner)
                  then
                     return Found (Before + Slot);
                  end if;
               end;
            end loop;

            Before := Before + Count;
         end;
      end loop;

      return Mapped;
   end Find_Tables;

   -------------------
   -- Finish_Tables --
   -------------------

   procedure Finish_Tables is
      Per_Page : constant := Rose.Checkpoints.Map_Entries_Per_Page;
      Map_Data : System.Storage_Elements.Storage_Array (1 .. Log_Page_Size)
        with Import, Address => Map_Page'Address;
      Success  : Boolean;
   begin
      --  A mapped page in a segment that this commit frees is copied to
      --  the end of the entry, so that the entry doesn't name a page in a
      --  free segment (ADR 0064, section 10).

      for Item of Open_Map (1 .. Open_Mapped) loop
         declare
            Location      : constant Log_Location_Id :=
                              Log_Location_Id (Item.Location);
            Segment, Slot : Natural;
            Copy          : Log_Location_Id;
         begin
            Segment_Of (Location, Segment, Slot);
            if Segment /= 0 and then Pending_Free (Segment) then
               Read (Location, Copy_Buffer'Address, Success);
               if not Success then
                  Fail_Append (Cannot_Copy_Table);
                  return;
               end if;

               Copy := Append_Data
                 (Copy_Buffer,
                  (Kind  => Rose.Checkpoints.Tag_Tables,
                   Owner => Owner_Of (Item),
                   Item  => Open_Header.Sequence),
                  Counted => False);
               if Copy = 0 then
                  return;
               end if;

               for Hashed of Open_Hashes (1 .. Open_Hash_Count) loop
                  if Hashed.Index = Index_Of (Item) then
                     Hashed.Location := Copy;
                  end if;
               end loop;
               Item.Location := Rose.Words.Word_32 (Copy);
            end if;
         end;
      end loop;

      --  The map goes last, after the copies.

      Open_Header.Map_Count := 0;
      if Open_Mapped = 0 then
         return;
      end if;

      for Page in 0 .. (Open_Mapped - 1) / Per_Page loop
         declare
            From  : constant Positive := Page * Per_Page + 1;
            Count : constant Positive :=
                      Natural'Min (Per_Page, Open_Mapped - From + 1);
         begin
            Map_Page.Magic := Rose.Checkpoints.Table_Map_Magic;
            Map_Page.Sequence := Open_Header.Sequence;
            Map_Page.Count := Rose.Words.Word_32 (Count);
            Map_Page.Reserved := 0;
            for Index in 1 .. Per_Page loop
               Map_Page.Entries (Index) :=
                 (if Index <= Count then Open_Map (From + Index - 1)
                  else (Index => 0, Location => 0));
            end loop;

            if Append_Data
              (Map_Data,
               (Kind  => Rose.Checkpoints.Tag_Tables,
                Owner => Rose.Checkpoints.Tables_Of_Map,
                Item  => Open_Header.Sequence),
               Counted => False) = 0
            then
               return;
            end if;
         end;
      end loop;

      Open_Header.Map_Count := Rose.Words.Word_32 (Open_Mapped);
   end Finish_Tables;

   ----------------------
   -- First_Checkpoint --
   ----------------------

   function First_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64
   is
   begin
      --  Every listed entry can be restored: the list starts at the
      --  root's Oldest_Sequence.
      return First_Entry (Id);
   end First_Checkpoint;

   -----------------
   -- First_Entry --
   -----------------

   function First_Entry
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Id);
   begin
      return (if Listed = 0 then 0 else Rose.Words.Word_64 (Entry_List (1)));
   end First_Entry;

   -----------
   -- Flush --
   -----------

   procedure Flush is
   begin
      if Page_Buffer_Last > 0 then
         declare
            Success : Boolean;
         begin
            Operate
              (Location   => Page_Buffer_Loc,
               Addr       => Page_Buffer'Address,
               Operation  => Write,
               Page_Count => Natural (Page_Buffer_Last),
               Success    => Success);
            Page_Buffer_Last := 0;
            if not Success then
               Fail_Entry (Cannot_Write_Pages);
            end if;
         end;
      end if;
   end Flush;

   ----------------
   -- Free_Pages --
   ----------------

   function Free_Pages return Log_Location_Id is
      Pages : constant Natural :=
                Free_Count * Usable_Pages
                + (if Open_Segment = 0 then 0
                   else Usable_Pages - Open_Slot);
   begin
      if Last_Log_Device = 0 or else Pages = 0 then
         return 0;
      end if;

      --  A page for the open entry's header.
      return Log_Location_Id (Pages - 1);
   end Free_Pages;

   ------------------
   -- Free_Segment --
   ------------------

   procedure Free_Segment
     (Id      : Rose.Objects.Capability_Identifier;
      Segment : Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      S : constant Natural := Natural (Segment);
   begin
      if S = 0 or else S >= Total_Segments
        or else Free_Map (S)
        or else Has_Segment (Open_Header, S)
        or else (Roots (Current_Root).Last_Entry /= 0
                 and then Has_Segment (Last_Header, S))
      then
         Note_Problem (Bad_Free, Log_Location_Id (Segment));
      elsif not Pending_Free (S) then
         Pending_Free (S) := True;
         Pending_Count := Pending_Count + 1;
      end if;
   end Free_Segment;

   ---------------
   -- Get_Space --
   ---------------

   procedure Get_Space
     (Id            : Rose.Objects.Capability_Identifier;
      Free_Segments : out Rose.Words.Word;
      Open_Segment  : out Rose.Words.Word;
      Segment_Count : out Rose.Words.Word;
      Free_Pages    : out Rose.Words.Word;
      Last_Entry    : out Rose.Words.Word;
      Last_Sequence : out Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      Root : Log.Header.Log_Root_Type renames Roots (Current_Root);
   begin
      Free_Segments := Rose.Words.Word (Free_Count);
      Open_Segment := Rose.Words.Word (Server.Open_Segment);
      Segment_Count := Rose.Words.Word (Total_Segments);
      Free_Pages := Rose.Words.Word (Server.Free_Pages);
      Last_Entry := Rose.Words.Word (Root.Last_Entry);
      Last_Sequence := Rose.Words.Word (Root.Last_Sequence);
   end Get_Space;

   -------------------
   -- Get_Transfers --
   -------------------

   procedure Get_Transfers
     (Id     : Rose.Objects.Capability_Identifier;
      Reads  : out Rose.Words.Word_64;
      Writes : out Rose.Words.Word_64)
   is
      pragma Unreferenced (Id);
   begin
      Reads := Pages_Read;
      Writes := Pages_Written;
   end Get_Transfers;

   -----------------
   -- Has_Segment --
   -----------------

   function Has_Segment
     (Header  : Log.Header.Entry_Header_Type;
      Segment : Natural)
      return Boolean
   is
   begin
      for Index in 1 .. Natural (Header.Segment_Count) loop
         if Segment_Of_Entry (Header.Segments (Index)) = Segment then
            return True;
         end if;
      end loop;
      return False;
   end Has_Segment;

   ----------------
   -- Last_Entry --
   ----------------

   function Last_Entry
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Id);
   begin
      return (if Listed = 0 then 0
              else Rose.Words.Word_64 (Entry_List (Listed)));
   end Last_Entry;

   ----------------
   -- List_Entry --
   ----------------

   procedure List_Entry (Location : Log_Location_Id) is
   begin
      if Listed = Max_Listed then
         Entry_List (1 .. Max_Listed - 1) := Entry_List (2 .. Max_Listed);
         Listed := Listed - 1;
      end if;
      Listed := Listed + 1;
      Entry_List (Listed) := Location;
   end List_Entry;

   ----------------
   -- Load_Entry --
   ----------------

   function Load_Entry (Location : Log_Location_Id) return Boolean is
      Success : Boolean;
      Found   : Boolean := False;
   begin
      if Location = 0 then
         return False;
      end if;

      if Location = Cached_Location then
         return True;
      end if;

      for Item of Entry_List (1 .. Listed) loop
         if Item = Location then
            Found := True;
            exit;
         end if;
      end loop;

      if not Found then
         return False;
      end if;

      Cached_Location := 0;
      Cached_Mapped := 0;
      Read (Location, Cached_Header'Address, Success);
      if Success
        and then Cached_Header.Magic = Log.Header.Entry_Magic
        and then Cached_Header.Version in Oldest_Log_Version .. Log_Version
        and then Cached_Header.Generation
          = Roots (Current_Root).Generation
      then
         Cached_Location := Location;
         Cursor_Segment := 1;
         Cursor_Before := 0;
      end if;

      --  The table map is the last of the pages in the entry's segments
      --  (ADR 0064, section 10). A version 4 entry has none.

      if Cached_Location /= 0 and then Cached_Header.Map_Count > 0 then
         declare
            Per_Page : constant := Rose.Checkpoints.Map_Entries_Per_Page;
            Count    : constant Natural := Natural (Cached_Header.Map_Count);
            Pages    : constant Natural := (Count + Per_Page - 1) / Per_Page;
            Physical : constant Natural := Physical_Count (Cached_Header);
            At_Page  : Log_Location_Id;
         begin
            if Count > Rose.Checkpoints.Max_Mapped_Pages
              or else Pages > Physical
              or else Count > Natural (Cached_Header.Page_Count)
            then
               Cached_Location := 0;
            else
               for Page in 1 .. Pages loop
                  At_Page := Locate_Physical (Physical - Pages + Page);
                  Success := At_Page /= 0;
                  if Success then
                     Read (At_Page, Map_Page'Address, Success);
                  end if;
                  if not Success
                    or else Map_Page.Magic /= Rose.Checkpoints.Table_Map_Magic
                    or else Map_Page.Sequence /= Cached_Header.Sequence
                    or else Natural (Map_Page.Count) > Per_Page
                    or else Cached_Mapped + Natural (Map_Page.Count) > Count
                  then
                     Cached_Location := 0;
                     exit;
                  end if;
                  for Index in 1 .. Natural (Map_Page.Count) loop
                     Cached_Mapped := Cached_Mapped + 1;
                     Cached_Map (Cached_Mapped) := Map_Page.Entries (Index);
                  end loop;
               end loop;

               if Cached_Mapped /= Count then
                  Cached_Location := 0;
               end if;
            end if;
         end;
      end if;

      if Cached_Location = 0 then
         Cached_Mapped := 0;
      end if;

      return Cached_Location /= 0;
   end Load_Entry;

   --------------
   -- Load_Log --
   --------------

   procedure Load_Log is
      Valid   : array (Root_Index) of Boolean := (others => False);
      Success : Boolean;
   begin
      for Index in Root_Index loop
         Read (Log_Location_Id (Index), Roots (Index)'Address, Success);
         Valid (Index) := Success and then Valid_Root (Roots (Index));

         --  A later release's root keeps the magic and the version where
         --  they are, whatever else changes, so its checksum isn't
         --  checked: a later root could be laid out differently.

         if Success
           and then Roots (Index).Magic = Log.Header.Root_Magic
           and then Roots (Index).Version > Log_Version
         then
            Newer := True;
         end if;
      end loop;

      if Newer or else (not Valid (0) and then not Valid (1)) then
         return;
      end if;

      Current_Root :=
        (if not Valid (0) then 1
         elsif not Valid (1) then 0
         elsif Roots (1).Sequence > Roots (0).Sequence then 1
         else 0);

      declare
         Root : Log.Header.Log_Root_Type renames Roots (Current_Root);
      begin
         Free_Count := 0;
         for Segment in 1 .. Total_Segments - 1 loop
            Free_Map (Segment) :=
              Segment >= Natural (Root.Segment_Count)
              or else Root.Free (Segment);
            if Free_Map (Segment) then
               Free_Count := Free_Count + 1;
            end if;
         end loop;

         --  The entries from the last back to the oldest that can be
         --  restored, each with the sequence number before the one
         --  after it.

         Listed := 0;
         if Root.Last_Entry /= 0 then
            declare
               Location : Log_Location_Id := Root.Last_Entry;
               Sequence : Rose.Words.Word_64 := Root.Last_Sequence;
               Count    : Natural := 0;
            begin
               --  The list is built from its end back, then moved to its
               --  start: a second list would be too large for the stack.

               while Location /= 0
                 and then Sequence >= Root.Oldest_Sequence
                 and then Count < Max_Listed
               loop
                  Read (Location, Cached_Header'Address, Success);
                  exit when not Success
                    or else Cached_Header.Magic /= Log.Header.Entry_Magic
                    or else Cached_Header.Version
                      not in Oldest_Log_Version .. Log_Version
                    or else Cached_Header.Generation /= Root.Generation
                    or else Cached_Header.Sequence /= Sequence;

                  if Count = 0 then
                     Last_Header := Cached_Header;
                  end if;

                  Count := Count + 1;
                  Entry_List (Max_Listed - Count + 1) := Location;
                  Location := Log_Location_Id (Cached_Header.Previous);
                  Sequence := Sequence - 1;
               end loop;

               if Count = 0 then
                  Rose.Console_IO.Put_Line
                    ("log: the root's last entry is not an entry");
                  return;
               end if;

               Entry_List (1 .. Count) :=
                 Entry_List (Max_Listed - Count + 1 .. Max_Listed);
               Listed := Count;
               Cached_Location := 0;
            end;
         end if;

         Rose.Console_IO.Put ("log: generation ");
         Rose.Console_IO.Put (Natural (Root.Generation));
         Rose.Console_IO.Put ("; ");
         Rose.Console_IO.Put (Listed);
         Rose.Console_IO.Put (" entries");
         if Listed > 0 then
            Rose.Console_IO.Put ("; last at ");
            Rose.Console_IO.Put (Natural (Root.Last_Entry));
            Rose.Console_IO.Put (", sequence ");
            Rose.Console_IO.Put (Natural (Root.Last_Sequence));
         end if;
         Rose.Console_IO.Put ("; ");
         Rose.Console_IO.Put (Free_Count);
         Rose.Console_IO.Put (" segments free");
         Rose.Console_IO.New_Line;
      end;

      Active := True;
   end Load_Log;

   ------------
   -- Locate --
   ------------

   function Locate (Index : Positive) return Log_Location_Id is
      Low  : Natural := 0;
      High : Natural := Cached_Mapped;
      --  The map's entries up to Low have smaller indexes than Index, and
      --  those after High have larger ones or the same.
   begin
      while Low < High loop
         declare
            Middle : constant Positive := (Low + High + 1) / 2;
         begin
            if Index_Of (Cached_Map (Middle)) < Index then
               Low := Middle;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;

      if Low < Cached_Mapped
        and then Index_Of (Cached_Map (Low + 1)) = Index
      then
         return Log_Location_Id (Cached_Map (Low + 1).Location);
      end if;

      return Locate_Physical (Index - Low);
   end Locate;

   ---------------------
   -- Locate_Physical --
   ---------------------

   function Locate_Physical (Index : Positive) return Log_Location_Id is
   begin
      if Index <= Cursor_Before then
         Cursor_Segment := 1;
         Cursor_Before := 0;
      end if;

      while Cursor_Segment <= Natural (Cached_Header.Segment_Count) loop
         declare
            Value : constant Rose.Words.Word_32 :=
                      Cached_Header.Segments (Cursor_Segment);
            Count : constant Natural := Count_Of_Entry (Value);
         begin
            if Index <= Cursor_Before + Count then
               return Segment_Location (Segment_Of_Entry (Value))
                 + Log_Location_Id (Index - Cursor_Before);
            end if;
            Cursor_Before := Cursor_Before + Count;
            Cursor_Segment := Cursor_Segment + 1;
         end;
      end loop;

      return 0;
   end Locate_Physical;

   ---------------
   -- Newer_Log --
   ---------------

   function Newer_Log
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean
   is
      pragma Unreferenced (Id);
   begin
      return Newer;
   end Newer_Log;

   ----------------
   -- Next_Entry --
   ----------------

   function Next_Entry
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Id);
   begin
      for Index in 1 .. Listed - 1 loop
         if Entry_List (Index) = Log_Location_Id (Location) then
            return Rose.Words.Word_64 (Entry_List (Index + 1));
         end if;
      end loop;
      return 0;
   end Next_Entry;

   ------------------
   -- Note_Problem --
   ------------------

   procedure Note_Problem
     (Problem : Problem_Type;
      Page    : Log_Location_Id := 0)
   is
   begin
      if Other_Problem = No_Problem then
         Other_Problem := Problem;
         Problem_Page := Page;
      end if;
   end Note_Problem;

   --------------------------
   -- Notify_Mem_Committed --
   --------------------------

   procedure Notify_Mem_Committed is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Mem_Committed_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Mem_Committed_Cap);
         Params.Control.Flags (Rose.Invocation.Block) := False;
         Params.Control.Flags (Rose.Invocation.Create_Reply_Cap) := False;
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Notify_Mem_Committed;

   ----------------------------
   -- Notify_Store_Committed --
   ----------------------------

   procedure Notify_Store_Committed is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Store_Committed_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Store_Committed_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Notify_Store_Committed;

   ----------------
   -- Open_Entry --
   ----------------

   procedure Open_Entry is
      Root : Log.Header.Log_Root_Type renames Roots (Current_Root);
   begin
      Writing := True;
      Entry_Failed := False;
      Append_Failed := False;
      Checkpoint_Started := False;
      Checkpoint_Mark := 0;

      --  Set each field, rather than assigning a whole header: that would
      --  need a page-sized temporary on the stack.

      Open_Header.Magic := Log.Header.Entry_Magic;
      Open_Header.Version := Log_Version;
      Open_Header.Flags := Rose.Checkpoints.Is_Active_Entry;
      Open_Header.Generation := Root.Generation;
      Open_Header.Sequence := Root.Last_Sequence + 1;
      Open_Header.Previous := Rose.Words.Word_64 (Root.Last_Entry);
      Open_Header.Page_Count := 0;
      Open_Header.Start_Sequence := 0;
      Open_Header.Segment_Count := 0;
      Open_Header.Map_Count := 0;
      for Item of Open_Header.Segments loop
         Item := 0;
      end loop;
      Open_Mapped := 0;
      Open_Hash_Count := 0;

      Open_Segment := 0;
      Open_Slot := 0;
      Page_Buffer_Last := 0;

      if Last_Log_Device = 0 then
         Fail_Append (Log_Full);
      end if;
   end Open_Entry;

   ----------------
   -- Open_Index --
   ----------------

   function Open_Index (Location : Log_Location_Id) return Natural is
      Segment, Slot : Natural;
      Before        : Natural := 0;
   begin
      Segment_Of (Location, Segment, Slot);
      if Segment = 0 or else Slot = 0 then
         return 0;
      end if;

      for Index in 1 .. Natural (Open_Header.Segment_Count) loop
         declare
            Value : constant Rose.Words.Word_32 :=
                      Open_Header.Segments (Index);
         begin
            if Segment_Of_Entry (Value) = Segment then
               return (if Slot <= Count_Of_Entry (Value)
                       then Before + Slot else 0);
            end if;
            Before := Before + Count_Of_Entry (Value);
         end;
      end loop;

      return 0;
   end Open_Index;

   -------------
   -- Operate --
   -------------

   procedure Operate
     (Location   : Log_Location_Id;
      Addr       : System.Address;
      Operation  : Device_Operation;
      Page_Count : Natural;
      Success    : out Boolean)
   is
      Device_Index : Log_Device_Count := 0;
   begin
      Success := False;

      --  Nothing is written over a later release's log (#1953).

      if Operation = Write and then Newer then
         return;
      end if;

      for Index in 1 .. Last_Log_Device loop
         if Location >= Log_Devices (Index).First_Location
           and then Location <= Log_Devices (Index).Last_Location
         then
            Device_Index := Index;
            exit;
         end if;
      end loop;

      if Device_Index = 0
        or else Location + Log_Location_Id (Page_Count) - 1
          > Log_Devices (Device_Index).Last_Location
      then
         return;
      end if;

      declare
         use System.Storage_Elements;

         Device  : Log_Device_Record renames Log_Devices (Device_Index);
         Count   : constant Natural := Device.Multiplier * Page_Count;
         Start   : constant Block_Address_Type :=
           Block_Address_Type (Location - Device.First_Location)
           * Block_Address_Type (Device.Multiplier);
         Data_Last : constant Storage_Count :=
           Log_Page_Size * Storage_Count (Page_Count);
         Data    : System.Storage_Elements.Storage_Array (1 .. Data_Last);
         pragma Import (Ada, Data);
         for Data'Address use Addr;
      begin
         case Operation is
            when Read =>
               Rose.Interfaces.Storage.Block_Array.Client.Read_Blocks
                 (Item   => Device.Client,
                  Start  => Start,
                  Count  => Count,
                  Blocks => Data);
               Pages_Read := Pages_Read + Rose.Words.Word_64 (Page_Count);
            when Write =>
               Rose.Interfaces.Storage.Block_Array.Client.Write_Blocks
                 (Item   => Device.Client,
                  Start  => Start,
                  Count  => Count,
                  Blocks => Data);
               Pages_Written :=
                 Pages_Written + Rose.Words.Word_64 (Page_Count);
         end case;
      end;

      Success := True;
   end Operate;

   ----------------
   -- Page_Count --
   ----------------

   function Page_Count
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64)
      return Natural
   is
      pragma Unreferenced (Id);
   begin
      if Load_Entry (Log_Location_Id (Location)) then
         return Natural (Cached_Header.Page_Count);
      else
         return 0;
      end if;
   end Page_Count;

   --------------------
   -- Physical_Count --
   --------------------

   function Physical_Count
     (Header : Log.Header.Entry_Header_Type)
      return Natural
   is
      Count : Natural := 0;
   begin
      for Index in 1 .. Natural'Min (Natural (Header.Segment_Count),
                                     Log.Header.Max_Entry_Segments)
      loop
         Count := Count + Count_Of_Entry (Header.Segments (Index));
      end loop;
      return Count;
   end Physical_Count;

   -----------------
   -- Put_Problem --
   -----------------

   procedure Put_Problem (Problem : Problem_Type) is
      procedure Put (Text : String) renames Rose.Console_IO.Put;
   begin
      case Problem is
         when No_Problem =>
            null;
         when No_Open_Entry =>
            Put ("no entry is open");
         when Bad_Page_Size =>
            Put ("a page was the wrong size");
         when Log_Full =>
            Put ("log is full");
         when Failed_By_Memory_Server =>
            Put ("checkpoint failed by the memory server");
         when No_Checkpoint_To_Fail =>
            Put ("the memory server failed a checkpoint, "
                 & "but none was being written");
         when Cannot_Write_Pages =>
            Put ("cannot write entry pages");
         when Cannot_Write_Header =>
            Put ("cannot write entry header");
         when Cannot_Write_Root =>
            Put ("cannot write the log's root");
         when Entry_Too_Long =>
            Put ("the entry has too many segments");
         when No_Checkpoint_Started =>
            Put ("commit, but no checkpoint was started");
         when Unreported_Failed_Append =>
            Put ("checkpoint started after a failed append");
         when Bad_Read =>
            Put ("read of a page outside the log");
         when Bad_Discard =>
            Put ("discard of a page outside the open entry");
         when Discard_During_Checkpoint =>
            Put ("discard during a checkpoint");
         when Bad_Free =>
            Put ("free of a segment that can't be freed");
         when Cannot_Copy_Table =>
            Put ("cannot read a table page to copy it");
      end case;
   end Put_Problem;

   ----------
   -- Read --
   ----------

   procedure Read
     (Location : Log_Location_Id;
      Addr     : System.Address;
      Success  : out Boolean)
   is
   begin
      Operate (Location, Addr, Read, 1, Success);
   end Read;

   -------------------
   -- Read_Log_Page --
   -------------------

   procedure Read_Log_Page
     (Id       : Rose.Objects.Capability_Identifier;
      Log_Page : Rose.Words.Word;
      Page     : out System.Storage_Elements.Storage_Array)
   is
      pragma Unreferenced (Id);
      Location : constant Log_Location_Id := Log_Location_Id (Log_Page);
      Success  : Boolean := False;
   begin
      if Page'Length /= Log_Page_Size then
         Note_Problem (Bad_Page_Size);
      elsif not Active or else not Readable (Location) then
         Note_Problem (Bad_Read, Location);
      elsif Writing
        and then Page_Buffer_Last > 0
        and then Location >= Page_Buffer_Loc
        and then Location
          < Page_Buffer_Loc + Log_Location_Id (Page_Buffer_Last)
      then
         --  A page of the open entry that is still in the buffer.
         Page :=
           Page_Buffer (Page_Buffer_Index (Location - Page_Buffer_Loc + 1));
         Success := True;
      elsif Open_Segment /= 0
        and then Location = Segment_Location (Open_Segment)
      then
         --  The open segment's summary, which isn't on the disk yet.
         declare
            Summary : System.Storage_Elements.Storage_Array
              (1 .. Log_Page_Size)
              with Import, Address => Open_Summary'Address;
         begin
            Page := Summary;
            Success := True;
         end;
      else
         Read (Location, Page'Address, Success);
      end if;

      if not Success then
         Page := (others => 0);
      end if;
   end Read_Log_Page;

   ---------------
   -- Read_Page --
   ---------------

   procedure Read_Page
     (Id       : Rose.Objects.Capability_Identifier;
      Location : Rose.Words.Word_64;
      Index    : Positive;
      Page     : out System.Storage_Elements.Storage_Array)
   is
      pragma Unreferenced (Id);
      Success : Boolean := False;
   begin
      if Page'Length /= Log_Page_Size then
         Rose.Console_IO.Put_Line ("log: read: buffer is not one page");
      elsif not Load_Entry (Log_Location_Id (Location)) then
         Rose.Console_IO.Put_Line ("log: read: not an entry");
      elsif Index > Natural (Cached_Header.Page_Count) then
         Rose.Console_IO.Put_Line ("log: read: no such page in entry");
      else
         declare
            Page_Location : constant Log_Location_Id := Locate (Index);
         begin
            if Page_Location /= 0 then
               Read (Page_Location, Page'Address, Success);
            end if;
         end;
      end if;

      if not Success then
         Page := (others => 0);
      end if;
   end Read_Page;

   --------------
   -- Readable --
   --------------

   function Readable (Location : Log_Location_Id) return Boolean is
      Segment, Slot : Natural;
   begin
      Segment_Of (Location, Segment, Slot);
      if Segment = 0 or else Free_Map (Segment) then
         return False;
      elsif Segment = Open_Segment then
         return Writing and then not Entry_Failed and then Slot <= Open_Slot;
      else
         return True;
      end if;
   end Readable;

   --------------------
   -- Rebuild_Lookup --
   --------------------

   procedure Rebuild_Lookup is
   begin
      for Item of Lookup loop
         Item := 0;
      end loop;

      for Index in 1 .. Committed_Count loop
         declare
            Slot : Natural := Slot_Of (Committed_Hashes (Index).Digest);
         begin
            while Lookup (Slot) /= 0 loop
               Slot := (Slot + 1) mod Lookup_Size;
            end loop;
            Lookup (Slot) := Index;
         end;
      end loop;
   end Rebuild_Lookup;

   ---------------------------
   -- Release_Open_Segments --
   ---------------------------

   procedure Release_Open_Segments is
   begin
      for Index in 1 .. Natural (Open_Header.Segment_Count) loop
         declare
            Segment : constant Natural :=
                        Segment_Of_Entry (Open_Header.Segments (Index));
         begin
            if not Free_Map (Segment) then
               Free_Map (Segment) := True;
               Free_Count := Free_Count + 1;
            end if;
         end;
      end loop;
      Open_Header.Segment_Count := 0;
      Open_Header.Page_Count := 0;
      Open_Segment := 0;
      Open_Slot := 0;
   end Release_Open_Segments;

   ---------------------
   -- Report_Problems --
   ---------------------

   procedure Report_Problems is
   begin
      if Failure = Log_Full and then Full_Reported then
         null;
      elsif Failure /= No_Problem then
         Rose.Console_IO.Put ("log: ");
         Put_Problem (Failure);
         Rose.Console_IO.New_Line;
         if Failure = Log_Full then
            Full_Reported := True;
         end if;
      end if;

      if Other_Problem /= No_Problem then
         Rose.Console_IO.Put ("log: ");
         Put_Problem (Other_Problem);
         if Problem_Page /= 0 then
            Rose.Console_IO.Put
              (if Other_Problem = Bad_Free then ": segment "
               else ": log page ");
            Rose.Console_IO.Put (Natural (Problem_Page));
         end if;
         Rose.Console_IO.New_Line;
      end if;

      Failure := No_Problem;
      Other_Problem := No_Problem;
      Problem_Page := 0;
   end Report_Problems;

   ------------------
   -- Report_Space --
   ------------------

   procedure Report_Space is
   begin
      if Full_Reported then
         Rose.Console_IO.Put_Line ("log: the log has room again");
         Full_Reported := False;
      end if;

      if not Below_Reserve
        and then Free_Count < Rose.Limits.Log_Reserve_Segments
      then
         Rose.Console_IO.Put ("log: ");
         Rose.Console_IO.Put (Free_Count);
         Rose.Console_IO.Put (" segments free, less than the reserve of ");
         Rose.Console_IO.Put (Natural (Rose.Limits.Log_Reserve_Segments));
         Rose.Console_IO.New_Line;
         Below_Reserve := True;
      elsif Below_Reserve
        and then Free_Count >= Rose.Limits.Log_Reserve_Segments
      then
         Rose.Console_IO.Put ("log: ");
         Rose.Console_IO.Put (Free_Count);
         Rose.Console_IO.Put_Line
           (" segments free, the reserve is whole again");
         Below_Reserve := False;
      end if;
   end Report_Space;

   -----------
   -- Reset --
   -----------

   procedure Reset
     (Id          : in     Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
   begin
      if Last_Log_Device = 0 then
         Rose.Console_IO.Put_Line ("log: reset: no log device");
         return;
      end if;

      declare
         Generation : constant Rose.Words.Word_64 :=
                        (if Valid_Root (Roots (Current_Root))
                         then Roots (Current_Root).Generation + 1
                         else 1);
         Success    : Boolean;
      begin
         --  Both copies are written, so that neither names an entry of
         --  the old log.

         Free_Count := 0;
         for Segment in 1 .. Total_Segments - 1 loop
            Free_Map (Segment) := True;
            Free_Count := Free_Count + 1;
         end loop;

         for Index in Root_Index loop
            declare
               Root : Log.Header.Log_Root_Type renames Roots (Index);
            begin
               Root.Magic := Log.Header.Root_Magic;
               Root.Version := Log_Version;
               Root.Copy := Rose.Words.Word_32 (Index);
               Root.Generation := Generation;
               Root.Sequence := Rose.Words.Word_64 (Index);
               Root.Last_Entry := 0;
               Root.Last_Sequence := 0;
               Root.Oldest_Sequence := 1;
               Root.Segment_Count := Rose.Words.Word_32 (Total_Segments);
               Root.Free := Free_Map;
               Root.Checksum := Checksum (Root);
               Write (Log_Location_Id (Index), Root'Address, Success);
               if not Success then
                  Rose.Console_IO.Put_Line
                    ("log: reset: cannot write the root");
               end if;
            end;
         end loop;

         Sync_Devices;
         Current_Root := 1;
         Listed := 0;
         Cached_Location := 0;
         Pending_Free := (others => False);
         Pending_Count := 0;
         Take_Cursor := 1;
      end;

      --  An open entry is dropped, with anything appended to it, and
      --  the first entry of the new log opens.

      Writing := False;
      Page_Buffer_Last := 0;
      if Active then
         Open_Entry;
      end if;
   end Reset;

   ---------------
   -- Reset_Log --
   ---------------

   procedure Reset_Log
     (Id : in Rose.Objects.Capability_Identifier)
   is
      Was_Newer : constant Boolean := Newer;
   begin
      Newer := False;
      Reset (Id);
      if Was_Newer and then Last_Log_Device > 0 then
         Rose.Console_IO.Put_Line
           ("log: the later release's log is reset; starting a new log");
         Start_Log;
      end if;
   end Reset_Log;

   ----------------------
   -- Segment_Location --
   ----------------------

   function Segment_Location (Segment : Natural) return Log_Location_Id is
   begin
      for Device of Log_Devices (1 .. Last_Log_Device) loop
         if Segment >= Device.First_Segment
           and then Segment < Device.First_Segment + Device.Segment_Count
         then
            return Device.First_Location
              + Log_Location_Id ((Segment - Device.First_Segment)
                                 * Segment_Pages);
         end if;
      end loop;
      return 0;
   end Segment_Location;

   ----------------
   -- Segment_Of --
   ----------------

   procedure Segment_Of
     (Location : Log_Location_Id;
      Segment  : out Natural;
      Slot     : out Natural)
   is
   begin
      Segment := 0;
      Slot := 0;
      for Device of Log_Devices (1 .. Last_Log_Device) loop
         if Location >= Device.First_Location
           and then Location <= Device.Last_Location
         then
            declare
               Offset : constant Natural :=
                          Natural (Location - Device.First_Location);
            begin
               if Offset / Segment_Pages < Device.Segment_Count then
                  Segment := Device.First_Segment + Offset / Segment_Pages;
                  Slot := Offset mod Segment_Pages;
               end if;
            end;
            return;
         end if;
      end loop;
   end Segment_Of;

   ---------------
   -- Start_Log --
   ---------------

   procedure Start_Log is
   begin
      Active := True;
      Open_Entry;

      declare
         use Rose.Interfaces.Checkpoints.Kernel_Log.Server;
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send
           (Params, Start_Log_Cap);
         Rose.System_Calls.Send_Cap (Params, Get_Create_Cap);
         Rose.System_Calls.Send_Cap (Params, Get_Append_Cap);
         Rose.System_Calls.Send_Cap (Params, Get_Commit_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end;
   end Start_Log;

   -------------------
   -- Start_Segment --
   -------------------

   procedure Start_Segment (Segment : Natural) is
   begin
      Open_Segment := Segment;
      Open_Slot := 0;
      Open_Summary.Magic := Rose.Checkpoints.Summary_Magic;
      Open_Summary.Sequence := Open_Header.Sequence;
      for Tag of Open_Summary.Tags loop
         Tag := (Kind => Rose.Checkpoints.Tag_Unused, Owner => 0, Item => 0);
      end loop;

      Open_Header.Segment_Count := Open_Header.Segment_Count + 1;
      Open_Header.Segments (Natural (Open_Header.Segment_Count)) :=
        Make_Entry (Segment, 0);
   end Start_Segment;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Log_Server);
   end Start_Server;

   ------------------
   -- Sync_Devices --
   ------------------

   procedure Sync_Devices is
   begin
      for Device of Log_Devices (1 .. Last_Log_Device) loop
         Rose.Interfaces.Storage.Block_Array.Client.Flush (Device.Client);
      end loop;
   end Sync_Devices;

   ------------------
   -- Take_Segment --
   ------------------

   function Take_Segment return Natural is
   begin
      if Free_Count = 0 or else Total_Segments < 2 then
         return 0;
      end if;

      --  Next fit, so that freed segments are reused in turn.

      for Step in 0 .. Total_Segments - 2 loop
         declare
            Segment : constant Natural :=
                        1 + (Take_Cursor - 1 + Step) mod (Total_Segments - 1);
         begin
            if Free_Map (Segment) then
               Free_Map (Segment) := False;
               Free_Count := Free_Count - 1;
               Take_Cursor := Segment + 1;
               if Take_Cursor >= Total_Segments then
                  Take_Cursor := 1;
               end if;
               return Segment;
            end if;
         end;
      end loop;

      return 0;
   end Take_Segment;

   ----------------
   -- Valid_Root --
   ----------------

   function Valid_Root (Root : Log.Header.Log_Root_Type) return Boolean is
   begin
      return Root.Magic = Log.Header.Root_Magic
        and then Root.Version in Oldest_Log_Version .. Log_Version
        and then Root.Checksum = Checksum (Root);
   end Valid_Root;

   -----------
   -- Write --
   -----------

   procedure Write
     (Location : Log_Location_Id;
      Addr     : System.Address;
      Success  : out Boolean)
   is
   begin
      Operate (Location, Addr, Write, 1, Success);
   end Write;

end Log.Server;
