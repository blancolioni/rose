with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Limits;

with Mem.Calls;
with Mem.Change_Table;
with Mem.Log_Index;
with Mem.Page_Cache;
with Mem.Page_Log;
with Mem.Page_Table;
with Mem.Physical_Map;
with Mem.Processes;
with Mem.Shared_Pages;

package body Mem.Virtual_Map is

   use type System.Storage_Elements.Storage_Offset;

   Page_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;

   Batch_Pages : constant := Rose.Limits.Page_Out_Batch_Pages;

   Batch_Window : System.Storage_Elements.Storage_Array
     (1 .. (Batch_Pages + 1) * Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   --  A batch of changed pages is a header page, here, and then the pages
   --  it lists, mapped one after another, so that the log gets them in
   --  one call (#974).

   Batch_Header : Rose.Checkpoints.Header_Page
     with Import, Address => Batch_Window'Address;

   function Batch_Page (Index : Natural) return System.Address
   is (Batch_Window (Batch_Window'First
                     + System.Storage_Elements.Storage_Offset (Index)
                     * Rose.Limits.Page_Size)
       'Address);
   --  Where page Index of a batch goes, from 0 for the header.

   Stopped : Boolean := False;
   --  The log refused a batch, because a checkpoint was being written or
   --  an append failed. No more are written until a checkpoint ends.

   function Has_Room return Boolean
   is (not Stopped
       and then Mem.Change_Table.Room >= Batch_Pages
       and then Mem.Page_Log.Is_Available);
   --  A batch of changed pages can be written.

   procedure Drop_Clean_Page
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean);
   --  Unmap a clean page of a process, forget it, and return its physical
   --  page, which the caller frees or uses (ADR 0028, section 5; #973). A
   --  clean page has a copy in the log or in its segment's region, which
   --  a later fault reads, so it can be dropped without writing anything.
   --  Only pages of persistent segments that are not shared are dropped:
   --  other pages have no copy, or are shared, and boot modules are not
   --  in mem's page table. A page of a read-only segment is dropped too
   --  (#1116), unless it is cached and another process maps it. Success
   --  is False if there is none.

   function Is_Candidate (Position : Mem.Page_Table.Cursor) return Boolean;
   --  The page at Position is of a persistent segment, and is not shared:
   --  one that mem can page out, if it is clean or changed. A page of a
   --  read-only segment is never changed, and is read again from its
   --  segment's region, so its segment must have one.

   procedure Write_Changed_Pages (Success : out Boolean);
   --  Page out a batch of changed pages: unmap them, append them to the
   --  open entry in one call, add them to the table of changes, and free
   --  them (ADR 0028, section 5; #974). If the log refuses the batch, the
   --  pages are mapped again, still changed, and Stopped is set. Success
   --  is False if no page was freed.

   procedure Keep_Entries;
   --  If Mem.Page_Table can track fewer than Rose.Limits.Reserve_Low_Pages
   --  more pages, free clean pages, and then changed pages, until it can
   --  track Rose.Limits.Reserve_High_Pages, or there are no more (#591).
   --  The table has room for twice mem's physical pages (#998), but
   --  shared and cached pages can be mapped more than once, so it can
   --  still fill while there are free pages. Cached pages aren't
   --  evicted: they aren't in the table.

   -------------------
   -- Allocate_Page --
   -------------------

   procedure Allocate_Page
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean)
   is
   begin
      Mem.Physical_Map.Allocate_Page (Physical_Page, Success);
      if not Success then
         Reclaim (Physical_Page, Success);
      end if;

      if Success then
         Keep_Reserve;
      end if;
   end Allocate_Page;

   --------------
   -- Can_Copy --
   --------------

   function Can_Copy return Boolean is
   begin
      return Has_Room
        and then Mem.Change_Table.Count < Mem.Change_Table.Capacity / 2;
   end Can_Copy;

   ---------------------
   -- Changes_Stopped --
   ---------------------

   function Changes_Stopped return Boolean is
   begin
      return not Has_Room;
   end Changes_Stopped;

   ------------------
   -- Copy_Forward --
   ------------------

   procedure Copy_Forward
     (Pages   : Copied_Pages;
      Success : out Boolean)
   is
      use type Rose.Words.Word_32;
      Count : constant Natural := Pages'Length;
      First : Rose.Words.Word_32;
   begin
      Success := False;

      if Count = 0 or else Count > Batch_Pages or else not Has_Room then
         return;
      end if;

      --  Copies may go into the log's reserve, which is how cleaning
      --  gets it back once a checkpoint has used it, but leave room for
      --  a checkpoint's tables and the open segment (ADR 0064, section
      --  8; #1029).

      if Mem.Page_Log.Free_Segments
        < (Rose.Limits.Log_Table_Margin + Rose.Limits.Segment_Pages - 2)
          / (Rose.Limits.Segment_Pages - 1) + 1
      then
         return;
      end if;

      --  Field by field: a whole-page aggregate would be built on mem's
      --  one-page stack.

      Batch_Header.Magic := Rose.Checkpoints.Header_Page_Magic;
      for Element of Batch_Header.Pages loop
         Element := (others => <>);
      end loop;
      Batch_Header.Flags := Rose.Checkpoints.Is_Last_Header_Page;
      Batch_Header.Count := Rose.Words.Word_32 (Count);

      for I in 1 .. Count loop
         declare
            Item : Copied_Page renames Pages (Pages'First + I - 1);
         begin
            Batch_Header.Pages (Rose.Words.Word_32 (I)) :=
              (Process => Rose.Words.Word_16 (Item.Process),
               Page    => Item.Page);
            Mem.Page_Log.Read (Item.Log_Page, Batch_Page (I));
         end;
      end loop;

      Mem.Page_Log.Append_Batch (Batch_Page (0), Count + 1, First);

      if First = 0 then
         Stopped := True;
         return;
      end if;

      --  Page I of the batch is at First + I - 1: the listing at 0
      --  isn't written.

      for I in 1 .. Count loop
         declare
            Item  : Copied_Page renames Pages (Pages'First + I - 1);
            Index : constant Rose.Words.Word_32 := Rose.Words.Word_32 (I);
         begin
            Mem.Change_Table.Add
              (Process  => Item.Process,
               Page     => Item.Page,
               Log_Page => First + Index - 1);
         end;
      end loop;

      Success := True;
   end Copy_Forward;

   ---------------------
   -- Drop_Clean_Page --
   ---------------------

   procedure Drop_Clean_Page
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean)
   is
      procedure Try_Page
        (Position : Mem.Page_Table.Cursor;
         Taken    : out Boolean);

      --------------
      -- Try_Page --
      --------------

      procedure Try_Page
        (Position : Mem.Page_Table.Cursor;
         Taken    : out Boolean)
      is
      begin
         Taken := False;

         if not Is_Candidate (Position) then
            return;
         end if;

         --  A cached page of a read-only segment that another process
         --  maps stays. Its last mapping can go, and the page then leaves
         --  the cache, since its memory is used again (#1116).

         declare
            Physical : constant Rose.Addresses.Physical_Page_Address :=
                         Mem.Page_Table.Physical_Address (Position);
         begin
            if not Mem.Page_Cache.Is_Last_Mapping (Physical) then
               return;
            end if;

            --  The kernel refuses a page of a buffer that the process has
            --  lent to a server in its call in progress, and says so in
            --  its log (#972). The page is passed over.

            Mem.Calls.Unmap
              (Process  =>
                 Mem.Processes.Process_Object_Id
                   (Mem.Page_Table.Process (Position)),
               Virtual  => Mem.Page_Table.Virtual_Address (Position),
               Unmapped => Taken);

            if Taken then
               Mem.Page_Cache.Forget (Physical);
            end if;
         end;
      end Try_Page;

      Position : Mem.Page_Table.Cursor;

   begin
      Physical_Page := 0;
      Success := False;

      --  A dropped page is read again from the log through its process's
      --  index, which needs the log.

      if not Mem.Page_Log.Is_Available then
         return;
      end if;

      Mem.Page_Table.Sweep_Clean_Pages (Try_Page'Access, Position);

      if Mem.Page_Table.Has_Element (Position) then
         Physical_Page := Mem.Page_Table.Physical_Address (Position);
         Mem.Page_Table.Delete (Position);
         Success := True;
      end if;
   end Drop_Clean_Page;

   --------------------
   -- End_Checkpoint --
   --------------------

   procedure End_Checkpoint is
   begin
      Stopped := False;
   end End_Checkpoint;

   ----------------
   -- Free_Pages --
   ----------------

   procedure Free_Pages (Wanted : Natural) is
      Page  : Rose.Addresses.Physical_Page_Address;
      Freed : Boolean;
   begin
      --  Nothing here writes to the console. The console calls a driver
      --  that is a launched process, whose pages mem may have dropped, so
      --  a call to the console can wait on a fault that only mem can
      --  handle (as with the store in #914).

      --  Clean pages first, then cached ones, as for Reclaim (#1834).

      while Natural (Mem.Physical_Map.Available_Pages) < Wanted loop
         Drop_Clean_Page (Page, Freed);
         if not Freed then
            Mem.Page_Cache.Evict (Page, Freed);
         end if;
         if Freed then
            Mem.Physical_Map.Deallocate_Page (Page);
         else
            Write_Changed_Pages (Freed);
            exit when not Freed;
         end if;
      end loop;
   end Free_Pages;

   ------------------
   -- Is_Candidate --
   ------------------

   function Is_Candidate (Position : Mem.Page_Table.Cursor) return Boolean
   is
      use type Rose.Objects.Object_Id;
      Pid  : constant Process_Id := Mem.Page_Table.Process (Position);
      Virt : constant Rose.Addresses.Virtual_Page_Address :=
               Mem.Page_Table.Virtual_Address (Position);
      Page_Object : Rose.Objects.Object_Id;
      Valid, Readable, Writable, Executable, Persistent : Boolean;
   begin
      --  The segment first, and the table of shared pages last: that
      --  looks through every entry, and a framebuffer's surface has
      --  hundreds, so a sweep that asked first was slow (#1116).

      Mem.Processes.Get_Process_Segment
        (Pid, Virt, Page_Object,
         Valid, Readable, Writable, Executable, Persistent);

      return Valid
        and then Persistent
        and then (Writable or else Page_Object /= 0)
        and then Mem.Processes.Shared_Page (Pid, Virt) = 0
        and then not Mem.Shared_Pages.Is_Shared
          (Mem.Page_Table.Physical_Address (Position));
   end Is_Candidate;

   ------------------
   -- Keep_Entries --
   ------------------

   procedure Keep_Entries is
      Page  : Rose.Addresses.Physical_Page_Address;
      Freed : Boolean;
   begin
      --  Nothing here writes to the console, as for Keep_Reserve.

      if Mem.Page_Table.Free_Entries >= Rose.Limits.Reserve_Low_Pages then
         return;
      end if;

      --  The table grows while mem has pages to spare. Dropping pages
      --  instead, when most entries are pages that other processes map
      --  too, drops pages that their processes fault on again at once,
      --  and each fault drops another (#1544).

      if Mem.Page_Table.Ensure_Entries (Rose.Limits.Reserve_High_Pages) then
         return;
      end if;

      while Mem.Page_Table.Free_Entries < Rose.Limits.Reserve_High_Pages
      loop
         Drop_Clean_Page (Page, Freed);
         if Freed then
            Mem.Physical_Map.Deallocate_Page (Page);
         else
            Write_Changed_Pages (Freed);
            exit when not Freed;
         end if;
      end loop;
   end Keep_Entries;

   ------------------
   -- Keep_Reserve --
   ------------------

   procedure Keep_Reserve is
      use type Rose.Words.Word;
   begin
      if Mem.Physical_Map.Available_Pages < Rose.Limits.Reserve_Low_Pages
      then
         Free_Pages (Rose.Limits.Reserve_High_Pages);
      end if;
   end Keep_Reserve;

   --------------------------
   -- Make_Room_For_Change --
   --------------------------

   procedure Make_Room_For_Change (Success : out Boolean) is
   begin
      --  Nothing here writes to the console, as for Keep_Reserve.

      Success :=
        Mem.Page_Table.Dirty_Page_Count < Rose.Limits.Max_Dirty_Pages;

      while not Success and then not Stopped loop
         declare
            Freed : Boolean;
         begin
            Write_Changed_Pages (Freed);
            exit when not Freed;
         end;
         Success :=
           Mem.Page_Table.Dirty_Page_Count < Rose.Limits.Max_Dirty_Pages;
      end loop;
   end Make_Room_For_Change;

   ---------
   -- Map --
   ---------

   procedure Map (Process      : Rose.Objects.Object_Id;
                  Physical_Page : Rose.Addresses.Physical_Page_Address;
                  Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
                  Readable      : Boolean;
                  Writable      : Boolean;
                  Executable    : Boolean;
                  Persistent    : Boolean)
   is
   begin
      --  Room in the table first, so that the page is tracked. The page
      --  being mapped isn't in the table yet, so it isn't freed (#591).

      Keep_Entries;

      --  Every page is mapped read-only, so that mem sees its first write.
      --  During a checkpoint, the kernel sees it instead, if the page is
      --  persistent and its segment writable (ADR 0030, section 3).

      Mem.Calls.Map
        (Process       => Process,
         Physical      => Physical_Page,
         Virtual       => Virtual_Page,
         Readable      => Readable,
         Writeable     => False,
         Executable    => Executable,
         Write_Tracked => Writable and then Persistent);
      Mem.Page_Table.Insert
        (Process    => Mem.Processes.Get_Process_Id (Process),
         Physical   => Physical_Page,
         Virtual    => Virtual_Page,
         Mapped     => True,
         Readable   => True,
         Writable   => False,
         Executable => Executable,
         Persistent => Persistent);
   end Map;

   procedure Map (Process       : Rose.Objects.Object_Id;
                  Physical_Page : Rose.Addresses.Physical_Page_Address;
                  Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
                  Readable      : Boolean;
                  Writable      : Boolean;
                  Executable    : Boolean;
                  Persistent    : Boolean;
                  Success       : out Boolean)
   is
      Refused : Boolean;
   begin
      Keep_Entries;

      Mem.Calls.Map
        (Process       => Process,
         Physical      => Physical_Page,
         Virtual       => Virtual_Page,
         Readable      => Readable,
         Writeable     => False,
         Executable    => Executable,
         Write_Tracked => Writable and then Persistent,
         Refused       => Refused);

      Success := not Refused;
      if Refused then
         return;
      end if;

      Mem.Page_Table.Insert
        (Process    => Mem.Processes.Get_Process_Id (Process),
         Physical   => Physical_Page,
         Virtual    => Virtual_Page,
         Mapped     => True,
         Readable   => True,
         Writable   => False,
         Executable => Executable,
         Persistent => Persistent);
   end Map;

   -------------
   -- Reclaim --
   -------------

   procedure Reclaim
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean)
   is
   begin
      --  A clean page of a process first, chosen by the clock hand
      --  (#973). Cached pages that nothing maps are the pages of the
      --  commands that ran last, which run again soon: taking them first
      --  emptied the cache at each launch once memory was short, and a
      --  command read its pages again every time (#1834). Then index
      --  pages, after read-only pages, since a lookup that misses the
      --  cache of index pages costs up to two reads of the log.
      Drop_Clean_Page (Physical_Page, Success);
      if not Success then
         Mem.Page_Cache.Evict (Physical_Page, Success);
      end if;
      if not Success then
         Mem.Log_Index.Evict (Physical_Page, Success);
      end if;
      if not Success then
         Write_Changed_Pages (Success);
         if Success then
            Mem.Physical_Map.Allocate_Page (Physical_Page, Success);
         end if;
      end if;
   end Reclaim;

   ----------------
   -- Remove_All --
   ----------------

   procedure Remove_All
     (Process : Rose.Objects.Capability_Identifier)
   is null;

   ----------------------
   -- Start_Checkpoint --
   ----------------------

   procedure Start_Checkpoint is
   begin
      Stopped := True;
   end Start_Checkpoint;

   ---------------
   -- With_Page --
   ---------------

   procedure With_Page
     (Page    : Rose.Addresses.Physical_Page_Address;
      Process : not null access
        procedure (Address : System.Address))
   is
   begin
      Mem.Calls.Load_Page (Page, Page_Buffer'Address);
      Process (Page_Buffer'Address);
      Mem.Calls.Unload_Page (Page, Page_Buffer'Address);
   end With_Page;

   -------------------------
   -- Write_Changed_Pages --
   -------------------------

   procedure Write_Changed_Pages (Success : out Boolean) is
      use type Rose.Words.Word_32;

      Batch : array (1 .. Batch_Pages) of Mem.Page_Table.Cursor;
      Count : Natural := 0;

      procedure Try_Page
        (Position : Mem.Page_Table.Cursor;
         Taken    : out Boolean);

      function Window (Index : Natural) return System.Address
      is (Batch_Window (Batch_Window'First
                        + System.Storage_Elements.Storage_Offset (Index)
                        * Rose.Limits.Page_Size)
          'Address);
      --  Where page Index of the batch goes, from 0 for the header.

      --------------
      -- Try_Page --
      --------------

      procedure Try_Page
        (Position : Mem.Page_Table.Cursor;
         Taken    : out Boolean)
      is
         use type Mem.Page_Table.Cursor;
      begin
         Taken := False;

         if not Is_Candidate (Position) then
            return;
         end if;

         for I in 1 .. Count loop
            if Batch (I) = Position then
               return;
            end if;
         end loop;

         --  Unmapped first, so that the process can't change the page
         --  while it is written. A page lent to a call is refused, and
         --  passed over (#972).

         Mem.Calls.Unmap
           (Process  =>
              Mem.Processes.Process_Object_Id
                (Mem.Page_Table.Process (Position)),
            Virtual  => Mem.Page_Table.Virtual_Address (Position),
            Unmapped => Taken);
      end Try_Page;

      Position : Mem.Page_Table.Cursor;
      First    : Rose.Words.Word_32;

   begin
      Success := False;

      --  Nothing here writes to the console, as for Keep_Reserve.

      if not Has_Room then
         return;
      end if;

      --  Nothing is paged out into the log's reserve, which is kept for
      --  checkpoints and cleaning: once the log is that low, changed
      --  pages stay in memory until a checkpoint saves them, so that one
      --  always fits, and commits, and the log can be freed (#1029).

      if Mem.Page_Log.Free_Segments
        < Rose.Limits.Log_Reserve_Segments + 1
      then
         Stopped := True;
         return;
      end if;

      while Count < Batch_Pages loop
         Mem.Page_Table.Sweep_Changed_Pages (Try_Page'Access, Position);
         exit when not Mem.Page_Table.Has_Element (Position);
         Count := Count + 1;
         Batch (Count) := Position;
      end loop;

      if Count = 0 then
         return;
      end if;

      --  Field by field: a whole-page aggregate would be built on mem's
      --  one-page stack.

      Batch_Header.Magic := Rose.Checkpoints.Header_Page_Magic;
      for Element of Batch_Header.Pages loop
         Element := (others => <>);
      end loop;
      Batch_Header.Flags := Rose.Checkpoints.Is_Last_Header_Page;
      Batch_Header.Count := Rose.Words.Word_32 (Count);
      for I in 1 .. Count loop
         Batch_Header.Pages (Rose.Words.Word_32 (I)) :=
           (Process =>
              Rose.Words.Word_16 (Mem.Page_Table.Process (Batch (I))),
            Page    => Mem.Page_Table.Virtual_Address (Batch (I)));
         Mem.Calls.Load_Page
           (Mem.Page_Table.Physical_Address (Batch (I)), Window (I));
      end loop;

      Mem.Page_Log.Append_Batch (Window (0), Count + 1, First);

      for I in 1 .. Count loop
         Mem.Calls.Unload_Page
           (Mem.Page_Table.Physical_Address (Batch (I)), Window (I));
      end loop;

      if First = 0 then

         --  The pages are still changed, and in the dirty page list, so
         --  they are mapped again read only: a write makes them writable
         --  again, as after a checkpoint.

         Stopped := True;
         for Item of Batch (1 .. Count) loop
            Mem.Calls.Map
              (Process    =>
                 Mem.Processes.Process_Object_Id
                   (Mem.Page_Table.Process (Item)),
               Physical   => Mem.Page_Table.Physical_Address (Item),
               Virtual    => Mem.Page_Table.Virtual_Address (Item),
               Readable   => Mem.Page_Table.Is_Readable (Item),
               Writeable  => False,
               Executable => Mem.Page_Table.Is_Executable (Item));
            Mem.Page_Table.Set_Read_Only (Item);
         end loop;
         return;
      end if;

      --  Page I of the batch is at First + I - 1: the listing at 0
      --  isn't written.

      for I in 1 .. Count loop
         declare
            Item     : constant Mem.Page_Table.Cursor := Batch (I);
            Index    : constant Rose.Words.Word_32 := Rose.Words.Word_32 (I);
            Physical : constant Rose.Addresses.Physical_Page_Address :=
                         Mem.Page_Table.Physical_Address (Item);
         begin
            Mem.Change_Table.Add
              (Process  => Mem.Page_Table.Process (Item),
               Page     => Mem.Page_Table.Virtual_Address (Item),
               Log_Page => First + Index - 1);
            Mem.Page_Table.Delete (Item);
            Mem.Physical_Map.Deallocate_Page (Physical);
         end;
      end loop;

      Success := True;
   end Write_Changed_Pages;

end Mem.Virtual_Map;
