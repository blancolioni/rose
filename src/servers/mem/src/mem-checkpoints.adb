with System.Storage_Elements;

with Rose.Addresses;
with Rose.Checkpoints;
with Rose.Console_IO;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Mem.Calls;
with Mem.Cleaning;
with Mem.Log_Index;
with Mem.Page_Log;
with Mem.Page_Table;
with Mem.Processes;
with Mem.Segment_Usage;
with Mem.Shared_Pages;
with Mem.Virtual_Map;

package body Mem.Checkpoints is

   use Rose.Checkpoints;

   Table_Page    : System.Storage_Elements.Storage_Array
                     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   --  The table pages and the shared header pages are built in this
   --  page, since each is appended before the next is built.

   Table_Header  : Mem_Table_Header
     with Import, Address => Table_Page'Address;
   Process_Entry : Mem_Process_Record
     with Import, Address => Table_Page'Address;
   Shared_Header : Shared_Header_Page
     with Import, Address => Table_Page'Address;

   type Save_Page is new System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;

   Save_Buffer : Save_Page;
   --  The kernel copies each saved page here, as it was when the
   --  checkpoint started (ADR 0030, section 4).

   Written : Mem.Calls.Written_Pages
     (1 .. Rose.Limits.Checkpoint_Written_Pages);
   --  The pages that processes wrote during the checkpoint, from the
   --  kernel. Neither is on the stack, which is small.

   Batch : Mem.Page_Log.Batch_Map;
   --  Where the pages of the checkpoint's batch went, in the order they
   --  were appended, for the index (Mem.Log_Index.Write_Index).

   Next_Tag : Log_Tag;
   --  The tag of the next page that the checkpoint appends (ADR 0064,
   --  section 2). The pages are appended through procedures that take
   --  only the page, such as Mem.Virtual_Map.With_Page's, so the tag is
   --  set here before each.

   procedure Save_Page_Contents
     (Physical      : Rose.Addresses.Physical_Page_Address;
      Append        : not null access procedure (Buffer : System.Address);
      Fault_Waiting : out Boolean);
   --  Append Physical's contents when the checkpoint started.
   --  Fault_Waiting says that a process has a page fault that waits for
   --  mem (#1336).

   procedure End_Copies (Saved : Boolean);
   --  End the kernel's copies, and mark the pages written during the
   --  checkpoint as changed, so that the next checkpoint saves them (ADR
   --  0030, section 5).

   procedure Write_Tables
     (Append       : not null access procedure (Buffer : System.Address);
      Serve_Faults : not null access procedure;
      Has_Shared   : Boolean);
   --  Append the memory server's table pages.  Has_Shared says that the
   --  pages of shared segments follow them. Serve_Faults is called after
   --  each process's page (#2255).

   procedure Write_Shared_Pages
     (Append       : not null access procedure (Buffer : System.Address);
      Serve_Faults : not null access procedure);
   --  Append the shared header pages, and the shared pages they list as
   --  saved (ADR 0025). Serve_Faults is called after a page if a fault
   --  waits (#2255).

   ----------------
   -- Checkpoint --
   ----------------

   procedure Checkpoint
     (Serve_Faults : not null access procedure)
   is

      use type Rose.Words.Word_32;

      Failed      : Boolean := False;
      --  An append failed, or the batch's pages were in more runs of
      --  log pages than Batch has room for.

      procedure Append (Buffer : System.Address);

      procedure Append_Batch_Page (Buffer : System.Address);
      --  Append a page of the batch, and add its log page to Batch,
      --  since Mem.Log_Index finds each page's log page by its place in
      --  the batch.

      procedure Write_Page (Position : Mem.Page_Table.Cursor);

      ------------
      -- Append --
      ------------

      procedure Append (Buffer : System.Address) is
      begin
         if not Failed and then Mem.Page_Log.Append (Buffer, Next_Tag) = 0
         then
            Failed := True;
         end if;
      end Append;

      -----------------------
      -- Append_Batch_Page --
      -----------------------

      procedure Append_Batch_Page (Buffer : System.Address) is
         Log_Page : Rose.Words.Word_32;
         Success  : Boolean;
      begin
         if Failed then
            return;
         end if;

         Log_Page := Mem.Page_Log.Append (Buffer, Next_Tag);

         if Log_Page = 0 then
            Failed := True;
         else
            Mem.Page_Log.Add (Batch, Log_Page, Success);
            Failed := not Success;
         end if;
      end Append_Batch_Page;

      ----------------
      -- Write_Page --
      ----------------

      procedure Write_Page (Position : Mem.Page_Table.Cursor) is
         Physical : constant Rose.Addresses.Physical_Page_Address :=
                      Mem.Page_Table.Physical_Address (Position);
         Fault_Waiting : Boolean;
      begin
         --  A shared page is saved once, by its store page, however many
         --  processes have written it (Write_Shared_Pages).

         if Mem.Shared_Pages.Is_Shared (Physical) then
            Mem.Page_Table.Set_Read_Only (Position);

         --  A page whose frame was filled since the checkpoint started
         --  isn't in it: the kernel's tables are from the start. The next
         --  checkpoint saves it (ADR 0030, section 1).

         elsif not Mem.Calls.In_Checkpoint (Physical) then
            Mem.Page_Table.Set_Next_Checkpoint (Position, True);
         else
            Mem.Page_Table.Set_Next_Checkpoint (Position, False);
            Mem.Page_Table.Set_Read_Only (Position);
            Next_Tag :=
              (Kind  => Tag_Process_Page,
               Owner =>
                 Rose.Words.Word_32 (Mem.Page_Table.Process (Position)),
               Item  =>
                 Rose.Words.Word_64
                   (Mem.Page_Table.Virtual_Address (Position)));
            Save_Page_Contents
              (Physical, Append_Batch_Page'Access, Fault_Waiting);

            --  A process that faults now would wait until mem's part is
            --  done, seconds when there are many pages, so its fault is
            --  served before the next page (ADR 0030, section 7, as
            --  amended by #1336).

            if Fault_Waiting then
               Serve_Faults.all;
            end if;
         end if;
      end Write_Page;

      Has_Shared : constant Boolean := Mem.Shared_Pages.Has_Checkpoint_Pages;
      Index_Written : Boolean;

   begin

      if not Mem.Page_Log.Is_Available then
         Rose.Console_IO.Put_Line
           ("mem: checkpoint: no Page_Log; nothing saved");
         End_Copies (Saved => False);
         return;
      end if;

      --  The batch of changed pages comes first, then the index pages
      --  that name them, then the tables, which name the processes that
      --  the tags of the pages refer to by the memory server's ids, and
      --  their index directories (ADR 0028, section 4; ADR 0064,
      --  section 2).

      Mem.Page_Log.Clear (Batch);
      Mem.Page_Table.Iterate_Dirty_Pages (Write_Page'Access);

      if not Failed then
         Mem.Log_Index.Write_Index (Batch, Serve_Faults, Index_Written);
         Failed := not Index_Written;
      end if;

      if not Failed then
         Write_Tables (Append'Access, Serve_Faults, Has_Shared);
      end if;

      if not Failed and then Has_Shared then
         Write_Shared_Pages (Append'Access, Serve_Faults);
      end if;

      --  A failed checkpoint's pages are dropped from the log, so the
      --  pages it saved are still dirty, and the index it wrote is not
      --  used (ADR 0028, section 11). The log server has already failed
      --  the checkpoint if an append did, but not if the batch's pages
      --  went astray.
      --
      --  There is no message here.  The console may be waiting on a
      --  process that checkpoint mode has blocked, and the checkpoint is
      --  waiting on mem (#971).  The log server reports the failure when
      --  the checkpoint commits.

      if Failed then
         Mem.Page_Log.Fail_Checkpoint;
         Mem.Log_Index.End_Checkpoint (Committed => False);
      else
         Mem.Cleaning.Free_Cleaned;
         Mem.Log_Index.End_Checkpoint (Committed => True);
         Mem.Page_Table.Clear_Dirty_Pages;
         if Has_Shared then
            Mem.Shared_Pages.Clear_Checkpoint_Pages;
         end if;
      end if;

      --  After the dirty pages are cleared, so that the pages written
      --  during the checkpoint stay changed. In the same request, so
      --  that they are in mem's tables before it handles a fault or a
      --  page-out (ADR 0030, section 5).

      End_Copies (Saved => not Failed);
   end Checkpoint;

   ----------------
   -- End_Copies --
   ----------------

   procedure End_Copies (Saved : Boolean) is
      Last : Natural;
   begin
      if not Mem.Calls.Has_Page_Copies then
         return;
      end if;

      Mem.Calls.End_Page_Copies (Saved, Written, Last);

      for Item of Written (1 .. Last) loop
         declare
            Pid : constant Mem.Process_Id :=
                    Mem.Processes.Get_Process_Id (Item.Process);
         begin
            if Pid /= Mem.Null_Process_Id then
               declare
                  Position : constant Mem.Page_Table.Cursor :=
                               Mem.Page_Table.Find (Pid, Item.Page);
               begin
                  if Mem.Page_Table.Has_Element (Position) then
                     Mem.Page_Table.Set_Written (Position);
                     Mem.Shared_Pages.Set_Modified
                       (Mem.Page_Table.Physical_Address (Position));
                  end if;
               end;
            end if;
         end;
      end loop;
   end End_Copies;

   ------------------------
   -- Save_Page_Contents --
   ------------------------

   procedure Save_Page_Contents
     (Physical      : Rose.Addresses.Physical_Page_Address;
      Append        : not null access procedure (Buffer : System.Address);
      Fault_Waiting : out Boolean)
   is
   begin
      if Mem.Calls.Has_Page_Copies then
         Mem.Calls.Copy_Saved_Page
           (Physical, Save_Buffer'Address, Fault_Waiting);
         Append (Save_Buffer'Address);
      else
         Fault_Waiting := False;
         Mem.Virtual_Map.With_Page (Physical, Append);
      end if;
   end Save_Page_Contents;

   ------------------------
   -- Write_Shared_Pages --
   ------------------------

   procedure Write_Shared_Pages
     (Append       : not null access procedure (Buffer : System.Address);
      Serve_Faults : not null access procedure)
   is
      use type Rose.Words.Word_32;

      procedure Reset_Header;

      procedure Add_Reference
        (Page  : Rose.Objects.Page_Object_Id;
         Flags : Rose.Words.Word_32);

      procedure Add_Released (Page : Rose.Objects.Page_Object_Id);

      procedure Add_Saved
        (Page     : Rose.Objects.Page_Object_Id;
         Physical : Rose.Addresses.Physical_Page_Address);

      procedure Write_Page
        (Page     : Rose.Objects.Page_Object_Id;
         Physical : Rose.Addresses.Physical_Page_Address);

      -------------------
      -- Add_Reference --
      -------------------

      procedure Add_Reference
        (Page  : Rose.Objects.Page_Object_Id;
         Flags : Rose.Words.Word_32)
      is
      begin
         if Shared_Header.Count = Max_Shared_References then
            Next_Tag := (Kind => Tag_Listing, Owner => 0, Item => 0);
            Append (Shared_Header'Address);
            Reset_Header;
         end if;

         Shared_Header.Count := Shared_Header.Count + 1;
         Shared_Header.Pages (Shared_Header.Count) :=
           (Page => Rose.Words.Word_64 (Page), Flags => Flags);
      end Add_Reference;

      ------------------
      -- Add_Released --
      ------------------

      procedure Add_Released (Page : Rose.Objects.Page_Object_Id) is
      begin
         Add_Reference (Page, Shared_Page_Released);
      end Add_Released;

      ---------------
      -- Add_Saved --
      ---------------

      procedure Add_Saved
        (Page     : Rose.Objects.Page_Object_Id;
         Physical : Rose.Addresses.Physical_Page_Address)
      is
         pragma Unreferenced (Physical);
      begin
         Add_Reference (Page, Shared_Page_Saved);
      end Add_Saved;

      ------------------
      -- Reset_Header --
      ------------------

      procedure Reset_Header is
      begin
         Table_Page := (others => 0);
         Shared_Header.Magic := Shared_Header_Magic;
      end Reset_Header;

      ----------------
      -- Write_Page --
      ----------------

      procedure Write_Page
        (Page     : Rose.Objects.Page_Object_Id;
         Physical : Rose.Addresses.Physical_Page_Address)
      is
         Fault_Waiting : Boolean;
      begin
         Next_Tag :=
           (Kind  => Tag_Shared_Page,
            Owner => 0,
            Item  => Rose.Words.Word_64 (Page));
         Save_Page_Contents (Physical, Append, Fault_Waiting);

         --  As between the private pages. A fault on a shared page is
         --  held, and serving another neither adds nor drops a shared
         --  page, so the list that the header gave doesn't change (ADR
         --  0030, section 7, as amended by #2255).

         if Fault_Waiting then
            Serve_Faults.all;
         end if;
      end Write_Page;

   begin
      Reset_Header;

      --  The released pages first: a page that was released and then
      --  mapped and written again is saved too, and a restore takes the
      --  last that it reads.

      Mem.Shared_Pages.Iterate_Released (Add_Released'Access);
      Mem.Shared_Pages.Iterate_Unsaved (Add_Saved'Access);

      Shared_Header.Flags := Is_Last_Header_Page;
      Next_Tag := (Kind => Tag_Listing, Owner => 0, Item => 0);
      Append (Shared_Header'Address);

      Mem.Shared_Pages.Iterate_Unsaved (Write_Page'Access);
   end Write_Shared_Pages;

   ------------------
   -- Write_Tables --
   ------------------

   procedure Write_Tables
     (Append       : not null access procedure (Buffer : System.Address);
      Serve_Faults : not null access procedure;
      Has_Shared   : Boolean)
   is
      use type Rose.Words.Word_32;
      Count : Natural := 0;

      procedure Count_Process (Pid : Mem.Process_Id);
      procedure Write_Process (Pid : Mem.Process_Id);

      -------------------
      -- Count_Process --
      -------------------

      procedure Count_Process (Pid : Mem.Process_Id) is
         pragma Unreferenced (Pid);
      begin
         Count := Count + 1;
      end Count_Process;

      -------------------
      -- Write_Process --
      -------------------

      procedure Write_Process (Pid : Mem.Process_Id) is
      begin
         Table_Page := (others => 0);
         Mem.Processes.Save_Process (Pid, Process_Entry);
         Append (Table_Page'Address);

         --  Serving a fault ends no process and starts none, so the
         --  count in the header stays right (#2255).

         Serve_Faults.all;
      end Write_Process;

   begin
      Mem.Processes.Iterate_Saved_Processes (Count_Process'Access);

      Next_Tag := (Kind => Tag_Tables, Owner => Tables_Of_Mem, Item => 0);
      Table_Page := (others => 0);
      Table_Header.Magic := Mem_Table_Magic;
      Table_Header.Version := Mem_Table_Version;
      Table_Header.Page_Count :=
        Rose.Words.Word_32 (Count + 1 + Mem.Segment_Usage.Page_Count);
      Table_Header.Process_Count := Rose.Words.Word_32 (Count);
      Table_Header.Flags :=
        Mem_Has_Index
          or (if Has_Shared then Mem_Has_Shared_Pages else 0);
      Table_Header.Segment_Count :=
        Rose.Words.Word_32 (Mem.Segment_Usage.Segment_Count);
      Table_Header.Usage_Pages :=
        Rose.Words.Word_32 (Mem.Segment_Usage.Page_Count);
      Table_Header.Stamped := Mem.Segment_Usage.Stamped;
      Append (Table_Page'Address);

      Mem.Processes.Iterate_Saved_Processes (Write_Process'Access);

      --  The table of segment usage, as it is once this entry commits
      --  (ADR 0064, section 5).

      for Index in 1 .. Mem.Segment_Usage.Page_Count loop
         Mem.Segment_Usage.Save_Page (Index, Table_Page'Address);
         Append (Table_Page'Address);
      end loop;
   end Write_Tables;

end Mem.Checkpoints;
