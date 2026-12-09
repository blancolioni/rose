with System.Address_To_Access_Conversions;
with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Console_IO;
with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls;

with Rose.Interfaces.Checkpoints.Log_Reader.Client;
with Rose.Interfaces.Checkpoints.Memory_Restore.Client;
with Rose.Interfaces.Storage.Region.Client.Conversions;
with Rose.Interfaces.Storage.Region_Access.Client;
with Rose.Interfaces.Checkpoints.Storage_Checkpoint.Client;

with Restore.Entries;
with Restore.Heap;

package body Restore.Checkpoints is

   package Entries renames Standard.Restore.Entries;
   package Heap renames Standard.Restore.Heap;
   --  The procedure Restore hides the package of the same name here.

   use System.Storage_Elements;
   use Rose.Interfaces.Checkpoints.Log_Reader.Client;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;
   use type Rose.Capabilities.Capability;

   Page_Size : constant := Rose.Limits.Page_Size;

   Page : Storage_Array (1 .. Page_Size)
     with Alignment => Page_Size;
   --  Read_Page returns its page here, in the invocation buffer.

   Kernel_Header : Rose.Checkpoints.Kernel_Table_Header
     with Import, Address => Page'Address;
   Store_Header  : Rose.Checkpoints.Store_Table_Header
     with Import, Address => Page'Address;
   Region_Table  : Rose.Checkpoints.Region_Page
     with Import, Address => Page'Address;
   Mem_Process   : Rose.Checkpoints.Mem_Process_Record
     with Import, Address => Page'Address;
   Header        : Rose.Checkpoints.Header_Page
     with Import, Address => Page'Address;
   Shared_Header : Rose.Checkpoints.Shared_Header_Page
     with Import, Address => Page'Address;

   Send_Page : Storage_Array (1 .. Page_Size)
     with Alignment => Page_Size;
   --  A page to send: sending from the invocation buffer would clear it
   --  first.

   Record_Buffer : Storage_Array
     (1 .. Rose.Checkpoints.Max_Record_Pages * Page_Size)
     with Alignment => Page_Size;
   --  The derivation records, for the kernel.

   Max_Process_Pages : constant := 8;

   Process_Pages : Storage_Array (1 .. Max_Process_Pages * Page_Size)
     with Alignment => Page_Size;
   Process_Item  : Rose.Checkpoints.Process_Record
     with Import, Address => Process_Pages'Address;
   --  A process record page and its cap pages, for the kernel.

   type Restored_Process is
      record
         Oid     : Rose.Words.Word_64;
         Process : Rose.Capabilities.Capability;
         Mem_Pid : Rose.Words.Word_32;
         Name    : String (1 .. 16);
         Buffer_First : Rose.Words.Word;
         Buffer_Count : Natural;
      end record;
   --  Process is the restored process's Kernel_Process interface, and
   --  Name its name in the checkpoint. Buffer_First and Buffer_Count are
   --  the virtual pages of the buffer it was sending in a call still in
   --  progress, if any.

   Max_Buffer_Pages : constant := 64;
   --  More pages than any buffer the kernel maps into a server, so that
   --  a bad record can't ask for millions of them.

   type Restored_Array is
     array (1 .. Rose.Checkpoints.Max_Saved_Processes) of Restored_Process;

   package Restored_Pointers is
     new System.Address_To_Access_Conversions (Restored_Array);

   Restored       : Restored_Pointers.Object_Pointer;
   Restored_Count : Natural := 0;
   --  The processes restored so far. Restored is in the heap, with room
   --  for the processes in the checkpoint's kernel tables and no more
   --  (#1467).

   function Find_Restored (Oid : Rose.Words.Word_64) return Natural;
   --  The index in Restored of the process Oid, or zero.

   type Entry_Process is
      record
         Mem_Pid : Rose.Words.Word_32;
         Oid     : Rose.Words.Word_64;
      end record;

   type Entry_Array is
     array (1 .. Rose.Checkpoints.Max_Saved_Processes) of Entry_Process;

   package Entry_Pointers is
     new System.Address_To_Access_Conversions (Entry_Array);

   Entry_Processes     : Entry_Pointers.Object_Pointer;
   Entry_Process_Count : Natural := 0;
   --  The memory server's processes in the entry being read.
   --  Entry_Processes is in the heap after Restored, from Entry_Mark, and
   --  each entry's table replaces the one before (#1467).

   Entry_Mark : Heap.Mark;

   type Page_Source is
      record
         Oid      : Rose.Words.Word_64;
         Page     : Rose.Words.Word_32;
         Location : Rose.Words.Word_64;
         Index    : Positive;
      end record;
   --  The newest saved contents of virtual page Page of process Oid are
   --  page Index of the entry at Location.  Pages are named by object
   --  id, which is never used again, not by the memory server's process
   --  id, which can be.

   Max_Sources  : constant := 4096;
   Sources      : array (1 .. Max_Sources) of Page_Source;
   Source_Count : Natural := 0;

   type Page_Reference is
      record
         Mem_Pid : Rose.Words.Word_32;
         Page    : Rose.Words.Word_32;
      end record;

   Max_References  : constant := 4096;
   References      : array (1 .. Max_References) of Page_Reference;
   Reference_Count : Natural := 0;
   --  The pages listed in the header pages of the batch being read.

   type Shared_Source is
      record
         Page     : Rose.Words.Word_64;
         Location : Rose.Words.Word_64;
         Index    : Natural;
      end record;
   --  The newest saved contents of the shared store page Page are page
   --  Index of the entry at Location. A page whose newest record is
   --  released has no source: the memory server wrote it back to its
   --  region, which has its contents (ADR 0025). Released pages are never
   --  kept, so the table holds only the pages that the restore loads, and
   --  not every page that windows' buffers have had since the log was
   --  cleaned (#1368).

   Shared_Sources      : array (1 .. Max_Sources) of Shared_Source;
   Shared_Source_Count : Natural := 0;

   Too_Many_Shared : Boolean := False;
   --  True if the entries save more shared pages than Shared_Sources
   --  holds.

   function Read
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Index    : Positive)
      return Boolean;
   --  Read page Index of the entry at Location into Page.

   procedure Add_Batch_Pages
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      First    : Positive;
      Success  : out Boolean);
   --  Record the pages of the batch whose first header page is page First
   --  of the entry at Location in Sources, as the newest contents of
   --  those pages so far.

   procedure Add_Entry_Pages
     (Reader        : Log_Reader_Client;
      Location      : Rose.Words.Word_64;
      Private_Pages : Boolean;
      Success       : out Boolean);
   --  Record the pages saved in the entry at Location in Sources and
   --  Shared_Sources, as the newest contents of those pages so far. The
   --  pages of the batches are left out unless Private_Pages is True: a
   --  checkpoint with an index doesn't need them (ADR 0028, section 9).

   procedure Fail (Message : String);

   procedure Fail_Process (Name : String; Message : String);
   --  Like Fail, for a failure of the process Name, whose name comes
   --  before Message (#1410).

   procedure Put_Process (Name : String);
   --  Start a message about the failure of the process Name: write
   --  "restore: " and Name, without the spaces or NULs that pad it, and
   --  ": ". The caller writes the rest of the line.

   ---------------------
   -- Add_Batch_Pages --
   ---------------------

   procedure Add_Batch_Pages
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      First    : Positive;
      Success  : out Boolean)
   is
      use type Rose.Checkpoints.Header_Page_Flags;
      Index : Positive := First;
   begin
      Success := False;

      --  The header pages, then the pages they list, in order.

      Reference_Count := 0;
      loop
         if not Read (Reader, Location, Index) then
            return;
         end if;
         for I in 1 .. Header.Count loop
            if Reference_Count = Max_References then
               return;
            end if;
            Reference_Count := Reference_Count + 1;
            References (Reference_Count) :=
              (Rose.Words.Word_32 (Header.Pages (I).Process),
               Rose.Words.Word_32 (Header.Pages (I).Page));
         end loop;
         Index := Index + 1;
         exit when
           (Header.Flags and Rose.Checkpoints.Is_Last_Header_Page) /= 0;
      end loop;

      for I in 1 .. Reference_Count loop
         declare
            Ref : Page_Reference renames References (I);
            Oid : Rose.Words.Word_64 := 0;
            Found : Boolean := False;
         begin
            for P of Entry_Processes (1 .. Entry_Process_Count) loop
               if P.Mem_Pid = Ref.Mem_Pid then
                  Oid := P.Oid;
               end if;
            end loop;

            if Oid /= 0 then
               for Source of Sources (1 .. Source_Count) loop
                  if Source.Oid = Oid and then Source.Page = Ref.Page then
                     Source.Location := Location;
                     Source.Index := Index + I - 1;
                     Found := True;
                  end if;
               end loop;

               if not Found then
                  if Source_Count = Max_Sources then
                     return;
                  end if;
                  Source_Count := Source_Count + 1;
                  Sources (Source_Count) :=
                    (Oid, Ref.Page, Location, Index + I - 1);
               end if;
            end if;
         end;
      end loop;

      Success := True;
   end Add_Batch_Pages;

   ---------------------
   -- Add_Entry_Pages --
   ---------------------

   procedure Add_Entry_Pages
     (Reader        : Log_Reader_Client;
      Location      : Rose.Words.Word_64;
      Private_Pages : Boolean;
      Success       : out Boolean)
   is
      use type Rose.Checkpoints.Header_Page_Flags;
      use type Entries.Layout_Status;
      use type Entries.Section_Kind;
      Layout : Entries.Entry_Layout;
      Status : Entries.Layout_Status;
      Index  : Positive;

      function Add_Sections (First : Positive; Last : Natural) return Boolean;
      --  Add the pages of the batches from page First to page Last, and
      --  skip the index sections there.

      ------------------
      -- Add_Sections --
      ------------------

      function Add_Sections (First : Positive; Last : Natural) return Boolean
      is
         Section : Positive := First;
      begin
         while Section <= Last loop
            declare
               Kind  : Entries.Section_Kind;
               Size  : Natural;
               Added : Boolean;
            begin
               Entries.Section_Size
                 (Reader, Location, Section, Last, Kind, Size, Status);
               if Status /= Entries.Found then
                  return False;
               end if;
               if Kind = Entries.Memory_Batch then
                  Add_Batch_Pages (Reader, Location, Section, Added);
                  if not Added then
                     return False;
                  end if;
               end if;
               Section := Section + Size;
            end;
         end loop;
         return True;
      end Add_Sections;

   begin
      Success := False;

      Entries.Find_Layout (Reader, Location, Layout, Status);
      if Status /= Entries.Found then
         return;
      end if;

      --  Which object each of the memory server's ids meant in this
      --  entry: one page each after the header page.

      declare
         Count    : constant Natural := Natural'Max (Layout.Mem_Pages, 1) - 1;
         Table    : System.Address;
         Reserved : Boolean;
      begin
         if Count > Rose.Checkpoints.Max_Saved_Processes then
            Fail ("an entry has too many of the memory server's processes");
            return;
         end if;

         Heap.Release (Entry_Mark);
         Heap.Reserve
           (Count * (Entry_Array'Component_Size / System.Storage_Unit),
            Table, Reserved);
         if not Reserved then
            Fail ("no room in the heap for an entry's processes");
            return;
         end if;
         Entry_Processes := Entry_Pointers.To_Pointer (Table);
      end;

      Entry_Process_Count := 0;
      for I in 1 .. Layout.Mem_Pages - 1 loop
         if not Read (Reader, Location, Layout.Mem_First + I) then
            return;
         end if;
         Entry_Process_Count := Entry_Process_Count + 1;
         Entry_Processes (Entry_Process_Count) :=
           (Mem_Process.Mem_Pid, Mem_Process.Oid);
      end loop;

      --  Each batch, in order, so that a page's last copy wins: those
      --  paged out before the kernel's tables, then the checkpoint's own
      --  after the storage server's. Index sections are skipped: a
      --  restore reads pages from the batches.

      if Private_Pages
        and then
          (not Add_Sections (1, Layout.Kernel_First - 1)
           or else not Add_Sections
             (Layout.Batch_First, Layout.Mem_First - 1))
      then
         return;
      end if;

      --  The pages of shared segments, after the memory server's tables:
      --  their header pages, then the pages they list as saved. The header
      --  pages are read twice: first to find where the saved pages start,
      --  then to record each page in the order they list them, so that the
      --  last record of a page wins. Nothing is kept per reference, so an
      --  entry can list any number of them (#1368).

      if Layout.Has_Shared then
         declare
            Header_Count : Natural := 0;
         begin
            loop
               if not Read
                 (Reader, Location, Layout.Shared_First + Header_Count)
                 or else Shared_Header.Magic
                   /= Rose.Checkpoints.Shared_Header_Magic
               then
                  return;
               end if;
               Header_Count := Header_Count + 1;
               exit when (Shared_Header.Flags
                          and Rose.Checkpoints.Is_Last_Header_Page) /= 0;
            end loop;

            Index := Layout.Shared_First + Header_Count;

            for Header_Index in 0 .. Header_Count - 1 loop
               if not Read
                 (Reader, Location, Layout.Shared_First + Header_Index)
               then
                  return;
               end if;

               for I in 1 .. Shared_Header.Count loop
                  declare
                     Page  : constant Rose.Words.Word_64 :=
                               Shared_Header.Pages (I).Page;
                     Saved : constant Boolean :=
                               Shared_Header.Pages (I).Flags
                                 = Rose.Checkpoints.Shared_Page_Saved;
                     Found : Natural := 0;
                  begin
                     for Source in 1 .. Shared_Source_Count loop
                        if Shared_Sources (Source).Page = Page then
                           Found := Source;
                           exit;
                        end if;
                     end loop;

                     if Saved then
                        if Found = 0 then
                           if Shared_Source_Count = Max_Sources then
                              Too_Many_Shared := True;
                              return;
                           end if;
                           Shared_Source_Count := Shared_Source_Count + 1;
                           Found := Shared_Source_Count;
                        end if;
                        Shared_Sources (Found) := (Page, Location, Index);
                        Index := Index + 1;

                     --  A released page's region has its contents: an
                     --  older entry's copy is dropped, by moving the last
                     --  source into its place.

                     elsif Found /= 0 then
                        Shared_Sources (Found) :=
                          Shared_Sources (Shared_Source_Count);
                        Shared_Source_Count := Shared_Source_Count - 1;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end if;

      Success := True;
   end Add_Entry_Pages;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Rose.Console_IO.Put ("restore: ");
      Rose.Console_IO.Put_Line (Message);
   end Fail;

   ------------------
   -- Fail_Process --
   ------------------

   procedure Fail_Process (Name : String; Message : String) is
   begin
      Put_Process (Name);
      Rose.Console_IO.Put_Line (Message);
   end Fail_Process;

   -------------------
   -- Find_Endpoint --
   -------------------

   function Find_Endpoint
     (Index        : Positive;
      Interface_Id : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      use type Rose.Objects.Endpoint_Id;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Restored_Endpoint_Cap = Rose.Capabilities.Null_Capability
        or else Index > Restored_Count
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Restored_Endpoint_Cap);
      Rose.Invocation.Send_Object_Id
        (Params, Rose.Objects.Object_Id (Restored (Index).Oid));
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word (Interface_Id mod 2 ** 32));
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word (Interface_Id / 2 ** 32));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return Params.Caps (0);
      end if;
      return Rose.Capabilities.Null_Capability;
   end Find_Endpoint;

   -------------------
   -- Find_Restored --
   -------------------

   function Find_Restored (Oid : Rose.Words.Word_64) return Natural is
   begin
      for I in 1 .. Restored_Count loop
         if Restored (I).Oid = Oid then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Restored;

   -----------------
   -- Find_Server --
   -----------------

   function Find_Server
     (Interface_Id : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
   begin
      for Index in 1 .. Restored_Count loop
         declare
            Cap : constant Rose.Capabilities.Capability :=
              Find_Endpoint (Index, Interface_Id);
         begin
            if Cap /= Rose.Capabilities.Null_Capability then
               return Cap;
            end if;
         end;
      end loop;

      return Rose.Capabilities.Null_Capability;
   end Find_Server;

   -----------------------
   -- Get_Restored_Name --
   -----------------------

   procedure Get_Restored_Name
     (Index : Positive;
      Name  : out String;
      Last  : out Natural)
   is
   begin
      Last := Name'First - 1;
      if Index > Restored_Count then
         return;
      end if;

      for Ch of Restored (Index).Name loop
         exit when Ch = ' ' or else Ch = Character'Val (0)
           or else Last = Name'Last;
         Last := Last + 1;
         Name (Last) := Ch;
      end loop;
   end Get_Restored_Name;

   -----------------
   -- Put_Process --
   -----------------

   procedure Put_Process (Name : String) is
      Last : Natural := Name'Last;
   begin
      while Last >= Name'First
        and then (Name (Last) = ' ' or else Name (Last) = Character'Val (0))
      loop
         Last := Last - 1;
      end loop;

      Rose.Console_IO.Put ("restore: ");
      Rose.Console_IO.Put (Name (Name'First .. Last));
      Rose.Console_IO.Put (": ");
   end Put_Process;

   ----------
   -- Read --
   ----------

   function Read
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Index    : Positive)
      return Boolean
   is
   begin
      Read_Page (Reader, Location, Index, Page);
      return not Has_Error;
   end Read;

   -------------
   -- Restore --
   -------------

   Saved_Interrupts : Rose.Checkpoints.Saved_Interrupt_Array;
   --  Restore's copy of the saved interrupts, here rather than on the
   --  stack, which is a page in the boot servers (#1004).

   procedure Restore
     (Reader_Cap : Rose.Capabilities.Capability;
      Checkpoint : Rose.Words.Word_64;
      Success    : out Boolean)
   is
      use Rose.Interfaces.Checkpoints.Memory_Restore.Client;
      use Rose.Interfaces.Checkpoints.Storage_Checkpoint.Client;
      use type Entries.Layout_Status;
      Reader          : Log_Reader_Client;
      Store           : Storage_Checkpoint_Client;
      Mem             : Memory_Restore_Client;
      Layout          : Entries.Entry_Layout;
      Status          : Entries.Layout_Status;
      Kernel_Pages    : Natural;
      Store_Pages     : Natural;
      Base            : Natural;
      --  The page before the kernel's tables: batches paged out between
      --  checkpoints come first (ADR 0028).
      Interrupts      : Rose.Checkpoints.Saved_Interrupt_Array
        renames Saved_Interrupts;
      Interrupt_Count : Natural;
      Process_Count   : Natural;
      Record_Pages    : Natural;
      Record_Count    : Natural;
      Next_Object_Id  : Rose.Objects.Object_Id;
      Restored_Pages  : Natural := 0;
      Shared_Pages    : Natural := 0;
      Buffer_Pages    : Natural := 0;
   begin
      Success := False;
      Restored_Count := 0;
      Source_Count := 0;
      Shared_Source_Count := 0;

      Open (Reader, Reader_Cap);
      Open (Store, Store_Restore_Cap);
      Open (Mem, Memory_Restore_Cap);

      Rose.System_Calls.Use_Buffer (Page'Address, Page'Length);

      Entries.Find_Layout (Reader, Checkpoint, Layout, Status);
      if Status /= Entries.Found then
         Fail ("cannot read the checkpoint's tables");
         Rose.System_Calls.Use_Buffer (System.Null_Address, 0);
         return;
      end if;
      Kernel_Pages := Layout.Kernel_Pages;
      Store_Pages := Layout.Store_Pages;
      Base := Layout.Kernel_First - 1;

      --  The kernel's header page lists the processes and interrupts.

      if not Read (Reader, Checkpoint, Base + 1) then
         Fail ("cannot read the kernel's tables");
         return;
      end if;
      Process_Count := Natural (Kernel_Header.Process_Count);
      Interrupt_Count := Natural (Kernel_Header.Interrupt_Count);
      Interrupts := Kernel_Header.Interrupts;
      Next_Object_Id := Rose.Objects.Object_Id (Kernel_Header.Next_Object_Id);
      Record_Pages := Natural (Kernel_Header.Record_Page_Count);
      Record_Count := Natural (Kernel_Header.Record_Count);

      --  The table of restored processes is in the heap, with room for
      --  the checkpoint's processes, and each entry's table of the memory
      --  server's processes goes after it (#1467).

      if Process_Count > Rose.Checkpoints.Max_Saved_Processes then
         Fail ("the checkpoint has too many processes");
         return;
      end if;

      Heap.Release_All;

      declare
         Table    : System.Address;
         Reserved : Boolean;
      begin
         Heap.Reserve
           (Process_Count
            * (Restored_Array'Component_Size / System.Storage_Unit),
            Table, Reserved);
         if not Reserved then
            Fail ("no room in the heap for the checkpoint's processes");
            return;
         end if;
         Restored := Restored_Pointers.To_Pointer (Table);
         Entry_Mark := Heap.Current;
      end;

      --  The regions first: the memory server's segments use them.

      if not Read (Reader, Checkpoint, Base + Kernel_Pages + 1) then
         Fail ("cannot read the storage tables");
         return;
      end if;

      declare
         Region_Count : constant Natural :=
                          Natural (Store_Header.Region_Count);
         Gen_Pages    : constant Natural :=
                          Rose.Checkpoints.Store_Generation_Pages
                            (Version         => Store_Header.Version,
                             Page_Count      => Store_Header.Page_Count,
                             Region_Count    => Store_Header.Region_Count,
                             Bank_Page_Count =>
                               Store_Header.Bank_Page_Count);
         --  The pages of generations between the header and the regions
         --  (#1534), which Read_Entry checked.
      begin
         for I in 1 .. Region_Count loop
            if (I - 1) mod Rose.Checkpoints.Regions_Per_Page = 0
              and then not Read
                (Reader, Checkpoint,
                 Base + Kernel_Pages + 1 + 1 + Gen_Pages
                 + (I - 1) / Rose.Checkpoints.Regions_Per_Page)
            then
               Fail ("cannot read the storage tables");
               return;
            end if;

            declare
               Region : Rose.Checkpoints.Saved_Region renames
                          Region_Table.Regions
                            ((I - 1) mod Rose.Checkpoints.Regions_Per_Page
                             + 1);
            begin
               Restore_Region
                 (Item        => Store,
                  Index       => Natural (Region.Index),
                  Base        => Rose.Objects.Object_Id (Region.Base),
                  Bound       => Rose.Objects.Object_Id (Region.Bound),
                  Root        => Natural (Region.Root));
            end;
         end loop;

         Rose.Console_IO.Put ("restore: regions: ");
         Rose.Console_IO.Put (Region_Count);
         Rose.Console_IO.New_Line;
      end;

      --  Then the storage server is given its tables back, to read the
      --  rest of its state from them: which blocks have space on a device
      --  and which of their pages are fresh (#305).

      for I in 1 .. Store_Pages loop
         if not Read (Reader, Checkpoint, Base + Kernel_Pages + I) then
            Fail ("cannot read the storage tables");
            return;
         end if;
         Send_Page := Page;
         Restore_Table_Page (Store, I, Send_Page);
      end loop;

      --  The derivation records, which the capabilities of the processes
      --  name, so the kernel has them before it restores a process.

      if Record_Pages > 0 then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            if Record_Pages > Rose.Checkpoints.Max_Record_Pages then
               Fail ("too many derivation record pages");
               return;
            end if;

            for I in 1 .. Record_Pages loop
               if not Read (Reader, Checkpoint, Base + 1 + I) then
                  Fail ("cannot read the derivation records");
                  return;
               end if;
               Record_Buffer
                 (Storage_Offset (I - 1) * Page_Size + 1
                  .. Storage_Offset (I) * Page_Size) := Page;
            end loop;

            Rose.System_Calls.Initialize_Send
              (Params, Restore_Derivations_Cap);
            Rose.System_Calls.Send_Word
              (Params, Rose.Words.Word (Record_Count));
            Rose.System_Calls.Send_Buffer
              (Params, Storage_Count (Record_Pages) * Page_Size,
               Record_Buffer'Address, False);
            Rose.System_Calls.Invoke_Capability (Params);

            if Params.Control.Flags (Rose.Invocation.Error) then
               Fail ("the kernel cannot restore the derivation records");
               return;
            end if;
         end;
      end if;

      --  The kernel's processes, which can't run until the memory server
      --  has their pages.

      declare
         Index : Positive := Base + 2 + Record_Pages;
      begin
         for P in 1 .. Process_Count loop
            if not Read (Reader, Checkpoint, Index) then
               Rose.Console_IO.Put ("restore: cannot read process record ");
               Rose.Console_IO.Put (P);
               Rose.Console_IO.Put (" of ");
               Rose.Console_IO.Put (Process_Count);
               Rose.Console_IO.New_Line;
               return;
            end if;
            Process_Pages (1 .. Page_Size) := Page;

            declare
               Cap_Pages : constant Natural :=
                             Natural (Process_Item.Cap_Page_Count);
               Params    : aliased Rose.Invocation.Invocation_Record;
               Saved     : Rose.Invocation.Invocation_Record;
               Saved_Bytes : System.Storage_Elements.Storage_Array
                 (1 .. Rose.Checkpoints.Saved_Invocation_Bytes)
                 with Import, Address => Saved'Address;
               First_Page : Rose.Words.Word := 0;
               Page_Count : Natural := 0;
            begin
               --  The kernel's own copy of the call the process was
               --  making, to find the pages of a buffer it was sending.

               Saved_Bytes := Process_Item.Current_Params;
               if Saved.Control.Flags (Rose.Invocation.Send_Buffer)
                 and then Saved.Buffer_Length > 0
               then
                  declare
                     Start : constant Integer_Address :=
                               To_Integer (Saved.Buffer_Address);
                     Last  : constant Integer_Address :=
                               Start
                               + Integer_Address (Saved.Buffer_Length) - 1;
                  begin
                     First_Page :=
                       Rose.Words.Word (Start / Rose.Limits.Page_Size);
                     Page_Count :=
                       Natural'Min
                         (Max_Buffer_Pages,
                          Natural (Last / Rose.Limits.Page_Size
                                   - Start / Rose.Limits.Page_Size + 1));
                  end;
               end if;

               if 1 + Cap_Pages > Max_Process_Pages then
                  Put_Process (Process_Item.Name);
                  Rose.Console_IO.Put
                    (Integer (Process_Item.Cap_Count));
                  Rose.Console_IO.Put (" caps in ");
                  Rose.Console_IO.Put (Cap_Pages);
                  Rose.Console_IO.Put (" pages; restore reads at most ");
                  Rose.Console_IO.Put
                    (Integer'((Max_Process_Pages - 1)
                              * Rose.Checkpoints.Caps_Per_Page));
                  Rose.Console_IO.Put (", in ");
                  Rose.Console_IO.Put (Integer'(Max_Process_Pages - 1));
                  Rose.Console_IO.Put_Line (" pages");
                  return;
               end if;

               for C in 1 .. Cap_Pages loop
                  if not Read (Reader, Checkpoint, Index + C) then
                     Put_Process (Process_Item.Name);
                     Rose.Console_IO.Put ("cannot read cap page ");
                     Rose.Console_IO.Put (C);
                     Rose.Console_IO.Put (" of ");
                     Rose.Console_IO.Put (Cap_Pages);
                     Rose.Console_IO.New_Line;
                     return;
                  end if;
                  Process_Pages
                    (Storage_Offset (C) * Page_Size + 1
                     .. Storage_Offset (C + 1) * Page_Size) := Page;
               end loop;

               Rose.System_Calls.Initialize_Send (Params, Restore_Process_Cap);
               Rose.System_Calls.Send_Object_Id (Params, Next_Object_Id);
               Rose.System_Calls.Send_Buffer
                 (Params, Storage_Count (1 + Cap_Pages) * Page_Size,
                  Process_Pages'Address, False);
               Rose.System_Calls.Receive_Caps (Params, 4);
               Rose.System_Calls.Receive_Words (Params, 2);
               Rose.System_Calls.Invoke_Capability (Params);

               if Params.Control.Flags (Rose.Invocation.Error) then
                  Fail_Process
                    (Process_Item.Name, "the kernel cannot restore it");
                  return;
               end if;

               Restored_Count := Restored_Count + 1;
               Restored (Restored_Count) :=
                 (Oid          => Process_Item.Oid,
                  Process      => Params.Caps (0),
                  Mem_Pid      => 0,
                  Name         => Process_Item.Name,
                  Buffer_First => First_Page,
                  Buffer_Count => Page_Count);

               Index := Index + 1 + Cap_Pages;
            end;
         end loop;
      end;

      --  The memory server's processes and their segments.

      for I in 1 .. Layout.Mem_Pages - 1 loop
         if not Read (Reader, Checkpoint, Layout.Mem_First + I) then
            Rose.Console_IO.Put
              ("restore: cannot read memory process record ");
            Rose.Console_IO.Put (I);
            Rose.Console_IO.Put (" of ");
            Rose.Console_IO.Put (Layout.Mem_Pages - 1);
            Rose.Console_IO.New_Line;
            return;
         end if;

         declare
            R : constant Natural := Find_Restored (Mem_Process.Oid);
         begin
            --  The kernel does not save a process that is still being
            --  launched or has exited (#543, #703), but mem may have
            --  saved it. It is left out here too, and so are its pages.

            if R /= 0 then
               Restored (R).Mem_Pid := Mem_Process.Mem_Pid;
               Restore_Process
                 (Mem, Restored (R).Process, Natural (Mem_Process.Mem_Pid),
                  (if Layout.Has_Index
                   then Rose.Words.Word (Mem_Process.Index_Directory)
                   else 0));

               for S in 1 .. Natural (Mem_Process.Segment_Count) loop
                declare
                  Segment : Rose.Checkpoints.Saved_Segment renames
                              Mem_Process.Segments (S);
                begin
                  if Segment.Region_Base /= 0 or else Segment.Region_Bound /= 0
                  then
                     declare
                        Region : constant Rose.Interfaces.Storage.Region.Client
                          .Region_Client :=
                            Find_Region
                              (Store,
                               Rose.Objects.Object_Id (Segment.Region_Base),
                               Rose.Objects.Object_Id (Segment.Region_Bound));
                        Is_Private : constant Boolean :=
                          (Segment.Flags
                           and Rose.Checkpoints.Segment_Private_Region) /= 0;
                     begin
                        --  mem owns a private segment's region, and is
                        --  given only the Region_Access of any other, as
                        --  Add_Segment gives it (#403).

                        Restore_Segment
                          (Item          => Mem,
                           Mem_Pid       => Natural (Mem_Process.Mem_Pid),
                           Base          => Segment.Base,
                           Bound         => Segment.Bound,
                           Limit         => Segment.Limit,
                           Flags         => Segment.Flags,
                           Region        =>
                             (if Is_Private
                              then Rose.Interfaces.Storage.Region.Client
                                .Get_Interface_Cap (Region)
                              else Rose.Interfaces.Storage.Region_Access
                                .Client.Get_Interface_Cap
                                  (Rose.Interfaces.Storage.Region.Client
                                   .Conversions.To_Region_Access (Region))),
                           Region_Offset =>
                             Rose.Words.Word (Segment.Region_Offset));
                     end;
                  else
                     Restore_Zero_Segment
                       (Item    => Mem,
                        Mem_Pid => Natural (Mem_Process.Mem_Pid),
                        Base    => Segment.Base,
                        Bound   => Segment.Bound,
                        Limit   => Segment.Limit,
                        Flags   => Segment.Flags);
                  end if;

                  --  Mem refuses a segment that overlaps another (#970),
                  --  and says which. A process with a segment missing
                  --  can't be restored.

                  if Rose.Interfaces.Checkpoints.Memory_Restore.Client
                    .Has_Error
                  then
                     Put_Process (Restored (R).Name);
                     Rose.Console_IO.Put
                       ("mem refused its segment of pages ");
                     Rose.Console_IO.Put (Segment.Base);
                     Rose.Console_IO.Put (" .. ");
                     Rose.Console_IO.Put (Segment.Bound);
                     Rose.Console_IO.New_Line;
                     return;
                  end if;
                end;
               end loop;
            end if;
         end;
      end loop;

      --  The newest saved contents of each page, from all the entries up
      --  to the checkpoint: a page saved in an older entry and not
      --  changed since is only there. With an index, the memory server
      --  reads each process's pages from the log when it faults on them,
      --  so only the pages of shared segments are collected (ADR 0028,
      --  section 9).

      --  The entries are followed from the first to the checkpoint, not
      --  compared by location: once the log has wrapped around, the
      --  checkpoint can be at a lower location than the first entry
      --  (#953).

      declare
         Location : Rose.Words.Word_64 := First_Entry (Reader);
         Added    : Boolean;
      begin
         while Location /= 0 loop
            Add_Entry_Pages
              (Reader, Location, not Layout.Has_Index, Added);
            if Too_Many_Shared then

               --  Max_Sources: more of the windows' buffers than the
               --  restore can load (#1368).

               Fail ("more than 4096 saved shared pages to restore");
               return;
            elsif not Added then
               Fail ("cannot read the pages of an entry");
               return;
            end if;
            exit when Location = Checkpoint;
            Location := Next_Entry (Reader, Location);
         end loop;
      end;

      --  The pages of shared segments, which the processes' faults find
      --  when they run. A page that was written back to its region is
      --  read from there again.

      for Source of Shared_Sources (1 .. Shared_Source_Count) loop
         if Source.Index /= 0 then
            if not Read (Reader, Source.Location, Source.Index) then
               Fail ("cannot read a saved shared page");
               return;
            end if;
            Send_Page := Page;
            Restore_Shared_Page
              (Mem, Rose.Objects.Object_Id (Source.Page), Send_Page);
            Shared_Pages := Shared_Pages + 1;
         end if;
      end loop;

      for Source of Sources (1 .. Source_Count) loop
         declare
            R : constant Natural := Find_Restored (Source.Oid);
         begin
            if R /= 0 and then Restored (R).Mem_Pid /= 0 then
               if not Read (Reader, Source.Location, Source.Index) then
                  Fail ("cannot read a saved page");
                  return;
               end if;
               Send_Page := Page;
               Restore_Page
                 (Mem, Natural (Restored (R).Mem_Pid),
                  Rose.Words.Word (Source.Page), Send_Page);
               Restored_Pages := Restored_Pages + 1;
            end if;
         end;
      end loop;

      Rose.System_Calls.Use_Buffer (System.Null_Address, 0);

      --  The pages of a buffer that a process was sending in a call still
      --  in progress. The kernel maps them into the server again when it
      --  resumes the process, so they must be in memory before then (ADR
      --  0028, section 9). A checkpoint without an index gave them above.

      if Layout.Has_Index then
         for Item of Restored (1 .. Restored_Count) loop
            if Item.Mem_Pid /= 0 then
               for I in 0 .. Item.Buffer_Count - 1 loop
                  Load_Page
                    (Mem, Natural (Item.Mem_Pid),
                     Item.Buffer_First + Rose.Words.Word (I));
                  Buffer_Pages := Buffer_Pages + 1;
               end loop;
            end if;
         end loop;
      end if;

      --  The interrupts the restored processes handle.

      for Saved of Interrupts (1 .. Interrupt_Count) loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Restore_Interrupt_Cap);
            Rose.System_Calls.Send_Word (Params, Saved.Vector);
            Rose.Invocation.Send_Object_Id
              (Params, Rose.Objects.Object_Id (Saved.Oid));
            Rose.System_Calls.Send_Word (Params, Saved.Cap);
            Rose.System_Calls.Invoke_Capability (Params);
            if Params.Control.Flags (Rose.Invocation.Error) then
               Fail ("the kernel cannot restore an interrupt");
            end if;
         end;
      end loop;

      Rose.Console_IO.Put ("restore: processes: ");
      Rose.Console_IO.Put (Restored_Count);
      Rose.Console_IO.Put ("; pages: ");
      Rose.Console_IO.Put (Restored_Pages);
      Rose.Console_IO.Put ("; shared pages: ");
      Rose.Console_IO.Put (Shared_Pages);
      Rose.Console_IO.Put ("; buffer pages: ");
      Rose.Console_IO.Put (Buffer_Pages);
      Rose.Console_IO.Put ("; interrupts: ");
      Rose.Console_IO.Put (Interrupt_Count);
      Rose.Console_IO.New_Line;

      Success := True;
   end Restore;

   ----------------------------
   -- Restored_Process_Count --
   ----------------------------

   function Restored_Process_Count return Natural is (Restored_Count);

   ----------------------
   -- Resume_Processes --
   ----------------------

   procedure Resume_Processes is
   begin
      for P of Restored (1 .. Restored_Count) loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Resume_Process_Cap);
            Rose.Invocation.Send_Object_Id
              (Params, Rose.Objects.Object_Id (P.Oid));
            Rose.System_Calls.Invoke_Capability (Params);
            if Params.Control.Flags (Rose.Invocation.Error) then
               Fail ("the kernel cannot resume a process");
            end if;
         end;
      end loop;
   end Resume_Processes;

end Restore.Checkpoints;
