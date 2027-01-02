with System.Address_To_Access_Conversions;
with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Console_IO;
with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls;

with Rose.Interfaces.Checkpoints.Log_Reader.Client;
with Rose.Interfaces.Checkpoints.Memory_Restore.Client;
with Rose.Interfaces.Member_Table;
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
   use Rose.Words;
   use type Rose.Capabilities.Capability;
   use type Rose.Invocation.Invocation_Error;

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

   Boot_Endpoint_Buffer : Storage_Array
     (1 .. Rose.Checkpoints.Max_Boot_Endpoint_Pages * Page_Size)
     with Alignment => Page_Size;
   --  The boot servers' endpoints, for the kernel (ADR 0080).

   Max_Process_Pages : constant := 3 + Rose.Checkpoints.Max_Cap_Pages;
   --  A process record, its cap pages, its open-call page (#1068), and
   --  its member page (ADR 0075).

   Process_Pages : Storage_Array (1 .. Max_Process_Pages * Page_Size)
     with Alignment => Page_Size;
   Process_Item  : Rose.Checkpoints.Process_Record
     with Import, Address => Process_Pages'Address;
   --  A process record page and its cap pages, for the kernel, which
   --  reads them in place, so they aren't limited to the pages that a
   --  call can lend another process (Rose.Limits.Max_Buffer_Pages). There
   --  is room for a process with every cap it can have: until #1924
   --  there were 8 pages, 1,428 caps, and a process with more lost the
   --  whole checkpoint.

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

   type Open_Buffer is
      record
         Process : Positive;
         First   : Rose.Words.Word;
         Count   : Natural;
      end record;
   --  The buffer of an open call that the process Restored (Process) was
   --  making: its virtual pages First .. First + Count - 1 (#2120).

   Max_Open_Buffers : constant := 256;
   --  Few processes have an open call with a buffer at a checkpoint. A
   --  buffer that doesn't fit isn't read, and its call ends with
   --  Restarted, as it would without this table.

   Open_Buffers      : array (1 .. Max_Open_Buffers) of Open_Buffer;
   Open_Buffer_Count : Natural := 0;

   type Restored_Array is
     array (1 .. Rose.Checkpoints.Max_Saved_Processes) of Restored_Process;

   package Restored_Pointers is
     new System.Address_To_Access_Conversions (Restored_Array);

   Restored       : Restored_Pointers.Object_Pointer;
   Restored_Count : Natural := 0;
   --  The processes restored so far. Restored is in the heap, with room
   --  for the processes in the checkpoint's kernel tables and no more
   --  (#1467).

   Saved_Version : Rose.Words.Word_32 := 0;
   --  The kernel table version of the checkpoint last read
   --  (Saved_Table_Version).

   function Find_Restored (Oid : Rose.Words.Word_64) return Natural;
   --  The index in Restored of the process Oid, or zero.

   type Shared_Source is
      record
         Page     : Rose.Words.Word_64;
         Location : Rose.Words.Word_64;
         Index    : Natural;
      end record;
   --  The newest saved contents of the shared store page Page are page
   --  Index of the entry at Location. A page whose newest record is
   --  released has no source, and Index is zero: the memory server wrote
   --  it back to its region, which has its contents (ADR 0025). Location
   --  is zero in an unused slot: no entry is at location zero.

   Max_Shared_Slots : constant := 2 ** 20;
   --  More slots than any log can fill: a bad record can't ask for more.

   type Shared_Source_Array is
     array (Rose.Words.Word_32 range 0 .. Max_Shared_Slots - 1)
     of Shared_Source;

   package Shared_Source_Pointers is
     new System.Address_To_Access_Conversions (Shared_Source_Array);

   Shared_Sources : Shared_Source_Pointers.Object_Pointer;
   Shared_Slots   : Rose.Words.Word_32 := 0;
   --  A hash table of the shared pages, by page, in the heap, with
   --  Shared_Slots slots, a power of two. It is sized for twice the saved
   --  records of the entries up to the checkpoint, which are at least as
   --  many as the pages they save, so it is never more than half full.
   --  Every window buffer the log saves can be restored, however many
   --  there are (#1368, #1694).

   function Find_Slot (Page : Rose.Words.Word_64) return Rose.Words.Word_32;
   --  The slot of Page in Shared_Sources, or the unused slot where it
   --  goes.

   function Reserve_Shared_Sources (Saved : Natural) return Boolean;
   --  Make Shared_Sources, with no pages in it, with room for Saved
   --  saved pages. False, after saying why, if there is no room for it.

   function Read
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64;
      Index    : Positive)
      return Boolean;
   --  Read page Index of the entry at Location into Page.

   procedure Add_Shared_Pages
     (Reader     : Log_Reader_Client;
      Location   : Rose.Words.Word_64;
      Count_Only : Boolean;
      Saved      : in out Natural;
      Success    : out Boolean);
   --  Record the shared pages saved in the entry at Location in
   --  Shared_Sources, as the newest contents of those pages so far. The
   --  memory server reads each process's own pages from the log when it
   --  faults on them, by its index (ADR 0028, section 9). If Count_Only,
   --  add the number of pages the entry saves to Saved instead, to size
   --  Shared_Sources.

   procedure Build_Member_Page
     (Offset   : Storage_Offset;
      Declared : out Natural);
   --  Build the member sets of the process in Process_Item, saved before
   --  version 19 with none, in the page at Offset in Process_Pages, from
   --  the tree's table of interfaces (Rose.Interfaces.Member_Table;
   --  #2023). An endpoint the process registered that is an interface in
   --  the table gets the members the table lists that the process also
   --  registered, as Declare_Members would have given it: a member it
   --  doesn't serve has no cap, and a client calling it is refused
   --  instead of reaching another method by position. Declared is the
   --  number of such interfaces; if it is zero, the page isn't a member
   --  page, and the process has none, as before.

   procedure Fail (Message : String);

   procedure Fail_Process (Name : String; Message : String);
   --  Like Fail, for a failure of the process Name, whose name comes
   --  before Message (#1410).

   procedure Put_Process (Name : String);
   --  Start a message about the failure of the process Name: write
   --  "restore: " and Name, without the spaces or NULs that pad it, and
   --  ": ". The caller writes the rest of the line.

   ----------------------
   -- Add_Shared_Pages --
   ----------------------

   procedure Add_Shared_Pages
     (Reader     : Log_Reader_Client;
      Location   : Rose.Words.Word_64;
      Count_Only : Boolean;
      Saved      : in out Natural;
      Success    : out Boolean)
   is
      use type Rose.Checkpoints.Header_Page_Flags;
      use type Entries.Layout_Status;
      Layout : Entries.Entry_Layout;
      Status : Entries.Layout_Status;
      Index  : Positive;
   begin
      Success := False;

      Entries.Find_Layout (Reader, Location, Layout, Status);
      if Status /= Entries.Found then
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
                     Page     : constant Rose.Words.Word_64 :=
                                  Shared_Header.Pages (I).Page;
                     Is_Saved : constant Boolean :=
                                  Shared_Header.Pages (I).Flags
                                    = Rose.Checkpoints.Shared_Page_Saved;
                  begin
                     if Count_Only then
                        if Is_Saved then
                           Saved := Saved + 1;
                        end if;
                     else
                        declare
                           Source : Shared_Source renames
                                      Shared_Sources (Find_Slot (Page));
                        begin
                           if Is_Saved then
                              Source := (Page, Location, Index);
                              Index := Index + 1;

                           --  A released page's region has its contents:
                           --  an older entry's copy is dropped. Its slot
                           --  is kept, for a later entry that saves it
                           --  again.

                           elsif Source.Location /= 0 then
                              Source.Index := 0;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end if;

      Success := True;
   end Add_Shared_Pages;

   -----------------------
   -- Build_Member_Page --
   -----------------------

   procedure Build_Member_Page
     (Offset   : Storage_Offset;
      Declared : out Natural)
   is
      package Table renames Rose.Interfaces.Member_Table;
      use type Rose.Objects.Endpoint_Id;

      Endpoints   : Rose.Checkpoints.Saved_Endpoint_Array renames
                      Process_Item.Endpoints;
      Member_Page : Rose.Checkpoints.Member_Page
        with Import, Address => Process_Pages'Address + Offset;

      function Endpoint_Index (Id : Rose.Objects.Endpoint_Id) return Natural;
      --  The index of Id in the process's endpoint table, or zero.

      function Find_Interface (Id : Rose.Objects.Endpoint_Id) return Natural;
      --  The index of Id in Table.Interfaces, which is sorted by id, or
      --  zero.

      --------------------
      -- Endpoint_Index --
      --------------------

      function Endpoint_Index (Id : Rose.Objects.Endpoint_Id) return Natural
      is
      begin
         for I in Endpoints'Range loop
            if Rose.Objects.Endpoint_Id (Endpoints (I).Endpoint) = Id then
               return I;
            end if;
         end loop;
         return 0;
      end Endpoint_Index;

      --------------------
      -- Find_Interface --
      --------------------

      function Find_Interface (Id : Rose.Objects.Endpoint_Id) return Natural
      is
         Low  : Positive := Table.Interfaces'First;
         High : Natural := Table.Interfaces'Last;
      begin
         while Low <= High loop
            declare
               Middle : constant Positive := Low + (High - Low) / 2;
               Found  : constant Rose.Objects.Endpoint_Id :=
                          Table.Interfaces (Middle).Interface_Id;
            begin
               if Found = Id then
                  return Middle;
               elsif Found < Id then
                  Low := Middle + 1;
               else
                  High := Middle - 1;
               end if;
            end;
         end loop;
         return 0;
      end Find_Interface;

   begin
      Declared := 0;

      --  The page is all zeros, so every set is empty, as the kernel
      --  starts one (Rose.Kernel.Processes.Declare_Members).

      Process_Pages (Offset + 1 .. Offset + Page_Size) := (others => 0);
      Member_Page.Magic := Rose.Checkpoints.Member_Page_Magic;

      for I in Endpoints'Range loop
         declare
            Id : constant Rose.Objects.Endpoint_Id :=
                   Rose.Objects.Endpoint_Id (Endpoints (I).Endpoint);
            T  : constant Natural :=
                   (if Id = Rose.Objects.Null_Endpoint_Id then 0
                    else Find_Interface (Id));
         begin
            if T /= 0 then
               declare
                  Item : Table.Interface_Entry renames Table.Interfaces (T);
                  Set  : Rose.Checkpoints.Member_Set := (others => False);
               begin
                  --  The interface's own element says it has declared
                  --  members. The set is built in a copy: GNAT can't
                  --  assign a component of a packed array in place in
                  --  the packed page.

                  Set (I) := True;
                  for Member of Table.Members (Item.First .. Item.Last) loop
                     declare
                        J : constant Natural := Endpoint_Index (Member);
                     begin
                        if J /= 0 then
                           Set (J) := True;
                        end if;
                     end;
                  end loop;
                  Member_Page.Sets (I) := Set;
                  Declared := Declared + 1;
               end;
            end if;
         end;
      end loop;
   end Build_Member_Page;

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
        (Params, Rose.Words.Word_64 (Interface_Id));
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

   ---------------
   -- Find_Slot --
   ---------------

   function Find_Slot (Page : Rose.Words.Word_64) return Rose.Words.Word_32 is
      Mask : constant Rose.Words.Word_32 := Shared_Slots - 1;
      Slot : Rose.Words.Word_32 :=
               ((Rose.Words.Word_32 (Page mod 2 ** 32)
                xor Rose.Words.Word_32 (Page / 2 ** 32))
                * 16#9E37_79B9#)
               and Mask;
   begin
      --  The table is never more than half full, so there is an unused
      --  slot to stop at.

      while Shared_Sources (Slot).Location /= 0
        and then Shared_Sources (Slot).Page /= Page
      loop
         Slot := (Slot + 1) and Mask;
      end loop;
      return Slot;
   end Find_Slot;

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

   ----------------------------
   -- Reserve_Shared_Sources --
   ----------------------------

   function Reserve_Shared_Sources (Saved : Natural) return Boolean is
      Slots    : Natural := 16;
      Table    : System.Address;
      Reserved : Boolean;
   begin
      if Saved > Max_Shared_Slots / 2 then
         Fail ("the log saves too many shared pages");
         return False;
      end if;

      while Slots < 2 * Saved loop
         Slots := Slots * 2;
      end loop;

      Heap.Reserve
        (Slots * (Shared_Source_Array'Component_Size / System.Storage_Unit),
         Table, Reserved);
      if not Reserved then
         Fail ("no room in the heap for the shared pages");
         return False;
      end if;

      Shared_Sources := Shared_Source_Pointers.To_Pointer (Table);
      Shared_Slots := Rose.Words.Word_32 (Slots);

      --  The heap's pages hold whatever was last written to them.

      for Slot in 0 .. Shared_Slots - 1 loop
         Shared_Sources (Slot).Location := 0;
      end loop;
      return True;
   end Reserve_Shared_Sources;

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
      Boot_Pages      : Natural;
      Boot_Count      : Natural;
      Next_Object_Id  : Rose.Objects.Object_Id;
      Table_Version   : Rose.Words.Word_32;
      Saved_Tick      : Rose.Words.Word_64;
      Shared_Pages    : Natural := 0;
      Buffer_Pages    : Natural := 0;
      Built_Sets      : Natural := 0;
      Built_Processes : Natural := 0;
      --  The member sets restore built for processes saved before
      --  version 19, and the processes they are in (#2023).
   begin
      Success := False;
      Restored_Count := 0;
      Open_Buffer_Count := 0;
      Shared_Slots := 0;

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
      Boot_Pages := Natural (Kernel_Header.Boot_Endpoint_Page_Count);
      Boot_Count := Natural (Kernel_Header.Boot_Endpoint_Count);
      Table_Version := Kernel_Header.Version;
      Saved_Version := Table_Version;
      Saved_Tick := Kernel_Header.Saved_Tick;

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

      --  The boot servers' endpoints, by which the kernel maps the
      --  processes' caps to the boot servers, so it has them before it
      --  restores a process too (ADR 0080). A checkpoint before version
      --  20 has none, and its caps are restored as they were saved.

      if Boot_Pages > 0 then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            if Boot_Pages > Rose.Checkpoints.Max_Boot_Endpoint_Pages then
               Fail ("too many pages of boot servers' endpoints");
               return;
            end if;

            for I in 1 .. Boot_Pages loop
               if not Read (Reader, Checkpoint, Base + 1 + Record_Pages + I)
               then
                  Fail ("cannot read the boot servers' endpoints");
                  return;
               end if;
               Boot_Endpoint_Buffer
                 (Storage_Offset (I - 1) * Page_Size + 1
                  .. Storage_Offset (I) * Page_Size) := Page;
            end loop;

            Rose.System_Calls.Initialize_Send
              (Params, Restore_Boot_Endpoints_Cap);
            Rose.System_Calls.Send_Word
              (Params, Rose.Words.Word (Boot_Count));
            Rose.System_Calls.Send_Buffer
              (Params, Storage_Count (Boot_Pages) * Page_Size,
               Boot_Endpoint_Buffer'Address, False);
            Rose.System_Calls.Invoke_Capability (Params);

            if Params.Control.Flags (Rose.Invocation.Error) then
               Fail ("the kernel cannot restore the boot servers' "
                     & "endpoints");
               return;
            end if;
         end;
      end if;

      --  The kernel's processes, which can't run until the memory server
      --  has their pages.

      declare
         Index : Positive := Base + 2 + Record_Pages + Boot_Pages;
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
               Open_Pages : constant Natural :=
                              Natural (Process_Item.Open_Call_Page_Count);
               Member_Pages : constant Natural :=
                                Natural (Process_Item.Member_Page_Count);
               Extra_Pages  : constant Natural := Open_Pages + Member_Pages;
               Params    : aliased Rose.Invocation.Invocation_Record;
               Saved     : Rose.Invocation.Invocation_Record;
               Saved_Bytes : System.Storage_Elements.Storage_Array
                 (1 .. Rose.Checkpoints.Saved_Invocation_Bytes)
                 with Import, Address => Saved'Address;
               First_Page : Rose.Words.Word := 0;
               Page_Count : Natural := 0;
               Built_Pages : Natural := 0;
               --  1 if restore built the process's member page.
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

               --  No process can have more, so the record is damaged:
               --  the log's check (Restore.Checkpoint_Log) finds this
               --  first.

               if Open_Pages > 1
                 or else Member_Pages > 1
                 or else 1 + Cap_Pages + Extra_Pages > Max_Process_Pages
               then
                  Put_Process (Process_Item.Name);
                  Rose.Console_IO.Put
                    (Integer (Process_Item.Cap_Count));
                  Rose.Console_IO.Put (" caps in ");
                  Rose.Console_IO.Put (Cap_Pages);
                  Rose.Console_IO.Put (" pages; a process has at most ");
                  Rose.Console_IO.Put
                    (Integer'(Rose.Checkpoints.Max_Cap_Pages));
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

               --  The process's open calls, after its caps (#1068), and its
               --  member sets after those (ADR 0075).

               for O in Cap_Pages + 1 .. Cap_Pages + Extra_Pages loop
                  if not Read (Reader, Checkpoint, Index + O) then
                     Put_Process (Process_Item.Name);
                     Rose.Console_IO.Put_Line
                       ("cannot read its open calls or member sets");
                     return;
                  end if;
                  Process_Pages
                    (Storage_Offset (O) * Page_Size + 1
                     .. Storage_Offset (O + 1) * Page_Size) := Page;
               end loop;

               --  A process saved before version 19 has no member sets,
               --  so restore builds them from the tree's table, and its
               --  clients can bind it (ADR 0075, section 2; #2023).

               if Table_Version < 19 and then Member_Pages = 0 then
                  declare
                     Declared : Natural;
                  begin
                     Build_Member_Page
                       (Storage_Offset (1 + Cap_Pages + Open_Pages)
                        * Page_Size,
                        Declared);
                     if Declared > 0 then
                        Process_Item.Member_Page_Count := 1;
                        Built_Pages := 1;
                        Built_Sets := Built_Sets + Declared;
                        Built_Processes := Built_Processes + 1;
                     end if;
                  end;
               end if;

               --  The kernel takes the process's age at the checkpoint,
               --  as zero minus Created_Tick (Restore_Process). Version
               --  16, of 0.5, saved the age itself (#1951).

               declare
                  Age : constant Rose.Words.Word_64 :=
                          (if Table_Version = 16
                           then Process_Item.Created_Tick
                           else Saved_Tick - Process_Item.Created_Tick);
               begin
                  Process_Item.Created_Tick := 0 - Age;
               end;

               --  When the kernel's heap is too low for the process, the
               --  kernel asks mem for more, and holds the call until mem
               --  answers; then it says Request_Would_Block, and restore
               --  asks again (#1769).

               loop
                  Rose.System_Calls.Initialize_Send
                    (Params, Restore_Process_Cap);
                  Rose.System_Calls.Send_Object_Id (Params, Next_Object_Id);
                  Rose.System_Calls.Send_Buffer
                    (Params,
                     Storage_Count (1 + Cap_Pages + Extra_Pages
                                    + Built_Pages) * Page_Size,
                     Process_Pages'Address, False);
                  Rose.System_Calls.Receive_Caps (Params, 4);
                  Rose.System_Calls.Receive_Words (Params, 2);
                  Rose.System_Calls.Invoke_Capability (Params);
                  exit when not Params.Control.Flags (Rose.Invocation.Error)
                    or else Params.Control.Error
                      /= Rose.Invocation.Request_Would_Block;
               end loop;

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

               --  The buffers of its open calls, which the kernel maps
               --  into their servers again when it resumes the process,
               --  as it does the blocked call's (#2120).

               if Open_Pages = 1 then
                  declare
                     Open_Page : Rose.Checkpoints.Open_Call_Page
                       with Import,
                            Address =>
                              Process_Pages
                                (Storage_Offset (Cap_Pages + 1) * Page_Size
                                 + 1)'Address;
                  begin
                     if Open_Page.Magic = Rose.Checkpoints.Open_Call_Page_Magic
                       and then Open_Page.Count
                         <= Rose.Checkpoints.Max_Saved_Open_Calls
                     then
                        for I in 1 .. Natural (Open_Page.Count) loop
                           if Open_Page.Calls (I).State
                               = Rose.Checkpoints.Saved_Open
                             and then Open_Page.Calls (I).Pinned_Pages
                               in 1 .. Max_Buffer_Pages
                           then
                              if Open_Buffer_Count < Max_Open_Buffers then
                                 Open_Buffer_Count := Open_Buffer_Count + 1;
                                 Open_Buffers (Open_Buffer_Count) :=
                                   (Process => Restored_Count,
                                    First   =>
                                      Rose.Words.Word
                                        (Open_Page.Calls (I).Pinned_Page),
                                    Count   =>
                                      Natural
                                        (Open_Page.Calls (I).Pinned_Pages));
                              else
                                 Put_Process (Process_Item.Name);
                                 Rose.Console_IO.Put_Line
                                   ("too many open calls with buffers:"
                                    & " one ends with Restarted");
                              end if;
                           end if;
                        end loop;
                     end if;
                  end;
               end if;

               Index := Index + 1 + Cap_Pages + Extra_Pages;
            end;
         end loop;
      end;

      if Built_Processes > 0 then
         Rose.Console_IO.Put ("restore: built ");
         Rose.Console_IO.Put (Built_Sets);
         Rose.Console_IO.Put (" member sets for ");
         Rose.Console_IO.Put (Built_Processes);
         Rose.Console_IO.Put (" processes saved by kernel table version ");
         Rose.Console_IO.Put (Natural (Table_Version));
         Rose.Console_IO.New_Line;
      end if;

      --  The memory server's processes and their segments.

      for I in 1 .. Layout.Mem_Records loop
         if not Read (Reader, Checkpoint, Layout.Mem_First + I) then
            Rose.Console_IO.Put
              ("restore: cannot read memory process record ");
            Rose.Console_IO.Put (I);
            Rose.Console_IO.Put (" of ");
            Rose.Console_IO.Put (Layout.Mem_Records);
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
                  Rose.Words.Word (Mem_Process.Index_Directory));

               for S in 1 .. Natural (Mem_Process.Segment_Count) loop
                declare
                  Segment : Rose.Checkpoints.Saved_Segment renames
                              Mem_Process.Segments (S);
                begin
                  if Segment.Region_Base /= 0 or else Segment.Region_Bound /= 0
                  then
                     declare
                        package Region_Clients renames
                          Rose.Interfaces.Storage.Region.Client;
                        package Access_Clients renames
                          Rose.Interfaces.Storage.Region_Access.Client;
                        Region : Region_Clients.Region_Client :=
                          Find_Region
                            (Store,
                             Rose.Objects.Object_Id (Segment.Region_Base),
                             Rose.Objects.Object_Id (Segment.Region_Bound));
                        Is_Private : constant Boolean :=
                          (Segment.Flags
                           and Rose.Checkpoints.Segment_Private_Region) /= 0;
                        Access_Client : Access_Clients.Region_Access_Client;
                        Region_Cap    : Rose.Capabilities.Capability;
                     begin
                        --  mem owns a private segment's region, and is
                        --  given only the Region_Access of any other, as
                        --  Add_Segment gives it (#403).

                        if Is_Private then
                           Region_Cap :=
                             Region_Clients.Get_Interface_Cap (Region);
                        else
                           Access_Client :=
                             Region_Clients.Conversions.To_Region_Access
                               (Region);
                           Region_Cap :=
                             Access_Clients.Get_Interface_Cap (Access_Client);
                        end if;

                        Restore_Segment
                          (Item          => Mem,
                           Mem_Pid       => Natural (Mem_Process.Mem_Pid),
                           Base          => Rose.Words.Word (Segment.Base),
                           Bound         => Rose.Words.Word (Segment.Bound),
                           Limit         => Rose.Words.Word (Segment.Limit),
                           Flags         => Rose.Words.Word (Segment.Flags),
                           Region        => Region_Cap,
                           Region_Offset =>
                             Rose.Words.Word (Segment.Region_Offset));

                        --  Mem has its own copy of the cap now. Restore
                        --  keeps none of a segment's caps: there are about
                        --  a thousand segments, and up to 12 caps for each
                        --  filled most of restore-install's caps (#2468).
                        --  Forget, not Close: Close releases the region.

                        if not Is_Private then
                           Access_Clients.Close (Access_Client);
                        end if;
                        Region_Clients.Forget (Region);
                     end;
                  else
                     Restore_Zero_Segment
                       (Item    => Mem,
                        Mem_Pid => Natural (Mem_Process.Mem_Pid),
                        Base    => Rose.Words.Word (Segment.Base),
                        Bound   => Rose.Words.Word (Segment.Bound),
                        Limit   => Rose.Words.Word (Segment.Limit),
                        Flags   => Rose.Words.Word (Segment.Flags));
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

      --  The newest saved contents of each shared page, from all the
      --  entries up to the checkpoint: a page saved in an older entry and
      --  not changed since is only there. The memory server reads each
      --  process's own pages from the log when it faults on them (ADR
      --  0028, section 9).

      --  The entries are followed from the first to the checkpoint, not
      --  compared by location: once the log has wrapped around, the
      --  checkpoint can be at a lower location than the first entry
      --  (#953).

      --  The entries are read twice: first to count the pages they save,
      --  which sizes the table, then to fill it (#1694).

      declare
         Saved : Natural := 0;
      begin
         for Count_Only in reverse Boolean loop
            declare
               Location : Rose.Words.Word_64 := First_Entry (Reader);
               Added    : Boolean;
            begin
               while Location /= 0 loop
                  Add_Shared_Pages
                    (Reader, Location, Count_Only, Saved, Added);
                  if not Added then
                     Fail ("cannot read the pages of an entry");
                     return;
                  end if;
                  exit when Location = Checkpoint;
                  Location := Next_Entry (Reader, Location);
               end loop;
            end;

            if Count_Only and then not Reserve_Shared_Sources (Saved) then
               return;
            end if;
         end loop;
      end;

      --  The pages of shared segments, which the processes' faults find
      --  when they run. A page that was written back to its region is
      --  read from there again.

      for Source of Shared_Sources (0 .. Shared_Slots - 1) loop
         if Source.Location /= 0 and then Source.Index /= 0 then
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

      Rose.System_Calls.Use_Buffer (System.Null_Address, 0);

      --  The pages of a buffer that a process was sending in a call still
      --  in progress. The kernel maps them into the server again when it
      --  resumes the process, so they must be in memory before then (ADR
      --  0028, section 9).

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

      --  And of open calls (#2120). Mem does nothing for a page it has
      --  read already.

      for Buffer of Open_Buffers (1 .. Open_Buffer_Count) loop
         if Restored (Buffer.Process).Mem_Pid /= 0 then
            for I in 0 .. Buffer.Count - 1 loop
               Load_Page
                 (Mem, Natural (Restored (Buffer.Process).Mem_Pid),
                  Buffer.First + Rose.Words.Word (I));
               Buffer_Pages := Buffer_Pages + 1;
            end loop;
         end if;
      end loop;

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

   -------------------------
   -- Saved_Table_Version --
   -------------------------

   function Saved_Table_Version return Rose.Words.Word_32 is
     (Saved_Version);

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
