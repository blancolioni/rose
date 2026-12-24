with System.Address_To_Access_Conversions;
with System.Storage_Elements;

with Rose.Checkpoints;
with Rose.Console_IO;
with Rose.Interface_Level;
with Rose.Limits;
with Rose.System_Calls;

with Rose.Interfaces.Checkpoints.Log_Reader.Client;

with Restore.Entries;
with Restore.Heap;

package body Restore.Checkpoint_Log is

   use Rose.Interfaces.Checkpoints.Log_Reader.Client;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;

   Page   : System.Storage_Elements.Storage_Array (1 .. Rose.Limits.Page_Size)
     with Alignment => Rose.Limits.Page_Size;
   Shared_Header : Rose.Checkpoints.Shared_Header_Page
     with Import, Address => Page'Address;
   Kernel_Header : Rose.Checkpoints.Kernel_Table_Header
     with Import, Address => Page'Address;
   Process : Rose.Checkpoints.Process_Record
     with Import, Address => Page'Address;
   Mem_Header : Rose.Checkpoints.Mem_Table_Header
     with Import, Address => Page'Address;
   Mem_Process : Rose.Checkpoints.Mem_Process_Record
     with Import, Address => Page'Address;
   Store_Header : Rose.Checkpoints.Store_Table_Header
     with Import, Address => Page'Address;
   Region_Table : Rose.Checkpoints.Region_Page
     with Import, Address => Page'Address;

   Max_Regions   : constant := Rose.Checkpoints.Max_Store_Slots;

   type Region_Range is
      record
         Base, Bound : Rose.Words.Word_64;
      end record;

   Refused_Count : Natural := 0;
   --  The entries that this boot set can't read, in the last
   --  Find_Checkpoint.

   Later_Log : Boolean := False;
   --  True if the last Find_Checkpoint found a log that a later release
   --  wrote, which the log server can't read (#1953).

   type Entry_Summary is
      record
         Location        : Rose.Words.Word_64 := 0;
         Version         : Rose.Words.Word_32 := 0;
         Interface_Major : Rose.Words.Word_16 := 0;
         Interface_Minor : Rose.Words.Word_16 := 0;
         Interface_Level : Rose.Words.Word_32 := 0;
         Architecture    : Rose.Words.Word_32 := 0;
      end record;

   Last_Summary : Entry_Summary;
   --  The last entry whose kernel tables Find_Checkpoint found, for
   --  Put_Last_Entry.  Location is 0 if there is none.

   Regions      : array (1 .. Max_Regions) of Region_Range;
   Region_Count : Natural := 0;
   --  The regions in the current entry's storage tables.

   function Is_Region (Base, Bound : Rose.Words.Word_64) return Boolean
   is (for some I in 1 .. Region_Count =>
         Regions (I).Base = Base and then Regions (I).Bound = Bound);

   type Oid_Array is
     array (1 .. Rose.Checkpoints.Max_Saved_Processes) of Rose.Words.Word_64;
   type Pid_Array is
     array (1 .. Rose.Checkpoints.Max_Saved_Processes) of Rose.Words.Word_32;

   package Oid_Pointers is
     new System.Address_To_Access_Conversions (Oid_Array);
   package Pid_Pointers is
     new System.Address_To_Access_Conversions (Pid_Array);

   Kernel_Oids      : Oid_Pointers.Object_Pointer;
   Kernel_Oid_Count : Natural := 0;
   --  The object ids of the processes in the current entry's kernel
   --  tables.

   Mem_Pids      : Pid_Pointers.Object_Pointer;
   Mem_Pid_Count : Natural := 0;
   --  The memory server's process ids in the current entry.
   --
   --  Both are in the heap, with room for the processes that the entry's
   --  tables say they have, which Find_Checkpoint gives back after each
   --  entry (#1467). Only their first Kernel_Oid_Count and Mem_Pid_Count
   --  are used.

   function Reserve_Table
     (Location : Rose.Words.Word_64;
      Bytes    : Natural)
      return System.Address;
   --  Reserve Bytes in the heap for one of the entry at Location's
   --  tables, or report that there is no room and return a null
   --  address.

   function Is_Kernel_Process (Oid : Rose.Words.Word_64) return Boolean
   is (for some I in 1 .. Kernel_Oid_Count => Kernel_Oids (I) = Oid);

   function Is_Mem_Process (Pid : Rose.Words.Word_32) return Boolean
   is (for some I in 1 .. Mem_Pid_Count => Mem_Pids (I) = Pid);

   function Check_Mem_Tables
     (Reader    : Log_Reader_Client;
      Location  : Rose.Words.Word_64;
      Pages     : Natural;
      First     : Positive;
      Mem_Pages : out Natural)
      return Boolean;
   --  Check the memory server's tables, which start at page First of the
   --  entry at Location, and set Mem_Pages to the number of pages they
   --  take.  Their processes must be the ones in the kernel's tables.

   function Check_Entry
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64)
      return Boolean;
   pragma No_Inline (Check_Entry);
   --  Check the entry at Location, and report it if it is inconsistent.
   --  Not inlined: Find_Checkpoint's frame would hold Check_Entry's too,
   --  which takes it over the boot servers' stack limit (#1412).

   function Check_Kernel_Tables
     (Reader       : Log_Reader_Client;
      Location     : Rose.Words.Word_64;
      Pages        : Natural;
      First        : Positive;
      Kernel_Pages : out Natural)
      return Boolean;
   --  Check the kernel's tables, which start at page First of the entry
   --  at Location, which has Pages pages, and set Kernel_Pages to the
   --  number of pages they take.  An entry that this boot set can't read
   --  is refused here (Refuse_Version, Refuse_Interfaces).

   function Check_Store_Tables
     (Reader      : Log_Reader_Client;
      Location    : Rose.Words.Word_64;
      Pages       : Natural;
      First       : Positive;
      Store_Pages : out Natural)
      return Boolean;
   --  Check the storage server's region table, which starts at page
   --  First of the entry at Location, and set Store_Pages to the number
   --  of pages it takes.

   procedure Report_Bad_Entry
     (Location : Rose.Words.Word_64;
      Message  : String);

   procedure Report_Layout
     (Location : Rose.Words.Word_64;
      Status   : Restore.Entries.Layout_Status);
   --  Report that Restore.Entries found the entry at Location
   --  inconsistent, as Status says.

   procedure Refuse_Version
     (Location : Rose.Words.Word_64;
      Tables   : String;
      Version  : Rose.Words.Word_32;
      Known    : Rose.Words.Word_32);
   --  Report that the entry at Location has Tables of a Version that
   --  this boot set doesn't know, and count it as refused.

   function Interfaces_Readable return Boolean;
   --  True if the boot set that wrote the kernel tables in Kernel_Header
   --  had only interfaces that this one has (ADR 0031, section 2).

   procedure Refuse_Interfaces (Location : Rose.Words.Word_64);
   --  Report that the entry at Location, whose kernel tables are in
   --  Kernel_Header, was written with interfaces that this boot set
   --  doesn't have, and count it as refused.

   procedure Refuse_Architecture
     (Location     : Rose.Words.Word_64;
      Architecture : Rose.Words.Word_32);
   --  Report that the entry at Location was written for Architecture,
   --  which isn't this one, and count it as refused (ADR 0069, decision
   --  6; #1768).

   procedure Put_Architecture (Architecture : Rose.Words.Word_32);
   --  Print Architecture's name.

   -----------------
   -- Check_Entry --
   -----------------

   function Check_Entry
     (Reader   : Log_Reader_Client;
      Location : Rose.Words.Word_64)
      return Boolean
   is
      use type Rose.Checkpoints.Header_Page_Flags;
      use type Restore.Entries.Layout_Status;
      Pages        : constant Natural := Page_Count (Reader, Location);
      Kernel_Pages : Natural;
      Store_Pages  : Natural;
      Mem_Pages    : Natural;
      Layout       : Restore.Entries.Entry_Layout;
      Status       : Restore.Entries.Layout_Status;
      Header_Pages : Natural := 0;
      Saved        : Natural := 0;
   begin
      --  The tables are found by their tags (ADR 0064, section 2). The
      --  pages between them have no headers to check.

      Restore.Entries.Find_Layout (Reader, Location, Layout, Status);

      if Layout.Kernel_Pages = 0 then
         Report_Layout (Location, Status);
         return False;
      end if;

      --  The kernel's tables are checked even if the rest of the entry
      --  isn't readable, since that is where an entry written by a newer
      --  boot set is refused.

      if not Check_Kernel_Tables
        (Reader, Location, Pages, Layout.Kernel_First, Kernel_Pages)
      then
         return False;
      end if;

      if Status not in Restore.Entries.Found | Restore.Entries.Other_Version
      then
         Report_Layout (Location, Status);
         return False;
      end if;

      if not Check_Store_Tables
        (Reader, Location, Pages, Layout.Kernel_First + Kernel_Pages,
         Store_Pages)
      then
         return False;
      end if;

      --  Tables of another version are refused here.

      if not Check_Mem_Tables
        (Reader, Location, Pages, Layout.Mem_First, Mem_Pages)
      then
         return False;
      end if;

      if Status /= Restore.Entries.Found then
         Report_Layout (Location, Status);
         return False;
      end if;

      --  Then the shared header pages, after the memory server's tables,
      --  and then the pages that they list as saved (ADR 0025).

      if not Layout.Has_Shared then
         if Layout.Mem_First + Mem_Pages - 1 /= Pages then
            Report_Bad_Entry
              (Location, "page count does not match its headers");
            return False;
         end if;
         return True;
      end if;

      loop
         if Layout.Shared_First + Header_Pages > Pages then
            Report_Bad_Entry
              (Location, "shared header pages run past the entry");
            return False;
         end if;

         Read_Page
           (Reader, Location, Layout.Shared_First + Header_Pages, Page);

         if Has_Error
           or else Shared_Header.Magic
             /= Rose.Checkpoints.Shared_Header_Magic
           or else Shared_Header.Count
             > Rose.Checkpoints.Max_Shared_References
         then
            Report_Bad_Entry (Location, "expected a shared header page");
            return False;
         end if;

         for I in 1 .. Shared_Header.Count loop
            case Shared_Header.Pages (I).Flags is
               when Rose.Checkpoints.Shared_Page_Saved =>
                  Saved := Saved + 1;
               when Rose.Checkpoints.Shared_Page_Released =>
                  null;
               when others =>
                  Report_Bad_Entry
                    (Location, "a shared page is neither saved nor "
                     & "released");
                  return False;
            end case;
         end loop;

         Header_Pages := Header_Pages + 1;
         exit when (Shared_Header.Flags
                    and Rose.Checkpoints.Is_Last_Header_Page) /= 0;
      end loop;

      if Layout.Shared_First + Header_Pages + Saved - 1 /= Pages then
         Report_Bad_Entry (Location, "page count does not match its headers");
         return False;
      end if;

      return True;
   end Check_Entry;

   -------------------------
   -- Check_Kernel_Tables --
   -------------------------

   function Check_Kernel_Tables
     (Reader       : Log_Reader_Client;
      Location     : Rose.Words.Word_64;
      Pages        : Natural;
      First        : Positive;
      Kernel_Pages : out Natural)
      return Boolean
   is
      Process_Count : Natural;
      Index         : Positive := First + 1;
   begin
      Kernel_Pages := 0;

      if Pages = 0 then
         Report_Bad_Entry (Location, "entry is empty");
         return False;
      end if;

      Read_Page (Reader, Location, First, Page);

      if Has_Error
        or else Kernel_Header.Magic /= Rose.Checkpoints.Kernel_Table_Magic
      then
         Report_Bad_Entry (Location, "expected the kernel's tables");
         return False;
      end if;

      Last_Summary := (Location => Location,
                       Version  => Kernel_Header.Version,
                       others   => <>);
      if Kernel_Header.Version in
        Rose.Checkpoints.Oldest_Kernel_Table_Version
          .. Rose.Checkpoints.Kernel_Table_Version
      then
         Last_Summary.Interface_Major := Kernel_Header.Interface_Major;
         Last_Summary.Interface_Minor := Kernel_Header.Interface_Minor;
         Last_Summary.Interface_Level := Kernel_Header.Interface_Level;
         Last_Summary.Architecture :=
           Rose.Checkpoints.Written_For (Kernel_Header);
      end if;

      if Kernel_Header.Version not in
        Rose.Checkpoints.Oldest_Kernel_Table_Version
          .. Rose.Checkpoints.Kernel_Table_Version
      then
         declare
            From_0_4_0 : constant Boolean := Kernel_Header.Version = 13;
            --  Read before Refuse_Version prints: sending a line to the
            --  console overwrites Page, where Kernel_Header is.
         begin
            Refuse_Version
              (Location, "kernel tables", Kernel_Header.Version,
               Rose.Checkpoints.Kernel_Table_Version);
            if From_0_4_0 then
               Rose.Console_IO.Put
                 ("restore: log: it was written by 0.4.0, whose interfaces"
                  & " were a first draft (#1138); install 0.4.1 again");
               Rose.Console_IO.New_Line;
            end if;
         end;
         return False;
      end if;

      if Rose.Checkpoints.Written_For (Kernel_Header)
        /= Rose.Checkpoints.This_Architecture
      then
         Refuse_Architecture
           (Location, Rose.Checkpoints.Written_For (Kernel_Header));
         return False;
      end if;

      if not Interfaces_Readable then
         Refuse_Interfaces (Location);
         return False;
      end if;

      Kernel_Pages := Natural (Kernel_Header.Page_Count);
      Process_Count := Natural (Kernel_Header.Process_Count);
      Kernel_Oid_Count := 0;

      --  The processes' records come after the derivation records, and
      --  the boot servers' endpoints.

      if Kernel_Header.Record_Page_Count > Rose.Checkpoints.Max_Record_Pages
        or else Kernel_Header.Record_Page_Count
          /= (Kernel_Header.Record_Count
              + Rose.Checkpoints.Records_Per_Page - 1)
            / Rose.Checkpoints.Records_Per_Page
      then
         Report_Bad_Entry (Location, "derivation records do not fit "
                           & "their pages");
         return False;
      end if;

      --  Then the boot servers' endpoints (ADR 0080), which a checkpoint
      --  before version 20 doesn't have: its header has zero for them.

      if Kernel_Header.Boot_Endpoint_Page_Count
        > Rose.Checkpoints.Max_Boot_Endpoint_Pages
        or else Kernel_Header.Boot_Endpoint_Page_Count
          /= Rose.Checkpoints.Boot_Endpoint_Pages
               (Kernel_Header.Boot_Endpoint_Count)
      then
         Report_Bad_Entry (Location, "boot servers' endpoints do not fit "
                           & "their pages");
         return False;
      end if;

      Index := First + 1 + Natural (Kernel_Header.Record_Page_Count)
        + Natural (Kernel_Header.Boot_Endpoint_Page_Count);

      if Kernel_Pages = 0 or else First + Kernel_Pages - 1 > Pages then
         Report_Bad_Entry (Location, "kernel tables run past the entry");
         return False;
      end if;

      if Process_Count > Rose.Checkpoints.Max_Saved_Processes then
         Report_Bad_Entry (Location, "too many processes");
         return False;
      end if;

      declare
         use type System.Address;
         Table : constant System.Address :=
                   Reserve_Table
                     (Location, Process_Count * Oid_Array'Component_Size / 8);
      begin
         if Table = System.Null_Address then
            return False;
         end if;
         Kernel_Oids := Oid_Pointers.To_Pointer (Table);
      end;

      for I in 1 .. Process_Count loop
         if Index > First + Kernel_Pages - 1 then
            Report_Bad_Entry (Location, "process records run past the "
                              & "kernel tables");
            return False;
         end if;

         Read_Page (Reader, Location, Index, Page);

         if Has_Error
           or else Process.Magic /= Rose.Checkpoints.Process_Record_Magic
         then
            Report_Bad_Entry (Location, "expected a process record");
            return False;
         end if;

         if Process.Cap_Count > Process.Last_Cap
           or else Process.Open_Call_Page_Count > 1
           or else Process.Member_Page_Count > 1
           or else Process.Cap_Page_Count > Rose.Checkpoints.Max_Cap_Pages
           or else Process.Cap_Page_Count
             /= (Process.Cap_Count + Rose.Checkpoints.Caps_Per_Page - 1)
               / Rose.Checkpoints.Caps_Per_Page
         then
            Report_Bad_Entry (Location, "process caps do not fit its pages");
            return False;
         end if;

         Kernel_Oid_Count := Kernel_Oid_Count + 1;
         Kernel_Oids (Kernel_Oid_Count) := Process.Oid;

         Index := Index + 1 + Natural (Process.Cap_Page_Count)
           + Natural (Process.Open_Call_Page_Count)
           + Natural (Process.Member_Page_Count);
      end loop;

      if Index /= First + Kernel_Pages then
         Report_Bad_Entry (Location, "kernel tables page count is wrong");
         return False;
      end if;

      return True;
   end Check_Kernel_Tables;

   ----------------------
   -- Check_Mem_Tables --
   ----------------------

   function Check_Mem_Tables
     (Reader    : Log_Reader_Client;
      Location  : Rose.Words.Word_64;
      Pages     : Natural;
      First     : Positive;
      Mem_Pages : out Natural)
      return Boolean
   is
      Process_Count : Natural;
      Matched       : Natural := 0;
   begin
      Mem_Pages := 0;
      Mem_Pid_Count := 0;

      if First > Pages then
         Report_Bad_Entry (Location, "no memory tables");
         return False;
      end if;

      Read_Page (Reader, Location, First, Page);

      if Has_Error
        or else Mem_Header.Magic /= Rose.Checkpoints.Mem_Table_Magic
      then
         Report_Bad_Entry (Location, "expected the memory server's tables");
         return False;
      end if;

      if Mem_Header.Version /= Rose.Checkpoints.Mem_Table_Version then
         Refuse_Version
           (Location, "memory tables", Mem_Header.Version,
            Rose.Checkpoints.Mem_Table_Version);
         return False;
      end if;

      Mem_Pages := Natural (Mem_Header.Page_Count);
      Process_Count := Natural (Mem_Header.Process_Count);

      if Mem_Pages
        /= Process_Count + 1 + Natural (Mem_Header.Usage_Pages)
        or else First + Mem_Pages - 1 > Pages
      then
         Report_Bad_Entry (Location, "memory tables page count is wrong");
         return False;
      end if;

      --  Mem may have a process that the kernel did not save, because it
      --  was still being launched or had exited (#543, #703), but every
      --  process that the kernel saved must be in mem's tables.

      if Process_Count < Kernel_Oid_Count
        or else Process_Count > Rose.Checkpoints.Max_Saved_Processes
      then
         Report_Bad_Entry
           (Location, "memory and kernel tables have different processes");
         return False;
      end if;

      declare
         use type System.Address;
         Table : constant System.Address :=
                   Reserve_Table
                     (Location, Process_Count * Pid_Array'Component_Size / 8);
      begin
         if Table = System.Null_Address then
            return False;
         end if;
         Mem_Pids := Pid_Pointers.To_Pointer (Table);
      end;

      for I in 1 .. Process_Count loop
         Read_Page (Reader, Location, First + I, Page);

         if Has_Error
           or else Mem_Process.Magic /= Rose.Checkpoints.Mem_Process_Magic
           or else Mem_Process.Segment_Count
             > Rose.Checkpoints.Max_Saved_Segments
         then
            Report_Bad_Entry (Location, "bad memory process record");
            return False;
         end if;

         if Is_Mem_Process (Mem_Process.Mem_Pid) then
            Report_Bad_Entry
              (Location, "memory and kernel tables have different processes");
            return False;
         end if;

         if Is_Kernel_Process (Mem_Process.Oid) then
            Matched := Matched + 1;
         end if;

         for S in 1 .. Natural (Mem_Process.Segment_Count) loop
            declare
               Segment : Rose.Checkpoints.Saved_Segment renames
                           Mem_Process.Segments (S);
            begin
               if (Segment.Region_Base /= 0
                   or else Segment.Region_Bound /= 0)
                 and then not Is_Region
                   (Segment.Region_Base, Segment.Region_Bound)
               then
                  Report_Bad_Entry
                    (Location,
                     "a segment's region is not in the storage tables");
                  return False;
               end if;
            end;
         end loop;

         Mem_Pid_Count := Mem_Pid_Count + 1;
         Mem_Pids (Mem_Pid_Count) := Mem_Process.Mem_Pid;
      end loop;

      if Matched /= Kernel_Oid_Count then
         Report_Bad_Entry
           (Location, "memory and kernel tables have different processes");
         return False;
      end if;

      return True;
   end Check_Mem_Tables;

   ------------------------
   -- Check_Store_Tables --
   ------------------------

   function Check_Store_Tables
     (Reader      : Log_Reader_Client;
      Location    : Rose.Words.Word_64;
      Pages       : Natural;
      First       : Positive;
      Store_Pages : out Natural)
      return Boolean
   is
      Count      : Natural;
      Bank_Pages : Natural;
      Bank_Count : Natural;
      Gen_Pages  : Natural;
      --  Both kinds' pages of generations, after the header (#1534).
   begin
      Store_Pages := 0;
      Region_Count := 0;

      if First > Pages then
         Report_Bad_Entry (Location, "no storage tables");
         return False;
      end if;

      Read_Page (Reader, Location, First, Page);

      if Has_Error
        or else Store_Header.Magic /= Rose.Checkpoints.Store_Table_Magic
      then
         Report_Bad_Entry (Location, "expected the storage server's tables");
         return False;
      end if;

      if Store_Header.Version
        not in Rose.Checkpoints.Oldest_Store_Table_Version
             .. Rose.Checkpoints.Store_Table_Version
      then
         Refuse_Version
           (Location, "storage tables", Store_Header.Version,
            Rose.Checkpoints.Store_Table_Version);
         return False;
      end if;

      Store_Pages := Natural (Store_Header.Page_Count);
      Count := Natural (Store_Header.Region_Count);
      Bank_Pages := Natural (Store_Header.Bank_Page_Count);
      Bank_Count := Natural (Store_Header.Bank_Count);
      Gen_Pages :=
        Rose.Checkpoints.Store_Generation_Pages
          (Version         => Store_Header.Version,
           Page_Count      => Store_Header.Page_Count,
           Region_Count    => Store_Header.Region_Count,
           Bank_Page_Count => Store_Header.Bank_Page_Count);

      --  The block map is a tree on the backing stores, which the store
      --  reads itself (ADR 0038); the header names its root.

      if Store_Header.Tree_Height = 0
        or else Store_Header.Image_Copy > 1
        or else Store_Header.Tree_Root = 0
      then
         Report_Bad_Entry (Location, "storage tables name no block map");
         return False;
      end if;

      if Count > Max_Regions
        or else Gen_Pages = 0
        or else (Store_Header.Version /= 8 and then Gen_Pages mod 2 /= 0)
        or else Store_Pages
          /= 1 + Gen_Pages
             + (Count + Rose.Checkpoints.Regions_Per_Page - 1)
               / Rose.Checkpoints.Regions_Per_Page
               + Bank_Pages
        or else Bank_Count = 0
        or else Bank_Pages
          /= (Bank_Count + Rose.Checkpoints.Banks_Per_Page - 1)
             / Rose.Checkpoints.Banks_Per_Page
        or else First + Store_Pages - 1 > Pages
      then
         Report_Bad_Entry (Location, "storage tables page count is wrong");
         return False;
      end if;

      for I in 1 .. Count loop
         if (I - 1) mod Rose.Checkpoints.Regions_Per_Page = 0 then
            Read_Page
              (Reader, Location,
               First + 1 + Gen_Pages
               + (I - 1) / Rose.Checkpoints.Regions_Per_Page, Page);
            if Has_Error then
               Report_Bad_Entry (Location, "cannot read storage tables");
               return False;
            end if;
         end if;

         declare
            Region : Rose.Checkpoints.Saved_Region renames
                       Region_Table.Regions
                         ((I - 1) mod Rose.Checkpoints.Regions_Per_Page + 1);
         begin
            if Region.Index = 0
              or else Region.Root = 0
              or else Region.Bound < Region.Base
            then
               Report_Bad_Entry (Location, "bad storage region");
               return False;
            end if;

            Region_Count := Region_Count + 1;
            Regions (Region_Count) := (Region.Base, Region.Bound);
         end;
      end loop;

      return True;
   end Check_Store_Tables;

   ---------------------
   -- Find_Checkpoint --
   ---------------------

   function Find_Checkpoint
     (Reader_Cap : Rose.Capabilities.Capability)
      return Rose.Words.Word_64
   is
      Reader     : Log_Reader_Client;
      Location   : Rose.Words.Word_64;
      Last       : Rose.Words.Word_64 := 0;
      Latest     : Rose.Words.Word_64 := 0;
      Count      : Natural := 0;
      Bad        : Natural := 0;
      First      : Rose.Words.Word_64;
      Restorable : Boolean := False;
   begin
      Refused_Count := 0;
      Last_Summary := (others => <>);
      Open (Reader, Reader_Cap);

      --  The log server lists no entries of a later release's log, and
      --  doesn't write over it. That is a system too, which this boot
      --  set neither restores nor installs over (#1953).

      Later_Log := Newer_Log (Reader);
      if Later_Log then
         Rose.Console_IO.Put_Line
           ("restore: log: hd0's log was written by a later release");
         return 0;
      end if;

      --  Read_Page returns its page in the invocation buffer.  The
      --  installer doesn't expect one, so it is only set while the log
      --  is read.

      Rose.System_Calls.Use_Buffer (Page'Address, Page'Length);

      --  Every entry is checked, but only one from First_Checkpoint on
      --  can be the checkpoint: an older one's index can name pages that
      --  the memory server's cleaning has freed (#953).

      First := First_Checkpoint (Reader);
      Location := First_Entry (Reader);
      while Location /= 0 loop
         Count := Count + 1;
         if Location = First then
            Restorable := True;
         end if;
         declare
            Mark : constant Restore.Heap.Mark := Restore.Heap.Current;
            Good : constant Boolean := Check_Entry (Reader, Location);
         begin

            --  The entry's tables of processes are no use once it has
            --  been checked.

            Restore.Heap.Release (Mark);

            if Good then
               if Restorable then
                  Latest := Location;
               end if;
            else
               Bad := Bad + 1;
            end if;
         end;
         Last := Location;
         Location := Next_Entry (Reader, Location);
      end loop;

      Rose.Console_IO.Put ("restore: log: ");
      Rose.Console_IO.Put (Count);
      Rose.Console_IO.Put (if Count = 1 then " entry" else " entries");

      if Count > 0 then
         declare
            Last_Pages : constant Natural := Page_Count (Reader, Last);
         begin
            Rose.Console_IO.Put ("; last at ");
            Rose.Console_IO.Put (Natural (Last));
            Rose.Console_IO.Put (" (");
            Rose.Console_IO.Put (Last_Pages);
            Rose.Console_IO.Put
              (if Last_Pages = 1 then " page)" else " pages)");
         end;
         if Bad = 0 then
            Rose.Console_IO.Put ("; all consistent");
         else
            if Bad > Refused_Count then
               Rose.Console_IO.Put ("; ");
               Rose.Console_IO.Put (Bad - Refused_Count);
               Rose.Console_IO.Put (" inconsistent");
            end if;
            if Refused_Count > 0 then
               Rose.Console_IO.Put ("; ");
               Rose.Console_IO.Put (Refused_Count);
               Rose.Console_IO.Put (" not readable by this boot set");
            end if;
         end if;
      end if;
      Rose.Console_IO.New_Line;

      if Last /= Last_Entry (Reader) then
         Rose.Console_IO.Put ("restore: log: last entry should be ");
         Rose.Console_IO.Put (Natural (Last_Entry (Reader)));
         Rose.Console_IO.New_Line;
      end if;

      if Count > 0 and then First /= First_Entry (Reader) then
         if Restorable then
            Rose.Console_IO.Put ("restore: log: entries from ");
            Rose.Console_IO.Put (Natural (First));
            Rose.Console_IO.Put_Line (" can be restored");
         else
            Rose.Console_IO.Put_Line
              ("restore: log: no entry can be restored");
         end if;
      end if;

      if Refused_Count > 0 then
         Latest := 0;
      end if;

      if Latest /= 0 then
         Rose.Console_IO.Put ("restore: log: checkpoint at ");
         Rose.Console_IO.Put (Natural (Latest));
         Rose.Console_IO.New_Line;
      end if;

      Rose.System_Calls.Use_Buffer (System.Null_Address, 0);
      return Latest;
   end Find_Checkpoint;

   -------------------------
   -- Interfaces_Readable --
   -------------------------

   function Interfaces_Readable return Boolean is
      use Rose.Interface_Level;
      use type Rose.Words.Word_16;
   begin
      return Kernel_Header.Interface_Major = Series_Major
        and then Kernel_Header.Interface_Minor = Series_Minor
        and then (Kernel_Header.Interface_Level < Level
                  or else (Kernel_Header.Interface_Level = Level
                           and then Kernel_Header.Interface_Hash = Hash));
   end Interfaces_Readable;

   ----------------------
   -- Put_Architecture --
   ----------------------

   procedure Put_Architecture (Architecture : Rose.Words.Word_32) is
   begin
      case Architecture is
         when Rose.Checkpoints.Architecture_I686 =>
            Rose.Console_IO.Put ("i686");
         when Rose.Checkpoints.Architecture_X86_64 =>
            Rose.Console_IO.Put ("x86_64");
         when others =>
            Rose.Console_IO.Put ("machine ");
            Rose.Console_IO.Put (Architecture);
      end case;
   end Put_Architecture;

   --------------------
   -- Put_Last_Entry --
   --------------------

   procedure Put_Last_Entry is
   begin
      if Later_Log then
         Rose.Console_IO.Put_Line
           ("restore: hd0 has a log written by a later release");
         return;
      end if;

      if Last_Summary.Location = 0 then
         return;
      end if;

      Rose.Console_IO.Put ("restore: hd0 has a checkpoint at ");
      Rose.Console_IO.Put (Natural (Last_Summary.Location));
      Rose.Console_IO.Put (": kernel tables version ");
      Rose.Console_IO.Put (Natural (Last_Summary.Version));
      if Last_Summary.Version in
        Rose.Checkpoints.Oldest_Kernel_Table_Version
          .. Rose.Checkpoints.Kernel_Table_Version
      then
         Rose.Console_IO.Put (" for ");
         Put_Architecture (Last_Summary.Architecture);
         Rose.Console_IO.Put (", interfaces ");
         Rose.Console_IO.Put (Natural (Last_Summary.Interface_Major));
         Rose.Console_IO.Put (".");
         Rose.Console_IO.Put (Natural (Last_Summary.Interface_Minor));
         Rose.Console_IO.Put (" level ");
         Rose.Console_IO.Put (Natural (Last_Summary.Interface_Level));
      end if;
      Rose.Console_IO.New_Line;
   end Put_Last_Entry;

   -------------------------
   -- Refuse_Architecture --
   -------------------------

   procedure Refuse_Architecture
     (Location     : Rose.Words.Word_64;
      Architecture : Rose.Words.Word_32)
   is
   begin
      Refused_Count := Refused_Count + 1;
      Rose.Console_IO.Put ("restore: log: entry at ");
      Rose.Console_IO.Put (Natural (Location));
      Rose.Console_IO.Put (": written for ");
      Put_Architecture (Architecture);
      Rose.Console_IO.Put ("; this boot set is for ");
      Put_Architecture (Rose.Checkpoints.This_Architecture);
      Rose.Console_IO.New_Line;
   end Refuse_Architecture;

   -----------------------
   -- Refuse_Interfaces --
   -----------------------

   procedure Refuse_Interfaces (Location : Rose.Words.Word_64) is
   begin
      Refused_Count := Refused_Count + 1;
      Rose.Console_IO.Put ("restore: log: entry at ");
      Rose.Console_IO.Put (Natural (Location));
      Rose.Console_IO.Put (": interfaces ");
      Rose.Console_IO.Put (Natural (Kernel_Header.Interface_Major));
      Rose.Console_IO.Put (".");
      Rose.Console_IO.Put (Natural (Kernel_Header.Interface_Minor));
      Rose.Console_IO.Put (" level ");
      Rose.Console_IO.Put (Natural (Kernel_Header.Interface_Level));
      if Kernel_Header.Interface_Level = Rose.Interface_Level.Level then
         Rose.Console_IO.Put (" with other endpoint ids");
      end if;
      Rose.Console_IO.Put ("; this boot set has ");
      Rose.Console_IO.Put (Natural'(Rose.Interface_Level.Series_Major));
      Rose.Console_IO.Put (".");
      Rose.Console_IO.Put (Natural'(Rose.Interface_Level.Series_Minor));
      Rose.Console_IO.Put (" level ");
      Rose.Console_IO.Put (Natural'(Rose.Interface_Level.Level));
      Rose.Console_IO.New_Line;
   end Refuse_Interfaces;

   --------------------
   -- Refuse_Version --
   --------------------

   procedure Refuse_Version
     (Location : Rose.Words.Word_64;
      Tables   : String;
      Version  : Rose.Words.Word_32;
      Known    : Rose.Words.Word_32)
   is
   begin
      Refused_Count := Refused_Count + 1;
      Rose.Console_IO.Put ("restore: log: entry at ");
      Rose.Console_IO.Put (Natural (Location));
      Rose.Console_IO.Put (": ");
      Rose.Console_IO.Put (Tables);
      Rose.Console_IO.Put (" version ");
      Rose.Console_IO.Put (Natural (Version));
      Rose.Console_IO.Put ("; this boot set reads version ");
      Rose.Console_IO.Put (Natural (Known));
      Rose.Console_IO.New_Line;
   end Refuse_Version;

   -------------
   -- Refused --
   -------------

   function Refused return Boolean is
   begin
      return Refused_Count > 0 or else Later_Log;
   end Refused;

   ----------------------
   -- Report_Bad_Entry --
   ----------------------

   procedure Report_Bad_Entry
     (Location : Rose.Words.Word_64;
      Message  : String)
   is
   begin
      Rose.Console_IO.Put ("restore: log: entry at ");
      Rose.Console_IO.Put (Natural (Location));
      Rose.Console_IO.Put (": ");
      Rose.Console_IO.Put_Line (Message);
   end Report_Bad_Entry;

   -------------------
   -- Report_Layout --
   -------------------

   procedure Report_Layout
     (Location : Rose.Words.Word_64;
      Status   : Restore.Entries.Layout_Status)
   is
      use Restore.Entries;
   begin
      case Status is
         when Found =>
            null;
         when Other_Version =>
            Report_Bad_Entry
              (Location, "memory tables of another version, or no index");
         when No_Kernel_Tables =>
            Report_Bad_Entry (Location, "expected the kernel's tables");
         when No_Store_Tables =>
            Report_Bad_Entry (Location, "expected the storage tables");
         when No_Memory_Tables =>
            Report_Bad_Entry
              (Location, "expected the memory server's tables");
         when Runs_Past_Entry =>
            Report_Bad_Entry (Location, "its tables run past the entry");
      end case;
   end Report_Layout;

   -------------------
   -- Reserve_Table --
   -------------------

   function Reserve_Table
     (Location : Rose.Words.Word_64;
      Bytes    : Natural)
      return System.Address
   is
      Address : System.Address;
      Success : Boolean;
   begin
      Restore.Heap.Reserve (Bytes, Address, Success);
      if not Success then
         Rose.Console_IO.Put ("restore: log: entry at ");
         Rose.Console_IO.Put (Natural (Location));
         Rose.Console_IO.Put_Line
           (": no room in the heap for its tables of processes");
         return System.Null_Address;
      end if;
      return Address;
   end Reserve_Table;

end Restore.Checkpoint_Log;
