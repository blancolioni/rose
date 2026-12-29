with Rose.Words;

with Rose.System_Calls.Server;

with Rose.Console_IO;

with Rose.Containers.Bounded_Hashed_Maps;
with Rose.Containers.Queues;

package body IsoFS.Directories is

   use Rose.Interfaces.Storage.Block_Array;
   use Rose.Words;

   Max_Directory_Entries : constant := 512;
   --  Directory records: one for each entry, with "." and "..", of every
   --  directory that has been read (#651).

   Max_Files       : constant := 512;
   --  Every file opened, which keeps its entry: the install opens each
   --  program's image and its .caps, if it has one (#2117), each library
   --  file, and then the boot loader's files.
   --  64 ran out once trellis (#583) and virtio_net (#295) were both
   --  installed, and boot.fat couldn't be opened; 256 ran out once the
   --  install list had the fixture source and its indexes (#2390), and
   --  the last library files, the packages and the boot loader couldn't
   --  be.
   Max_Readers     : constant := 20;

   Block_Device : Rose.Interfaces.Storage.Block_Array.Client
     .Block_Array_Client;

   subtype ISO_Sector is
     System.Storage_Elements.Storage_Array
       (1 .. ISO_Sector_Size);

   function To_Hash_Type
     (Sector : Rose.Words.Word_32)
      return Rose.Containers.Hash_Type
   is (Rose.Containers.Hash_Type (Sector));

   type Cache_Element is
      record
         Tick   : Rose.Words.Word_32 := 0;
         Sector : ISO_Sector         := (others => 0);
      end record;

   package Sector_Cache is
     new Rose.Containers.Bounded_Hashed_Maps
       (Capacity     => 100,
        Modulus      => 317,
        Key_Type     => Rose.Words.Word_32,
        Element_Type => Cache_Element,
        Hash         => To_Hash_Type);

   Cache_Item   : Cache_Element;
   Read_Data    : ISO_Sector;
   Root_Data    : ISO_Sector;
   Scan_Data    : ISO_Sector;
   --  Sectors, here rather than on the stack, which is a page in the boot
   --  servers (#1004). Each is used by one subprogram, which can't call
   --  itself (No_Recursion): Read_Sector, Read, Read_Root_Directory and
   --  Scan_Directory_Entries.

   package Sector_Cache_Queues is
     new Rose.Containers.Queues
       (Rose.Words.Word_32,
        Rose.Words.Word_32,
        Rose.Words."<",
        Rose.Words."=");

   Sector_Map   : Sector_Cache.Map;
   Sector_Queue : Sector_Cache_Queues.Queue (100);
   Next_Tick    : Word_32 := 0;

   procedure Read_Sector
     (Address : Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
      Sector  : out ISO_Sector);

   type Directory_Date_Time is array (1 .. 7) of Word_8;

   type Directory_Entry is
      record
         Length                           : Word_8;
         Extended_Attribute_Record_Length : Word_8;
         Extent_Location_LSB              : Word_32;
         Extent_Location_MSB              : Word_32;
         Extent_Size_LSB                  : Word_32;
         Extent_Size_MSB                  : Word_32;
         Recording_Date_Time              : Directory_Date_Time;
         File_Flags                       : Word_8;
         Interleaved_File_Unit_Size       : Word_8;
         Interleaved_Gap_Size             : Word_8;
         Volume_Sequence_LSB              : Word_16;
         Volume_Sequence_MSB              : Word_16;
         File_Identifier_Length           : Word_8;
      end record
   with Pack, Size => 33 * 8;

   type Primary_Volume_Sector is
      record
         Sector_Type                   : Word_8;
         Standard_Identifier           : String (1 .. 5);
         Version                       : Word_8;
         Unused_1                      : Word_8;
         System_Identifier             : String (1 .. 32);
         Volume_Identifier             : String (1 .. 32);
         Unused_2                      : Word_64;
         Volume_Space_Size_LSB         : Word_32;
         Volume_Space_Size_MSB         : Word_32;
         Unused_3                      : String (1 .. 32);
         Volume_Set_Size_LSB           : Word_16;
         Volume_Set_Size_MSB           : Word_16;
         Volume_Seq_Nr_LSB             : Word_16;
         Volume_Seq_Nr_MSB             : Word_16;
         Logical_Block_Size_LSB        : Word_16;
         Logical_Block_Size_MSB        : Word_16;
         Path_Table_Size_LSB           : Word_32;
         Path_Table_Size_MSB           : Word_32;
         L_Path_Table_Address          : Word_32;
         Optional_L_Path_Table_Address : Word_32;
         M_Path_Table_Address          : Word_32;
         Optional_M_Path_Table_Address : Word_32;
         Root_Directory_Entry          : Directory_Entry;
         Empty_Root_Directory_Name     : Word_8;
         Volume_Set_Identifier         : String (1 .. 128);
         Publisher_Identifier          : String (1 .. 128);
         Data_Preparer_Identifier      : String (1 .. 128);
         Application_Identifier        : String (1 .. 128);
         Copyright_File_Identifier     : String (1 .. 38);
         Abstract_File_Identifier      : String (1 .. 36);
         Bibliographic_File_Identifier : String (1 .. 37);
         Create_Date_Time              : String (1 .. 17);
         Modification_Date_Time        : String (1 .. 17);
         Expiration_Date_Time          : String (1 .. 17);
         Effective_Date_Time           : String (1 .. 17);
         File_Structure_Version        : Word_8;
         Unused_4                      : Word_8;
         Available                     : String (1 .. 512);
         Reserved                      : String (1 .. 653);
      end record
     with Pack, Size => 2048 * 8;

   type Directory_Caps_Record is
      record
         Valid, Filled         : Boolean := False;
         First_Child           : Directory_Type := No_Directory;
         Parent                : Directory_Type := No_Directory;
         Parent_Index          : Natural := 0;
         Child_Count           : Natural := 0;
         Sector_Address        : Block_Address_Type;
         Entry_Record          : Directory_Entry;
         Directory_Interface   : Rose.Capabilities.Capability := 0;
         Tree_Interface        : Rose.Capabilities.Capability := 0;
      end record;

   type Directory_Caps_Array is
     array (Directory_Type range 1 .. Max_Directory_Entries)
     of Directory_Caps_Record;

   Directory_Caps : Directory_Caps_Array;
   Directory_Count : Directory_Type := 0;

   --  Files that have been asked for, each identified by its position in
   --  the table. A file is found again by its extent.

   type File_Record is
      record
         Start_Address : Rose.Words.Word := 0;
         Length        : Rose.Words.Word := 0;
         Recorded      : Rose.Words.Word_64 := 0;
         --  Its recording date, as To_Time gives it.
      end record;

   type File_Array is array (1 .. Max_Files) of File_Record;

   Files      : File_Array;
   File_Count : Natural := 0;

   --  Readers (ADR 0009), each with its own position. Identifiers are
   --  never used again, so a cap to a released reader finds no reader.

   No_Reader : constant Rose.Objects.Capability_Identifier := 0;

   type Reader_Record is
      record
         Identifier : Rose.Objects.Capability_Identifier := No_Reader;
         File       : Natural := 0;
         Current    : Rose.Words.Word := 0;
      end record;

   type Reader_Array is array (1 .. Max_Readers) of Reader_Record;

   Readers         : Reader_Array;
   Next_Identifier : Rose.Objects.Capability_Identifier := 1;

   function Find_Reader
     (Reader : Rose.Objects.Capability_Identifier)
      return Natural;
   --  The slot of Reader, or 0 if there is no such reader.

   procedure Read_Root_Directory
     (Device : Client.Block_Array_Client);

   function To_Time
     (Date : Directory_Date_Time)
      return Rose.Words.Word_64;
   --  Date, a directory record's recording date and time (ECMA-119,
   --  9.1.5: years since 1900, month, day, hour, minute, second, and the
   --  offset from UTC in quarter hours, signed), in nanoseconds since
   --  1970-01-01 00:00:00 UTC. 0 if Date is out of range, or before
   --  then. Only 32-bit division is used: the kernel run-time system has
   --  no 64-bit division.

   function New_Cap
     (Directory : Directory_Type;
      Endpoint  : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is (Rose.System_Calls.Server.Create_Endpoint
       (Create_Endpoint_Cap, Endpoint,
        Rose.Objects.Capability_Identifier (Directory)));

   procedure Create_Cap_Record
     (Directory : Directory_Type;
      Sector    : Block_Address_Type;
      Dir_Entry : Directory_Entry);

   procedure Check_Cap_Record
     (Directory : Directory_Type);

   procedure Scan_Directory_Entries
     (Directory : Directory_Type;
      Process   : not null access
        procedure (Rec : Directory_Entry;
                   Name : String));

   procedure Get_Child_Entry
     (Parent      : Directory_Type;
      Child_Index : Positive;
      Child_Entry : out Directory_Entry);

   procedure Get_Rock_Ridge_Name
     (Sector        : ISO_Sector;
      Start         : System.Storage_Elements.Storage_Offset;
      Record_Length : System.Storage_Elements.Storage_Count;
      Name          : out String;
      Last          : out Natural);
   --  Look for a Rock Ridge NM entry in the system use area of the
   --  directory record at Sector (Start).  If found, Name (1 .. Last)
   --  contains the alternate name; otherwise Last is zero.

--     function Get_Directory_From_Address
--       (Address : Rose.Devices.Block.Block_Address_Type)
--        return Directory_Type;

   ----------------------
   -- Check_Cap_Record --
   ----------------------

   procedure Check_Cap_Record
     (Directory : Directory_Type)
   is
      Caps : Directory_Caps_Record renames Directory_Caps (Directory);
   begin
      if not Caps.Filled then
         declare
            Child_Entry : Directory_Entry;
         begin
            Get_Child_Entry (Caps.Parent, Caps.Parent_Index, Child_Entry);
            Create_Cap_Record
              (Directory, Caps.Sector_Address, Child_Entry);
         end;

      end if;
   end Check_Cap_Record;

   -----------------------
   -- Create_Cap_Record --
   -----------------------

   procedure Create_Cap_Record
     (Directory : Directory_Type;
      Sector    : Block_Address_Type;
      Dir_Entry : Directory_Entry)
   is
      use Rose.Interfaces.Files.Directory;

      Caps : Directory_Caps_Record renames
               Directory_Caps (Directory);

      function New_Cap
        (EP : Rose.Objects.Endpoint_Id)
               return Rose.Capabilities.Capability
      is (New_Cap (Directory, EP));

      Full : Boolean := False;
      --  Set when an entry has no room in Directory_Caps

      procedure Add_Child_Entry
        (Rec  : Directory_Entry;
         Name : String);

      ---------------------
      -- Add_Child_Entry --
      ---------------------

      procedure Add_Child_Entry
        (Rec  : Directory_Entry;
         Name : String)
      is
         pragma Unreferenced (Name);
      begin

         --  Without a record, the entry is left out of Child_Count, so
         --  the children that have records stay contiguous from
         --  First_Child.

         if Directory_Count >= Max_Directory_Entries then
            Full := True;
            return;
         end if;

         declare
            New_D    : constant Directory_Type :=
                         Directory_Count + 1;
            New_Caps : Directory_Caps_Record renames
                         Directory_Caps (New_D);
         begin
            if Caps.First_Child = No_Directory then
               Caps.First_Child := New_D;
            end if;
            New_Caps.Valid := True;
            New_Caps.Sector_Address :=
              Block_Address_Type (Rec.Extent_Location_LSB);
            New_Caps.Parent := Directory;

            Directory_Count := Directory_Count + 1;
            Caps.Child_Count := Caps.Child_Count + 1;
            New_Caps.Parent_Index := Caps.Child_Count;
         end;
      end Add_Child_Entry;

   begin
      Caps :=
        (Caps with delta
           Filled                => True,
           Entry_Record          => Dir_Entry,
           First_Child           => No_Directory,
           Child_Count           => 0,
           Sector_Address        => Sector,
           Directory_Interface   =>
              New_Cap (Directory_Interface),
           Tree_Interface        =>
              New_Cap (Rose.Interfaces.Files.Directory.Tree_Interface));

      Scan_Directory_Entries (Directory, Add_Child_Entry'Access);

      if Full then
         Rose.Console_IO.Put_Line
           ("isofs: directory table full; entries of a directory"
            & " are missing");
      end if;

   end Create_Cap_Record;

   ---------------
   -- File_Size --
   ---------------

   function File_Size
     (File : Positive)
      return System.Storage_Elements.Storage_Count
   is (if File > File_Count then 0
       else System.Storage_Elements.Storage_Count (Files (File).Length));

   ---------------
   -- File_Time --
   ---------------

   function File_Time
     (File : Positive)
      return Rose.Words.Word_64
   is (if File > File_Count then 0 else Files (File).Recorded);

   -----------------
   -- Find_Reader --
   -----------------

   function Find_Reader
     (Reader : Rose.Objects.Capability_Identifier)
      return Natural
   is
      use type Rose.Objects.Capability_Identifier;
   begin
      if Reader /= No_Reader then
         for Slot in Readers'Range loop
            if Readers (Slot).Identifier = Reader then
               return Slot;
            end if;
         end loop;
      end if;
      return 0;
   end Find_Reader;

   -------------------------
   -- Get_Child_Directory --
   -------------------------

   function Get_Child_Directory
     (Parent     : Directory_Type;
      Child_Name : String)
      return Directory_Type
   is
      pragma Unreferenced (Parent, Child_Name);
   begin
      return No_Directory;
   end Get_Child_Directory;

   -------------------------
   -- Get_Child_Directory --
   -------------------------

   function Get_Child_Directory
     (Parent : Directory_Type;
      Index  : Positive)
      return Directory_Type
   is
   begin
      if Index <= Directory_Caps (Parent).Child_Count then
         declare
            Child : constant Directory_Type :=
                      Directory_Caps (Parent).First_Child
                      + Directory_Type (Index) - 1;
         begin
            Check_Cap_Record (Child);
            return Child;
         end;
      else
         return No_Directory;
      end if;
   end Get_Child_Directory;

   ---------------------
   -- Get_Child_Entry --
   ---------------------

   procedure Get_Child_Entry
     (Parent      : Directory_Type;
      Child_Index : Positive;
      Child_Entry : out Directory_Entry)
   is
      Count : Natural := 0;

      procedure Copy_Entry
        (Rec  : Directory_Entry;
         Name : String);

      -------------
      -- Process --
      -------------

      procedure Copy_Entry
        (Rec  : Directory_Entry;
         Name : String)
      is
         pragma Unreferenced (Name);
      begin
         Count := Count + 1;
         if Count = Child_Index then
            Child_Entry := Rec;
         end if;
      end Copy_Entry;

   begin
      Scan_Directory_Entries (Parent, Copy_Entry'Access);
   end Get_Child_Entry;

   -----------------------------
   -- Get_Directory_Interface --
   -----------------------------

   function Get_Directory_Interface
     (Directory             : Directory_Type)
      return Rose.Capabilities.Capability
   is
      Caps : Directory_Caps_Record renames Directory_Caps (Directory);
   begin
      return Caps.Directory_Interface;
   end Get_Directory_Interface;

   ------------------------
   -- Get_Directory_Time --
   ------------------------

   function Get_Directory_Time
     (Directory : Directory_Type)
      return Rose.Words.Word_64
   is
   begin
      Check_Cap_Record (Directory);
      return To_Time
        (Directory_Caps (Directory).Entry_Record.Recording_Date_Time);
   end Get_Directory_Time;

   ---------------------
   -- Get_Entry_Count --
   ---------------------

   function Get_Entry_Count
     (Directory : Directory_Type)
      return Natural
   is
      Count : Natural := 0;

      procedure Process
        (Rec  : Directory_Entry;
         Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec  : Directory_Entry;
         Name : String)
      is
         pragma Unreferenced (Rec, Name);
      begin
         Count := Count + 1;
      end Process;

   begin
      Scan_Directory_Entries (Directory, Process'Access);
      return Count;
   end Get_Entry_Count;

   --------------------
   -- Get_Entry_Kind --
   --------------------

   function Get_Entry_Kind
     (Directory : Directory_Type;
      Index     : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind
   is
      Count : Natural := 0;
      Kind  : Rose.Interfaces.Files.Directory.File_Kind :=
                Rose.Interfaces.Files.Directory.Ordinary_File;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Entry_Name);
      begin
         Count := Count + 1;
         if Count = Index then
            if (Rec.File_Flags and 2) = 2 then
               Kind := Rose.Interfaces.Files.Directory.Directory;
            else
               Kind := Rose.Interfaces.Files.Directory.Ordinary_File;
            end if;
         end if;
      end Process;

   begin
      Scan_Directory_Entries (Directory, Process'Access);
      return Kind;
   end Get_Entry_Kind;

   --------------------
   -- Get_Entry_Name --
   --------------------

   procedure Get_Entry_Name
     (Directory : Directory_Type;
      Index     : Positive;
      Name      : out String;
      Last      : out Natural)
   is
      Count : Natural := 0;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Rec);
      begin
         Count := Count + 1;
         if Count = Index then
            if Index <= 2 then
               if Name'Length > 0 then
                  Name (Name'First) := '.';
                  Last := Name'First;
               end if;
               if Index = 2 and then Name'Length > 1 then
                  Name (Name'First + 1) := '.';
                  Last := Name'First + 1;
               end if;
            else
               declare
                  Length : constant Natural :=
                             Natural'Min (Entry_Name'Length,
                                          Name'Length);
               begin
                  for I in 1 .. Length loop
                     Name (I - Name'First + 1) :=
                       Entry_Name (I - Entry_Name'First + 1);
                  end loop;
                  Last := Name'First + Length - 1;
               end;
            end if;
         end if;
      end Process;

   begin
      Last := 0;
      Scan_Directory_Entries (Directory, Process'Access);
   end Get_Entry_Name;

   --------------------
   -- Get_Entry_Size --
   --------------------

   function Get_Entry_Size
     (Directory : Directory_Type;
      Index     : Positive)
      return System.Storage_Elements.Storage_Count
   is
      Count : Natural := 0;
      Size  : Natural := 0;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Entry_Name);
      begin
         Count := Count + 1;
         if Count = Index then
            Size := Natural (Rec.Extent_Size_LSB);
         end if;
      end Process;

   begin
      Scan_Directory_Entries (Directory, Process'Access);
      return System.Storage_Elements.Storage_Count (Size);
   end Get_Entry_Size;

   --------------------
   -- Get_Entry_Time --
   --------------------

   function Get_Entry_Time
     (Directory : Directory_Type;
      Index     : Positive)
      return Rose.Words.Word_64
   is
      Count : Natural := 0;
      Time  : Rose.Words.Word_64 := 0;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Entry_Name);
      begin
         Count := Count + 1;
         if Count = Index then
            Time := To_Time (Rec.Recording_Date_Time);
         end if;
      end Process;

   begin
      Scan_Directory_Entries (Directory, Process'Access);
      return Time;
   end Get_Entry_Time;

   --------------
   -- Get_File --
   --------------

   function Get_File
     (Directory : Directory_Type;
      Index     : Positive)
      return Natural
   is
      Count  : Natural := 0;
      Result : Natural := 0;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Entry_Name);
      begin
         Count := Count + 1;
         if Count /= Index then
            return;
         end if;

         for File in 1 .. File_Count loop
            if Files (File).Start_Address = Word (Rec.Extent_Location_LSB)
            then
               Result := File;
               return;
            end if;
         end loop;

         if File_Count < Max_Files then
            File_Count := File_Count + 1;
            Files (File_Count) :=
              (Start_Address => Word (Rec.Extent_Location_LSB),
               Length        => Word (Rec.Extent_Size_LSB),
               Recorded      => To_Time (Rec.Recording_Date_Time));
            Result := File_Count;
         else
            Rose.Console_IO.Put_Line
              ("isofs: file table full; cannot open a file");
         end if;
      end Process;

   begin
      Scan_Directory_Entries (Directory, Process'Access);
      return Result;
   end Get_File;

   ------------------------------
   -- Get_Identified_Directory --
   ------------------------------

   function Get_Identified_Directory
     (Identifier : Rose.Objects.Capability_Identifier)
      return Directory_Type
   is
      Directory : constant Directory_Type := Directory_Type (Identifier);
   begin
      if Directory in 1 .. Max_Directory_Entries
        and then Directory_Caps (Directory).Valid
      then
         return Directory;
      else
         return No_Directory;
      end if;
   end Get_Identified_Directory;

   -----------------------
   -- Get_Index_By_Name --
   -----------------------

   function Get_Index_By_Name
     (Directory : Directory_Type;
      Name      : String)
     return Natural
   is
      Count  : Natural := 0;
      Result : Natural := 0;

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String);

      -------------
      -- Process --
      -------------

      procedure Process
        (Rec        : Directory_Entry;
         Entry_Name : String)
      is
         pragma Unreferenced (Rec);
      begin
         Count := Count + 1;
         if Count > 2
           and then Result = 0
         then
            if Result = 0
              and then Entry_Name'Length = Name'Length
            then
               declare
                  Match : Boolean := True;
               begin
                  for I in Entry_Name'Range loop
                     if Entry_Name (I) /= Name (I - Name'First + 1) then
                        Match := False;
                        exit;
                     end if;
                  end loop;
                  if Match then
                     Result := Count;
                  end if;
               end;
            end if;
         end if;
      end Process;

   begin
      if Name = "." then
         return 1;
      elsif Name = ".." then
         return 2;
      end if;

      Scan_Directory_Entries (Directory, Process'Access);
      return Result;
   end Get_Index_By_Name;

   -------------------------
   -- Get_Rock_Ridge_Name --
   -------------------------

   procedure Get_Rock_Ridge_Name
     (Sector        : ISO_Sector;
      Start         : System.Storage_Elements.Storage_Offset;
      Record_Length : System.Storage_Elements.Storage_Count;
      Name          : out String;
      Last          : out Natural)
   is
      use System.Storage_Elements;
      Identifier_Length : constant Storage_Count :=
                            Storage_Count (Sector (Start + 32));
      Record_End        : constant Storage_Offset :=
                            Start + Record_Length - 1;
      Position          : Storage_Offset :=
                            Start + 33 + Identifier_Length;
   begin
      Last := 0;

      --  the identifier is padded to an even length
      if Identifier_Length mod 2 = 0 then
         Position := Position + 1;
      end if;

      while Position + 3 <= Record_End loop
         declare
            Sig_1        : constant Character :=
                             Character'Val (Sector (Position));
            Sig_2        : constant Character :=
                             Character'Val (Sector (Position + 1));
            Entry_Length : constant Storage_Count :=
                             Storage_Count (Sector (Position + 2));
         begin
            exit when Entry_Length < 4
              or else Position + Entry_Length - 1 > Record_End;

            if Sig_1 = 'N' and then Sig_2 = 'M'
              and then Entry_Length >= 5
            then
               declare
                  Flags : constant Word_8 := Word_8 (Sector (Position + 4));
               begin
                  --  ignore CURRENT and PARENT entries; CONTINUE entries
                  --  are concatenated
                  if (Flags and 6) = 0 then
                     for I in Position + 5 .. Position + Entry_Length - 1 loop
                        exit when Last >= Name'Length;
                        Last := Last + 1;
                        Name (Name'First + Last - 1) :=
                          Character'Val (Sector (I));
                     end loop;
                  end if;
               end;
            end if;

            Position := Position + Entry_Length;
         end;
      end loop;
   end Get_Rock_Ridge_Name;

   ------------------------
   -- Get_Root_Directory --
   ------------------------

   function Get_Root_Directory
     (Device : Client.Block_Array_Client)
      return Directory_Type
   is
   begin
      if not Directory_Caps (Root_Directory).Valid then
         Read_Root_Directory (Device);
      end if;
      if Directory_Caps (Root_Directory).Valid then
         return Root_Directory;
      else
         return No_Directory;
      end if;
   end Get_Root_Directory;

   ------------------------
   -- Get_Tree_Interface --
   ------------------------

   function Get_Tree_Interface
     (Directory : Directory_Type)
      return Rose.Capabilities.Capability
   is
      Caps : Directory_Caps_Record renames Directory_Caps (Directory);
   begin
      return Caps.Tree_Interface;
   end Get_Tree_Interface;

   -----------------
   -- Open_Reader --
   -----------------

   function Open_Reader
     (File : Positive)
      return Rose.Objects.Capability_Identifier
   is
      use type Rose.Objects.Capability_Identifier;
   begin
      if File > File_Count then
         return No_Reader;
      end if;
      for R of Readers loop
         if R.Identifier = No_Reader then
            R := (Identifier => Next_Identifier,
                  File       => File,
                  Current    => 0);
            Next_Identifier := Next_Identifier + 1;
            return R.Identifier;
         end if;
      end loop;
      Rose.Console_IO.Put_Line
        ("isofs: too many open readers; cannot open a reader");
      return No_Reader;
   end Open_Reader;

   ----------
   -- Read --
   ----------

   procedure Read
     (Reader : Rose.Objects.Capability_Identifier;
      Buffer : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Count)
   is
      use System.Storage_Elements;
      Slot           : constant Natural := Find_Reader (Reader);
      Count          : Storage_Count;
      Start_Sector   : Word;
      Current_Sector : Word;
      Current_Offset : Storage_Offset;
      Sector_Data    : ISO_Sector renames Read_Data;
   begin
      Last := Buffer'First - 1;
      if Slot = 0 then
         return;
      end if;

      declare
         R : Reader_Record renames Readers (Slot);
         F : File_Record renames Files (R.File);
      begin
         if R.Current >= F.Length then
            return;
         end if;

         Start_Sector := F.Start_Address + R.Current / ISO_Sector_Size;
         Current_Sector := Start_Sector;
         Current_Offset :=
           Storage_Offset (R.Current mod ISO_Sector_Size) + 1;

         Count := Storage_Count'Min (Buffer'Length,
                                     Storage_Count (F.Length - R.Current));

         Read_Sector (Block_Address_Type (Current_Sector), Sector_Data);

         for I in 1 .. Count loop
            Buffer (Buffer'First + I - 1) :=
              Sector_Data (Storage_Count (Current_Offset));
            Current_Offset := Current_Offset + 1;
            if I < Count and then Current_Offset > ISO_Sector_Size then
               Current_Offset := 1;
               Current_Sector := Current_Sector + 1;
               Read_Sector (Block_Address_Type (Current_Sector), Sector_Data);
            end if;
         end loop;

         R.Current := R.Current + Word (Count);
         Last := Buffer'First + Count - 1;
      end;
   end Read;

   -------------------------
   -- Read_Root_Directory --
   -------------------------

   procedure Read_Root_Directory
     (Device : Client.Block_Array_Client)
   is
      use System.Storage_Elements;
      use Rose.Interfaces.Storage.Block_Array.Client;

      Volume_Index : Block_Address_Type := ISO_First_Volume_Sector;
      Sector_Count : Block_Address_Type;
      Sector_Size  : Block_Size_Type;
      Found        : Boolean := False;
      Buffer       : ISO_Sector renames Root_Data;
   begin

      Get_Parameters (Device, Sector_Count, Sector_Size);

      Block_Device := Device;

      while Volume_Index < Sector_Count
        and then not Found
      loop

         Read_Sector (Volume_Index, Buffer);

         if Buffer (Descriptor_Type_Offset + 1)
           = Primary_Volume_Descriptor
         then
            Found := True;
         else
            Volume_Index := Volume_Index + 1;
         end if;
      end loop;

      if not Found then
         Rose.Console_IO.Put_Line
           ("isofs: cannot find primary volume descriptor");
         return;
      end if;

      declare
         Volume : Primary_Volume_Sector;
         pragma Import (Ada, Volume);
         for Volume'Address use Buffer'Address;
      begin
         Create_Cap_Record
           (Root_Directory, Volume_Index, Volume.Root_Directory_Entry);
      end;

   end Read_Root_Directory;

   -----------------
   -- Read_Sector --
   -----------------

   procedure Read_Sector
     (Address : Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
      Sector  : out ISO_Sector)
   is
      use Sector_Cache_Queues;
      Key : constant Rose.Words.Word_32 := Rose.Words.Word_32 (Address);
      Position : Sector_Cache.Cursor :=
                   Sector_Cache.Find (Sector_Map, Key);
      Item     : Cache_Element renames Cache_Item;

   begin

      Next_Tick := Next_Tick + 1;

      if not Sector_Cache.Has_Element (Position) then
         if Sector_Cache.Is_Full (Sector_Map) then
            declare
               Oldest : Sector_Cache.Cursor :=
                          Sector_Cache.Find
                            (Sector_Map, First_Element (Sector_Queue));
            begin
               Sector_Cache.Delete (Sector_Map, Oldest);
               Delete_First (Sector_Queue);
            end;
         end if;

         Rose.Interfaces.Storage.Block_Array.Client.Read_Blocks
           (Block_Device, Address, 1, Sector);

         Item.Tick := Next_Tick;
         Item.Sector := Sector;

         declare
            Inserted : Boolean;
         begin
            Sector_Cache.Insert
              (Container => Sector_Map,
               Key       => Key,
               New_Item  => Item,
               Position  => Position,
               Inserted  => Inserted);
         end;
      else

         Sector_Cache.Get_Element (Sector_Map, Position, Item);
         Delete (Sector_Queue, Item.Tick);
         Item.Tick := Next_Tick;
         Sector_Cache.Replace_Element (Sector_Map, Position, Item);
         Sector := Item.Sector;

      end if;

      Insert (Sector_Queue, Next_Tick, Key);

   end Read_Sector;

   --------------------
   -- Release_Reader --
   --------------------

   procedure Release_Reader
     (Reader : Rose.Objects.Capability_Identifier)
   is
      Slot : constant Natural := Find_Reader (Reader);
   begin
      if Slot /= 0 then
         Readers (Slot) := (others => <>);
      end if;
   end Release_Reader;

   ----------------------------
   -- Scan_Directory_Entries --
   ----------------------------

   procedure Scan_Directory_Entries
     (Directory : Directory_Type;
      Process   : not null access
        procedure (Rec : Directory_Entry;
                   Name : String))
   is
      use System.Storage_Elements;
      Rec          : Directory_Caps_Record renames Directory_Caps (Directory);
      Dir          : Directory_Entry renames Rec.Entry_Record;
      Location     : Word_32 := Dir.Extent_Location_LSB;
      Length       : constant Word_32 := Dir.Extent_Size_LSB;
      Sector       : ISO_Sector renames Scan_Data;
      Have_Sector  : Boolean := False;
      Position     : Storage_Offset := 1;
      Sector_Start : Storage_Offset;
   begin
      while Position < Storage_Count (Length) loop
         if not Have_Sector then
            Read_Sector (Block_Address_Type (Location), Sector);
            Have_Sector := True;
            Sector_Start := Position - 1;
         end if;

         if Sector (Position - Sector_Start) = 0 then

            --  The rest of the sector is padding. A directory record never
            --  crosses a sector boundary, so the next record, if there is
            --  one, starts the next sector.

            Position := Sector_Start + ISO_Sector_Size + 1;
            Location := Location + 1;
            Have_Sector := False;
         else
            declare
               Start         : constant Storage_Offset :=
                                 Position - Sector_Start;
               Record_Length : constant Storage_Count :=
                                 Storage_Count (Sector (Start));
               Rec           : Directory_Entry;
               pragma Import (Ada, Rec);
               for Rec'Address use Sector (Start)'Address;

               Name_Length : constant Natural :=
                               Natural (Rec.File_Identifier_Length);
               Name_Buffer : String (1 .. 255);
               Name        : String renames Name_Buffer (1 .. Name_Length);
               Last        : Natural := Name'Last;

               RR_Name : String (1 .. 255);
               RR_Last : Natural;
            begin

               for I in Name'Range loop
                  declare
                     Index : constant Storage_Offset :=
                               Start + 32 + Storage_Count (I);
                  begin
                     Name (I) := Character'Val (Sector (Index));
                     if Name (I) = ';' then
                        Last := I - 1;
                        exit;
                     end if;
                  end;
               end loop;

               if Name (Last) = '.' then
                  Last := Last - 1;
               end if;

               Get_Rock_Ridge_Name
                 (Sector, Start, Record_Length, RR_Name, RR_Last);

               if RR_Last > 0 then
                  Process (Rec, RR_Name (1 .. RR_Last));
               else
                  Process (Rec, Name (1 .. Last));
               end if;

               Position := Position + Record_Length;
               if Position - Sector_Start >= Sector'Last then
                  Location := Location + 1;
                  Have_Sector := False;
               end if;
            end;
         end if;

      end loop;
   end Scan_Directory_Entries;

   -----------------
   -- Seek_Reader --
   -----------------

   procedure Seek_Reader
     (Reader : Rose.Objects.Capability_Identifier;
      Offset : Rose.Words.Word_64)
   is
      Slot : constant Natural := Find_Reader (Reader);
   begin
      if Slot /= 0 then
         declare
            Length : constant Word := Files (Readers (Slot).File).Length;
         begin
            Readers (Slot).Current :=
              (if Offset > Word_64 (Length) then Length else Word (Offset));
         end;
      end if;
   end Seek_Reader;

   -------------
   -- To_Time --
   -------------

   --  The days since 1970 are counted from the civil date, with March as
   --  the first month of the year, so that a leap day comes last.

   function To_Time
     (Date : Directory_Date_Time)
      return Rose.Words.Word_64
   is
      Year   : constant Integer := 1900 + Integer (Date (1));
      Month  : constant Integer := Integer (Date (2));
      Day    : constant Integer := Integer (Date (3));
      Hour   : constant Integer := Integer (Date (4));
      Minute : constant Integer := Integer (Date (5));
      Second : constant Integer := Integer (Date (6));
      Offset : constant Integer :=
        (if Date (7) > 127 then Integer (Date (7)) - 256
         else Integer (Date (7)));
      --  Quarter hours east of UTC.
   begin
      if Month not in 1 .. 12 or else Day not in 1 .. 31
        or else Hour > 23 or else Minute > 59 or else Second > 59
      then
         return 0;
      end if;

      declare
         Y      : constant Integer := (if Month <= 2 then Year - 1 else Year);
         Era    : constant Integer := Y / 400;
         Of_Era : constant Integer := Y - Era * 400;
         Shift  : constant Integer := (Month + 9) mod 12;
         In_Year : constant Integer := (153 * Shift + 2) / 5 + Day - 1;
         Of_Era_Days : constant Integer :=
           Of_Era * 365 + Of_Era / 4 - Of_Era / 100 + In_Year;
         Days   : constant Integer := Era * 146_097 + Of_Era_Days - 719_468;
         Within : constant Integer :=
           Hour * 3600 + Minute * 60 + Second - Offset * 900;
      begin
         if Days < 0 or else (Days = 0 and then Within < 0) then
            return 0;
         end if;

         declare
            Seconds : Word_64 := Word_64 (Days) * 86_400;
         begin
            if Within >= 0 then
               Seconds := Seconds + Word_64 (Within);
            else
               Seconds := Seconds - Word_64 (-Within);
            end if;
            return Seconds * 1_000_000_000;
         end;
      end;
   end To_Time;

end IsoFS.Directories;
