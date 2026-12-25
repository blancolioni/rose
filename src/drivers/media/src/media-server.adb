with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Interfaces;
with System.Storage_Elements;

with Rose.Clock;
with Rose.Invocation;
with Rose.Local_Zone;
with Rose.Moments;
with Rose.Objects;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Directory.Server;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Storage.Block_Array;
with Rose.Interfaces.Storage.Block_Device_Events.Client;
with Rose.Interfaces.Storage.Block_Devices.Client;
with Rose.Interfaces.Storage.Removable_Block_Array.Client;
with Rose.Interfaces.Time.Zone;
with Rose.Interfaces.Time.Zones.Client;

with Read_Only_Trees.Services;

with Fat_Trees.Volumes;

with Media.Tree_Services;

package body Media.Server is

   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;
   use type Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
   use type Rose.Interfaces.Storage.Block_Array.Block_Size_Type;
   use type Fat_Trees.Block_Address;

   package Array_Client renames
     Rose.Interfaces.Storage.Removable_Block_Array.Client;
   package Directory_Server renames
     Rose.Interfaces.Files.Kinded_Directory.Server;
   package Directories renames Rose.Interfaces.Files.Kinded_Directory;
   package Services renames Read_Only_Trees.Services;

   subtype Time is Rose.Interfaces.Core.Units.Time;
   subtype Tree_Class is Services.Tree_Class;
   subtype Readable_Class is Services.Readable_Class;
   subtype File_Class is Services.File_Class;
   subtype Directory_Class is Services.Directory_Class;
   subtype Special_Reader_Class is Services.Special_Reader_Class;
   subtype Tree_Entry_Kind is Rose.Interfaces.Common.Tree.Entry_Kind;
   subtype File_Kind is Rose.Interfaces.Files.Directory.File_Kind;

   Context : aliased Rose.Server.Server_Context;

   Gone_Reason : String renames Media.Tree_Services.Gone_Reason;

   --  A stick is a block array of usb-storage's, read through a small
   --  cache of the blocks that a tree reads a few at a time: its boot
   --  sectors, FAT and directories (ADR 0078, section 6). A read of more
   --  than a chunk goes to the stick directly. Nothing here ever writes
   --  to a stick, nor releases its block array, which would eject it for
   --  every holder.

   Max_Sticks    : constant := 16;
   Max_Volumes   : constant := 16;
   Chunk_Bytes   : constant := 4096;
   Cache_Chunks  : constant := 8;

   type Stick_Count is range 0 .. Max_Sticks;
   subtype Stick_Index is Stick_Count range 1 .. Max_Sticks;
   type Volume_Count is range 0 .. Max_Volumes;
   subtype Volume_Index is Volume_Count range 1 .. Max_Volumes;

   type Chunk_Index is range 1 .. Cache_Chunks;

   type Cache_Access is access Storage_Array;

   procedure Free is
     new Ada.Unchecked_Deallocation (Storage_Array, Cache_Access);

   type Chunk_Starts is array (Chunk_Index) of Fat_Trees.Block_Address;
   type Chunk_Flags is array (Chunk_Index) of Boolean;

   type Stick_Source is limited new Fat_Trees.Block_Source with
      record
         Used      : Boolean := False;
         Number    : Rose.Words.Word_32 := 0;
         Client    : Array_Client.Removable_Block_Array_Client;
         Size      : Positive := 512;
         Count     : Fat_Trees.Block_Address := 0;
         Per_Chunk : Positive := 8;
         --  Blocks in a chunk of the cache: 4 KiB of them, or one block
         --  if a block is larger.
         Cache     : Cache_Access;
         --  Cache_Chunks chunks, one after another.
         Starts    : Chunk_Starts := [others => 0];
         Valid     : Chunk_Flags := [others => False];
         Next      : Chunk_Index := 1;
         --  The chunk to fill next, in turn.
      end record;

   overriding function Block_Size (Source : Stick_Source) return Positive
   is (Source.Size);

   overriding function Block_Count
     (Source : Stick_Source)
      return Fat_Trees.Block_Address
   is (Source.Count);

   overriding procedure Read
     (Source : in out Stick_Source;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Ada.Streams.Stream_Element_Array);

   procedure Read_Direct
     (Source : in out Stick_Source'Class;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Storage_Array);
   --  Read Count blocks from Start, from the stick itself.

   type Source_Array is array (Stick_Index) of aliased Stick_Source;

   Sticks : Source_Array;

   --  A volume is an entry of //media: a FAT file system on a stick, or a
   --  stick with none, whose tree is never set, so that every operation
   --  on it fails with the reason. Each has a service, which serves its
   --  tree, and a model, which holds it. Both are reused for the volumes
   --  that come later, so a service's objects of an older epoch are
   --  always of a stick that has gone.

   subtype Media_Service is Media.Tree_Services.Media_Service;

   type Service_Array is
     array (Volume_Index) of aliased Media_Service (Context'Access);
   type Tree_Array is array (Volume_Index) of aliased Fat_Trees.Fat_Tree;

   The_Services : Service_Array;
   Trees        : Tree_Array;

   Max_Name   : constant := 40;
   Max_Reason : constant := 200;

   type Generation_Number is mod 2 ** 32;

   type Root_Object;
   type Root_Access is access Root_Object;

   type Volume_Record is
      record
         Used        : Boolean := False;
         Stick       : Stick_Count := 0;
         Name        : String (1 .. Max_Name) := [others => ' '];
         Name_Last   : Natural := 0;
         Generation  : Generation_Number := 0;
         Root        : Root_Access;
         Came        : Time := 0;
         Reason      : String (1 .. Max_Reason) := [others => ' '];
         Reason_Last : Natural := 0;
         --  Why the volume has no tree, or 0 if it has one.
      end record;

   type Volume_Array is array (Volume_Index) of Volume_Record;

   Volumes : Volume_Array;

   type Order_Array is array (Volume_Index) of Volume_Index;

   Order        : Order_Array := [others => 1];
   Listed_Count : Volume_Count := 0;
   --  //media's entries, in the order of their names' bytes.

   Started_Time : Time := 0;
   Changed_Time : Time := 0;
   --  When media started, and when a stick last came or went: //media's
   --  times.

   --  The root of a volume's tree, which media serves itself, since a
   --  tree's service serves only the objects below it. A volume that
   --  comes gets a root of its own, whose Generation is the volume's: the
   --  root of a stick that has gone is never served again, even when its
   --  volume's slot serves another stick, since only a resource can be
   --  detached.

   type Root_Object is
     limited new Directory_Server.Kinded_Directory_Interface with
      record
         Volume     : Volume_Index := 1;
         Generation : Generation_Number := 0;
      end record;


   function Service_Of
     (Volume     : Volume_Index;
      Generation : Generation_Number)
      return not null Services.Service_Access;
   --  The service of the tree of a root of Volume of Generation, if its
   --  stick is still in. Raises Constraint_Error, saying that the stick
   --  has gone, if not.

   function Service_Of
     (Item : Root_Object'Class)
      return not null Services.Service_Access
   is (Service_Of (Item.Volume, Item.Generation));

   overriding function Tree_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item, Directories.Tree_Interface));

   overriding function Timestamped_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Context, Item, Directories.Timestamped_Interface));

   overriding function Directory_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item));
   --  Kinded_Directory, as its Directory interface, which a client of
   --  Directory can call as one (ADR 0075), as an archive's tree does:
   --  petal holds it as a Kinded_Directory, and asks it for the others.

   overriding function Kinded_Directory_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item));

   overriding function Created
     (Item : in out Root_Object)
      return Time;

   overriding function Modified
     (Item : in out Root_Object)
      return Time;
   --  When the stick came: a FAT root has no entry of its own to give
   --  its times. Raises with the reason if the volume has no tree.

   overriding function Entry_Count
     (Item : in out Root_Object)
      return Natural
   is (Service_Of (Item).Entry_Count);

   overriding function Entry_Name
     (Item  : in out Root_Object;
      Index : Positive)
      return String
   is (Service_Of (Item).Entry_Name (Index));

   overriding function Entry_Kind_Of
     (Item  : in out Root_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Service_Of (Item).Entry_Kind_Of (Index));

   overriding function Find_Entry
     (Item : in out Root_Object;
      Name : String)
      return Natural
   is (Service_Of (Item).Find_Entry (Name));

   overriding function Get_Branch
     (Item  : in out Root_Object;
      Index : Positive)
      return Tree_Class
   is (Service_Of (Item).Get_Branch (Index));

   overriding function Get_Leaf
     (Item  : in out Root_Object;
      Index : Positive)
      return Readable_Class
   is (Service_Of (Item).Get_Leaf (Index));

   overriding function Entry_File_Kind
     (Item  : in out Root_Object;
      Index : Positive)
      return File_Kind
   is (Service_Of (Item).Entry_File_Kind (Index));

   overriding function Entry_Size
     (Item  : in out Root_Object;
      Index : Positive)
      return Storage_Count
   is (Service_Of (Item).Entry_Size (Index));

   overriding function Entry_Created
     (Item  : in out Root_Object;
      Index : Positive)
      return Time
   is (Service_Of (Item).Entry_Created (Index));

   overriding function Entry_Modified
     (Item  : in out Root_Object;
      Index : Positive)
      return Time
   is (Service_Of (Item).Entry_Modified (Index));

   overriding function Get_Ordinary_File
     (Item  : in out Root_Object;
      Index : Positive)
      return File_Class
   is (Service_Of (Item).Get_Ordinary_File (Index));

   overriding function Get_Directory
     (Item  : in out Root_Object;
      Index : Positive)
      return Directory_Class
   is (Service_Of (Item).Get_Directory (Index));

   overriding function Get_Special_Reader
     (Item  : in out Root_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Service_Of (Item).Get_Special_Reader (Index));

   overriding function Entry_Kind
     (Item  : in out Root_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Service_Of (Item).Entry_Kind (Index));

   --  //media itself: a read-only directory of the volumes, which is the
   --  same object for as long as media runs, and across restores (ADR
   --  0078, section 2). Its entries are directories, so no entry is a
   --  file.
   --
   --  ADR 0078 has //media Observable (ADR 0061), so that a watcher
   --  learns when a stick comes or goes. Files can't be observed yet:
   --  #2154 adds it, at Volume_Changed below.

   type Media_Object is
     limited new Directory_Server.Kinded_Directory_Interface
   with null record;

   overriding function Tree_Cap
     (Item : in out Media_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item, Directories.Tree_Interface));

   overriding function Timestamped_Cap
     (Item : in out Media_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Context, Item, Directories.Timestamped_Interface));

   overriding function Directory_Cap
     (Item : in out Media_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item));
   --  Kinded_Directory, as its Directory interface, which a client of
   --  Directory can call as one (ADR 0075), as an archive's tree does:
   --  petal holds it as a Kinded_Directory, and asks it for the others.

   overriding function Kinded_Directory_Cap
     (Item : in out Media_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item));

   overriding function Created
     (Item : in out Media_Object)
      return Time
   is (Started_Time);

   overriding function Modified
     (Item : in out Media_Object)
      return Time
   is (Changed_Time);

   overriding function Entry_Count
     (Item : in out Media_Object)
      return Natural
   is (Natural (Listed_Count));

   overriding function Entry_Name
     (Item  : in out Media_Object;
      Index : Positive)
      return String;

   overriding function Entry_Kind_Of
     (Item  : in out Media_Object;
      Index : Positive)
      return Tree_Entry_Kind;

   overriding function Find_Entry
     (Item : in out Media_Object;
      Name : String)
      return Natural;

   overriding function Get_Branch
     (Item  : in out Media_Object;
      Index : Positive)
      return Tree_Class;

   overriding function Get_Leaf
     (Item  : in out Media_Object;
      Index : Positive)
      return Readable_Class;

   overriding function Entry_File_Kind
     (Item  : in out Media_Object;
      Index : Positive)
      return File_Kind;

   overriding function Entry_Size
     (Item  : in out Media_Object;
      Index : Positive)
      return Storage_Count;

   overriding function Entry_Created
     (Item  : in out Media_Object;
      Index : Positive)
      return Time;

   overriding function Entry_Modified
     (Item  : in out Media_Object;
      Index : Positive)
      return Time;

   overriding function Get_Ordinary_File
     (Item  : in out Media_Object;
      Index : Positive)
      return File_Class;

   overriding function Get_Directory
     (Item  : in out Media_Object;
      Index : Positive)
      return Directory_Class;

   overriding function Get_Special_Reader
     (Item  : in out Media_Object;
      Index : Positive)
      return Special_Reader_Class;

   overriding function Entry_Kind
     (Item  : in out Media_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id;

   The_Media : aliased Media_Object;

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Restorable_Object);
   --  Every stick has gone (ADR 0078, section 7): drop every volume, so
   --  that each cap given out to a tree fails from now on. usb-storage
   --  tells of the old sticks as gone, and of those found again as new.

   The_Restorable : aliased Restorable_Object;

   Events      : Rose.Interfaces.Storage.Block_Device_Events.Client
     .Block_Device_Events_Client;
   Has_Events  : Boolean := False;
   Has_Console : Boolean := False;

   Zones     : Rose.Interfaces.Time.Zones.Client.Zones_Client;
   Has_Zones : Boolean := False;
   Zone_Cap  : Rose.Capabilities.Capability :=
                 Rose.Capabilities.Null_Capability;
   Zoned     : Boolean := False;
   --  zones's Time.Zones, from the Time.Zones_Service role, and the
   --  system's zone that it gave for the stick that came last, which
   --  Rose.Local_Zone has open. Zoned is set while a stick's times are
   --  read in it (ADR 0079, section 7; #2160).

   Events_Bit : constant := 8;
   --  usb-storage has events to take

   Invoke_Buffer : Storage_Array (1 .. 65_536) := [others => 0]
     with Alignment => 4096;
   --  A read of 64 KiB, as much as a tree asks for at once, lends the
   --  invoke buffer (ADR 0078, section 6): the run-time system's has room
   --  for only 4 KiB.

   procedure Add_Stick (Number : Rose.Words.Word_32);
   --  Take the block array of stick Number, and serve its volumes.

   procedure Add_Volume
     (Stick  : Stick_Index;
      Label  : String;
      Reason : String;
      First  : Fat_Trees.Block_Address;
      Count  : Fat_Trees.Block_Address);
   --  Serve a volume of Stick: a FAT file system in Count blocks from
   --  First if Reason is "", named Label if it can be, or a volume with
   --  no tree, which fails with Reason.

   procedure Drop_Stick (Index : Stick_Index; Quiet : Boolean);
   --  The stick has gone: drop its volumes, so that every cap to their
   --  trees fails, and forget its block array. Unless Quiet, say so.

   procedure Drop_Volume (Index : Volume_Index);
   --  Serve no tree for the volume, and take it out of //media.

   function Image (Value : Rose.Words.Word_64) return String;
   --  Value without a leading space

   function Listed (Index : Positive) return Volume_Index
     with Pre => Index <= Natural (Listed_Count);
   --  The volume of //media's entry Index.

   function Local_To_UTC
     (Local : Read_Only_Trees.Time)
      return Read_Only_Trees.Time;
   --  The moment that the FAT time Local is in the system's zone, as a
   --  Fat_Trees.Local_Time_Function.

   function Name_For (Label : String) return String;
   --  The name in //media of a volume labelled Label (ADR 0078, section
   --  3): the label in lower case, with "-" for each character that a
   --  name can't hold, or stick-N with the lowest N that is free, if
   --  there is no label, or its name is taken.

   function Now return Time;
   --  The clock's real time, or 0 if it can't be read.

   procedure On_Events;
   --  Take usb-storage's events: serve each stick that has come, and drop
   --  each that has gone.

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Open_System_Zone;
   --  Ask zones for the system's zone, in which the stick that has come
   --  is read, so that a change to the setting holds from the next stick
   --  (ADR 0079, section 7). Without zones, or if it can't be reached,
   --  the stick's times are read as UTC.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   function Taken (Name : String) return Boolean;
   --  Whether an entry of //media is called Name

   procedure Volume_Changed;
   --  An entry of //media has come or gone.

   ---------------
   -- Add_Stick --
   ---------------

   procedure Add_Stick (Number : Rose.Words.Word_32) is
      Where : constant String :=
        "media: stick " & Image (Rose.Words.Word_64 (Number));
      Slot  : Stick_Count := 0;
   begin
      for I in Sticks'Range loop
         if not Sticks (I).Used then
            Slot := I;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Put_Line (Where & ": no room for it");
         return;
      end if;

      declare
         Stick : Stick_Source renames Sticks (Slot);
         Blocks : Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
         Bytes  : Rose.Interfaces.Storage.Block_Array.Block_Size_Type;
      begin
         declare
            Item : Rose.Interfaces.Storage.Removable_Block_Array
              .Removable_Block_Array_Object'Class :=
                Events.Get_Block_Array (Number);
         begin
            Array_Client.Open (Stick.Client, Item.Removable_Block_Array_Cap);
         end;

         Stick.Used := True;
         Stick.Number := Number;
         Stick.Client.Get_Parameters (Blocks, Bytes);

         if Bytes < 512
           or else Blocks = 0
           or else Blocks > Rose.Interfaces.Storage.Block_Array
             .Block_Address_Type (Fat_Trees.Block_Address'Last)
         then
            Add_Volume (Slot, "", "the stick's blocks can't be read",
                        0, 0);
            return;
         end if;

         Stick.Size := Positive (Bytes);
         Stick.Count := Fat_Trees.Block_Address (Blocks);
         Stick.Per_Chunk := Positive'Max (1, Chunk_Bytes / Stick.Size);
         Stick.Cache := new Storage_Array
           (1 .. Storage_Offset (Cache_Chunks * Stick.Per_Chunk * Stick.Size));
         Stick.Valid := [others => False];
         Stick.Next := 1;

         Open_System_Zone;

         declare
            List   : Fat_Trees.Volumes.Volume_List;
            Served : Natural := 0;
            use Fat_Trees.Volumes;
         begin
            Scan (Stick'Unchecked_Access, List);

            --  Each FAT file system is served, and so is each that is
            --  damaged, which fails, so that the user sees that it was
            --  found. Other partitions are left out, unless there is no
            --  FAT file system at all (ADR 0078, section 3).

            for I in 1 .. Count (List) loop
               case Kind (List, I) is
                  when Fat_Volume =>
                     Add_Volume
                       (Slot, Label (List, I), "",
                        First_Block (List, I), Block_Count (List, I));
                     Served := Served + 1;
                  when Damaged_Volume =>
                     Add_Volume (Slot, "", Reason (List, I), 0, 0);
                     Served := Served + 1;
                  when others =>
                     null;
               end case;
            end loop;

            if Served = 0 then
               Add_Volume
                 (Slot, "", "no FAT file system: " & Reason (List, 1),
                  0, 0);
            end if;
         end;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         if Slot /= 0 and then Sticks (Slot).Used then
            Add_Volume (Slot, "", "the stick can't be read", 0, 0);
         else
            Put_Line (Where & ": its block array can't be taken");
         end if;
   end Add_Stick;

   ----------------
   -- Add_Volume --
   ----------------

   procedure Add_Volume
     (Stick  : Stick_Index;
      Label  : String;
      Reason : String;
      First  : Fat_Trees.Block_Address;
      Count  : Fat_Trees.Block_Address)
   is
      Where : constant String :=
        "media: stick " & Image (Rose.Words.Word_64 (Sticks (Stick).Number));
      Slot  : Volume_Count := 0;
   begin
      for I in Volumes'Range loop
         if not Volumes (I).Used then
            Slot := I;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Put_Line (Where & ": no room for another volume");
         return;
      end if;

      declare
         Volume  : Volume_Record renames Volumes (Slot);
         Service : Media_Service renames The_Services (Slot);
         Failure : String (1 .. Max_Reason);
         Last    : Natural := 0;

         procedure Fail (Text : String);
         --  Keep Text as why the volume has no tree.

         ----------
         -- Fail --
         ----------

         procedure Fail (Text : String) is
            Message : constant String :=
              (if Text = "" then "not a FAT file system" else Text);
         begin
            Last := Natural'Min (Message'Length, Max_Reason);
            Failure (1 .. Last) :=
              Message (Message'First .. Message'First + Last - 1);
         end Fail;

      begin
         if Reason /= "" then
            Fail (Reason);
         else
            begin
               Trees (Slot).Load
                 (Source     => Sticks (Stick)'Access,
                  First      => First,
                  Count      => Count,
                  Local_Time =>
                    (if Zoned then Local_To_UTC'Access else null));
            exception
               when E : Fat_Trees.Not_A_Tree =>
                  Fail (Ada.Exceptions.Exception_Message (E));
               when others =>
                  Fail ("the stick can't be read");
            end;
         end if;

         declare
            Name : constant String :=
              Name_For (if Last = 0 then Trees (Slot).Label else Label);
         begin
            Volume.Name_Last := Name'Length;
            Volume.Name (1 .. Name'Length) := Name;
         end;

         Volume.Used := True;
         Volume.Stick := Stick;
         Volume.Generation := Volume.Generation + 1;
         Volume.Came := Now;
         Volume.Reason_Last := Last;
         Volume.Reason (1 .. Last) := Failure (1 .. Last);

         if Last = 0 then
            Service.Set_Tree (Trees (Slot)'Access);
         else
            Service.Invalidate (Failure (1 .. Last));
         end if;

         Volume.Root := new Root_Object'
           (Volume => Slot, Generation => Volume.Generation);
         Directory_Server.Attach (Context, Volume.Root);

         --  Listed in the order of the names' bytes.

         declare
            Position : Volume_Count := Listed_Count + 1;
         begin
            for I in 1 .. Listed_Count loop
               if Volumes (Order (I)).Name (1 .. Volumes (Order (I))
                    .Name_Last) > Volume.Name (1 .. Volume.Name_Last)
               then
                  Position := I;
                  exit;
               end if;
            end loop;
            Order (Position + 1 .. Listed_Count + 1) :=
              Order (Position .. Listed_Count);
            Order (Position) := Slot;
            Listed_Count := Listed_Count + 1;
         end;

         if Last = 0 then
            Put_Line
              (Where & ": " & Volume.Name (1 .. Volume.Name_Last) & ": "
               & (case Trees (Slot).Kind is
                    when Fat_Trees.Fat_12 => "FAT12",
                    when Fat_Trees.Fat_16 => "FAT16",
                    when Fat_Trees.Fat_32 => "FAT32")
               & ", served: ok");
         else
            Put_Line
              (Where & ": " & Volume.Name (1 .. Volume.Name_Last) & ": "
               & Failure (1 .. Last));
         end if;
      end;

      Volume_Changed;
   end Add_Volume;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Clock     : Rose.Capabilities.Capability;
      Zones_Cap : Rose.Capabilities.Capability;
      Root      : out Rose.Capabilities.Capability)
   is
      Signal : Rose.Capabilities.Capability;
   begin
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Create_Signal_Cap);

      Has_Console := Open_Console;
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Length);

      if Clock /= Rose.Capabilities.Null_Capability then
         Rose.Clock.Open (Clock);
      end if;
      if Zones_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Time.Zones.Client.Open (Zones, Zones_Cap);
         Has_Zones := True;
      end if;
      Started_Time := Now;
      Changed_Time := Started_Time;

      Directory_Server.Attach (Context, The_Media'Access);
      The_Services (Volume_Index'First).Attach_Endpoints
        (With_Reader => True);
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);
      Root := The_Media.Directory_Cap;

      Signal := Rose.System_Calls.Create_Signal_Cap (Events_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Events_Bit, On_Events'Access);

      declare
         Devices : Rose.Interfaces.Storage.Block_Devices.Client
           .Block_Devices_Client;
      begin
         Rose.Interfaces.Storage.Block_Devices.Client.Open
           (Devices, Block_Devices_Cap);
         declare
            Registration : Rose.Interfaces.Storage.Block_Device_Events
              .Block_Device_Events_Object'Class :=
                Devices.Register (Signal);
         begin
            Rose.Interfaces.Storage.Block_Device_Events.Client.Open
              (Events, Registration.Block_Device_Events_Cap);
         end;
         Has_Events := True;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("media: could not register with Block_Devices");
   end Create_Server;

   -------------
   -- Created --
   -------------

   overriding function Created
     (Item : in out Root_Object)
      return Time
   is
      Volume : Volume_Record renames Volumes (Item.Volume);
   begin
      if not Service_Of (Item).Has_Tree then
         raise Constraint_Error with Volume.Reason (1 .. Volume.Reason_Last);
      end if;
      return Volume.Came;
   end Created;

   ----------------
   -- Drop_Stick --
   ----------------

   procedure Drop_Stick (Index : Stick_Index; Quiet : Boolean) is
      Stick : Stick_Source renames Sticks (Index);
   begin
      for I in Volumes'Range loop
         if Volumes (I).Used and then Volumes (I).Stick = Index then
            if not Quiet then
               Put_Line
                 ("media: stick " & Image (Rose.Words.Word_64 (Stick.Number))
                  & ": gone: " & Volumes (I).Name (1 .. Volumes (I).Name_Last)
                  & ": its caps fail from now on: ok");
            end if;
            Drop_Volume (I);
         end if;
      end loop;

      --  Forgetting the client deletes media's caps to the block array.
      --  Closing it would release the array, which ejects the stick for
      --  every holder (ADR 0078, section 6).

      Array_Client.Forget (Stick.Client);
      if Stick.Cache /= null then
         Free (Stick.Cache);
      end if;
      Stick.Used := False;
      Stick.Number := 0;
      Stick.Count := 0;
      Stick.Valid := [others => False];
   end Drop_Stick;

   -----------------
   -- Drop_Volume --
   -----------------

   --  The service closes the tree's readers before the model is cleared,
   --  and the volume's generation moves on, so that its root fails too.

   procedure Drop_Volume (Index : Volume_Index) is
      Volume : Volume_Record renames Volumes (Index);
   begin
      The_Services (Index).Invalidate (Gone_Reason);
      Trees (Index).Clear;
      Volume.Used := False;
      Volume.Stick := 0;
      Volume.Generation := Volume.Generation + 1;
      Volume.Root := null;

      for I in 1 .. Listed_Count loop
         if Order (I) = Index then
            Order (I .. Listed_Count - 1) := Order (I + 1 .. Listed_Count);
            Listed_Count := Listed_Count - 1;
            exit;
         end if;
      end loop;

      Volume_Changed;
   end Drop_Volume;

   -------------------
   -- Entry_Created --
   -------------------

   overriding function Entry_Created
     (Item  : in out Media_Object;
      Index : Positive)
      return Time
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         raise Constraint_Error with "entry created: no such entry";
      end if;
      return Volumes (Listed (Index)).Came;
   end Entry_Created;

   ---------------------
   -- Entry_File_Kind --
   ---------------------

   overriding function Entry_File_Kind
     (Item  : in out Media_Object;
      Index : Positive)
      return File_Kind
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         return Rose.Interfaces.Files.Directory.Special_File;
      end if;
      return Rose.Interfaces.Files.Directory.Directory;
   end Entry_File_Kind;

   ----------------
   -- Entry_Kind --
   ----------------

   overriding function Entry_Kind
     (Item  : in out Media_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is
      pragma Unreferenced (Item, Index);
   begin
      return raise Constraint_Error with "entry kind: not a file";
   end Entry_Kind;

   -------------------
   -- Entry_Kind_Of --
   -------------------

   overriding function Entry_Kind_Of
     (Item  : in out Media_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         return Rose.Interfaces.Common.Tree.Other;
      end if;
      return Rose.Interfaces.Common.Tree.Branch;
   end Entry_Kind_Of;

   --------------------
   -- Entry_Modified --
   --------------------

   overriding function Entry_Modified
     (Item  : in out Media_Object;
      Index : Positive)
      return Time
   is (Item.Entry_Created (Index));

   ----------------
   -- Entry_Name --
   ----------------

   overriding function Entry_Name
     (Item  : in out Media_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         return "";
      end if;

      declare
         Volume : Volume_Record renames Volumes (Listed (Index));
      begin
         return Volume.Name (1 .. Volume.Name_Last);
      end;
   end Entry_Name;

   ----------------
   -- Entry_Size --
   ----------------

   overriding function Entry_Size
     (Item  : in out Media_Object;
      Index : Positive)
      return Storage_Count
   is
      pragma Unreferenced (Item, Index);
   begin
      return 0;
   end Entry_Size;

   ----------------
   -- Find_Entry --
   ----------------

   overriding function Find_Entry
     (Item : in out Media_Object;
      Name : String)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      for I in 1 .. Natural (Listed_Count) loop
         declare
            Volume : Volume_Record renames Volumes (Listed (I));
         begin
            if Volume.Name (1 .. Volume.Name_Last) = Name then
               return I;
            end if;
         end;
      end loop;
      return 0;
   end Find_Entry;

   ----------------
   -- Get_Branch --
   ----------------

   overriding function Get_Branch
     (Item  : in out Media_Object;
      Index : Positive)
      return Tree_Class
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         raise Constraint_Error with "get branch: no such entry";
      end if;
      return Rose.Interfaces.Common.Tree.Client.From_Cap
        (Volumes (Listed (Index)).Root.Tree_Cap);
   end Get_Branch;

   -------------------
   -- Get_Directory --
   -------------------

   overriding function Get_Directory
     (Item  : in out Media_Object;
      Index : Positive)
      return Directory_Class
   is
      pragma Unreferenced (Item);
   begin
      if Index > Natural (Listed_Count) then
         return Rose.Interfaces.Files.Directory.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;
      return Rose.Interfaces.Files.Directory.Client.From_Cap
        (Volumes (Listed (Index)).Root.Directory_Cap);
   end Get_Directory;

   --------------
   -- Get_Leaf --
   --------------

   overriding function Get_Leaf
     (Item  : in out Media_Object;
      Index : Positive)
      return Readable_Class
   is
      pragma Unreferenced (Item, Index);
   begin
      return raise Constraint_Error with "get leaf: not a file";
   end Get_Leaf;

   -----------------------
   -- Get_Ordinary_File --
   -----------------------

   overriding function Get_Ordinary_File
     (Item  : in out Media_Object;
      Index : Positive)
      return File_Class
   is
      pragma Unreferenced (Item, Index);
   begin
      return Rose.Interfaces.Files.File.Client.From_Cap
        (Rose.Capabilities.Null_Capability);
   end Get_Ordinary_File;

   ------------------------
   -- Get_Special_Reader --
   ------------------------

   overriding function Get_Special_Reader
     (Item  : in out Media_Object;
      Index : Positive)
      return Special_Reader_Class
   is
      pragma Unreferenced (Item, Index);
   begin
      return raise Constraint_Error
        with "get special reader: not a special file";
   end Get_Special_Reader;

   -----------
   -- Image --
   -----------

   function Image (Value : Rose.Words.Word_64) return String is
      S : constant String := Rose.Words.Word_64'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   ------------
   -- Listed --
   ------------

   function Listed (Index : Positive) return Volume_Index is
   begin
      return Order (Volume_Index (Index));
   end Listed;

   ------------------
   -- Local_To_UTC --
   ------------------

   function Local_To_UTC
     (Local : Read_Only_Trees.Time)
      return Read_Only_Trees.Time
   is
      use type Read_Only_Trees.Time;
      Second : constant := 1_000_000_000;
      UTC    : constant Interfaces.Integer_64 :=
                 Rose.Moments.Local_To_UTC
                   (Interfaces.Integer_64 (Local / Second),
                    Rose.Local_Zone.Offset'Access);
   begin
      return Read_Only_Trees.Time (UTC) * Second + Local mod Second;
   end Local_To_UTC;

   --------------
   -- Modified --
   --------------

   overriding function Modified
     (Item : in out Root_Object)
      return Time
   is (Item.Created);

   --------------
   -- Name_For --
   --------------

   function Name_For (Label : String) return String is
      Name : String := Label;
      Last : Natural := Name'Last;
   begin
      while Last >= Name'First and then Name (Last) = ' ' loop
         Last := Last - 1;
      end loop;

      for Ch of Name (Name'First .. Last) loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         elsif Ch in '/' | ';' | ' ' | '\' | ':'
           or else Character'Pos (Ch) < 32 or else Character'Pos (Ch) = 127
         then
            Ch := '-';
         end if;
      end loop;

      declare
         Lower : constant String := Name (Name'First .. Last);
      begin
         if Lower /= "" and then Lower /= "no-name"
           and then Lower /= "." and then Lower /= ".."
           and then Lower'Length <= Max_Name
           and then not Taken (Lower)
         then
            return Lower;
         end if;
      end;

      for N in 1 .. Max_Volumes + 1 loop
         declare
            Numbered : constant String :=
              "stick-" & Image (Rose.Words.Word_64 (N));
         begin
            if not Taken (Numbered) then
               return Numbered;
            end if;
         end;
      end loop;

      return "stick";
   end Name_For;

   ---------
   -- Now --
   ---------

   function Now return Time is
   begin
      if not Rose.Clock.Is_Open then
         return 0;
      end if;
      return Time (Rose.Clock.Realtime);
   exception
      when Program_Error =>
         return 0;
   end Now;

   ---------------
   -- On_Events --
   ---------------

   procedure On_Events is
      use Rose.Interfaces.Storage.Block_Device_Events;
      Kind   : Natural;
      Number : Rose.Words.Word_32;
   begin
      if not Has_Events then
         return;
      end if;

      loop
         Events.Next_Event (Kind, Number);
         exit when Kind = No_Event;
         if Kind = Added then
            Add_Stick (Number);
         elsif Kind = Gone then
            for I in Sticks'Range loop
               if Sticks (I).Used and then Sticks (I).Number = Number then
                  Drop_Stick (I, Quiet => False);
               end if;
            end loop;
         end if;
      end loop;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("media: a call to usb-storage failed");
   end On_Events;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Console_Writer_Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Rose.Standard_Streams.Set (Standard_Output => Params.Caps (0));
         return True;
      else
         return False;
      end if;
   end Open_Console;

   ----------------------
   -- Open_System_Zone --
   ----------------------

   procedure Open_System_Zone is
      Zone : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   begin
      Zoned := False;
      if not Has_Zones then
         return;
      end if;

      begin
         declare
            System : Rose.Interfaces.Time.Zone.Zone_Object'Class :=
                       Zones.System_Zone;
         begin
            Zone := System.Zone_Cap;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Put_Line ("media: zones can't be reached: times are UTC");
            return;
      end;

      if Zone = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Local_Zone.Open (Zone);
      if Zone_Cap /= Rose.Capabilities.Null_Capability
        and then Zone_Cap /= Zone
      then
         Rose.System_Calls.Delete_Cap (Zone_Cap);
      end if;
      Zone_Cap := Zone;
      Zoned := True;
   end Open_System_Zone;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      if Has_Console then
         Ada.Text_IO.Put_Line (Text);
         Ada.Text_IO.Flush;
      end if;
   end Put_Line;

   ----------
   -- Read --
   ----------

   --  A read within one chunk comes from the cache, which reads the whole
   --  chunk, or as much of it as the stick has, the first time.

   overriding procedure Read
     (Source : in out Stick_Source;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Ada.Streams.Stream_Element_Array)
   is
      Per_Chunk : constant Fat_Trees.Block_Address :=
        Fat_Trees.Block_Address (Source.Per_Chunk);
      Base      : constant Fat_Trees.Block_Address :=
        Start - Start mod Per_Chunk;
      Chunk     : constant Storage_Offset :=
        Storage_Offset (Source.Per_Chunk * Source.Size);
      Data      : Storage_Array (1 .. Storage_Offset (Buffer'Length))
        with Import, Address => Buffer'Address;
   begin
      if Source.Cache = null
        or else Start + Fat_Trees.Block_Address (Count) > Base + Per_Chunk
      then
         Read_Direct (Source, Start, Count, Data);
         return;
      end if;

      declare
         Slot : Chunk_Index := Source.Next;
         Hit  : Boolean := False;
      begin
         for I in Chunk_Index loop
            if Source.Valid (I) and then Source.Starts (I) = Base then
               Slot := I;
               Hit := True;
               exit;
            end if;
         end loop;

         if not Hit then
            declare
               Blocks : constant Positive :=
                 Positive
                   (Fat_Trees.Block_Address'Min
                      (Per_Chunk, Source.Count - Base));
            begin
               Source.Valid (Slot) := False;
               Read_Direct
                 (Source, Base, Blocks,
                  Source.Cache
                    (Storage_Offset (Slot - 1) * Chunk + 1
                     .. Storage_Offset (Slot - 1) * Chunk
                       + Storage_Offset (Blocks * Source.Size)));
               Source.Starts (Slot) := Base;
               Source.Valid (Slot) := True;
               Source.Next :=
                 (if Slot = Chunk_Index'Last then Chunk_Index'First
                  else Slot + 1);
            end;
         end if;

         declare
            From : constant Storage_Offset :=
              Storage_Offset (Slot - 1) * Chunk
              + Storage_Offset (Start - Base) * Storage_Offset (Source.Size)
              + 1;
         begin
            Data := Source.Cache (From .. From + Data'Length - 1);
         end;
      end;
   end Read;

   -----------------
   -- Read_Direct --
   -----------------

   procedure Read_Direct
     (Source : in out Stick_Source'Class;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Storage_Array)
   is
   begin
      Source.Client.Read_Blocks
        (Rose.Interfaces.Storage.Block_Array.Block_Address_Type (Start),
         Count, Buffer);
   end Read_Direct;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
      Dropped : Natural := 0;
   begin
      for I in Volumes'Range loop
         if Volumes (I).Used then
            Dropped := Dropped + 1;
         end if;
      end loop;

      for I in Sticks'Range loop
         if Sticks (I).Used then
            Drop_Stick (I, Quiet => True);
         end if;
      end loop;

      Put_Line ("media: restored: trees dropped: "
                & Image (Rose.Words.Word_64 (Dropped)));
   end Restored;

   ----------------
   -- Service_Of --
   ----------------

   function Service_Of
     (Volume     : Volume_Index;
      Generation : Generation_Number)
      return not null Services.Service_Access
   is
      Item : Volume_Record renames Volumes (Volume);
   begin
      if not Item.Used or else Item.Generation /= Generation then
         raise Constraint_Error with Gone_Reason;
      end if;
      return The_Services (Volume)'Access;
   end Service_Of;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Taken --
   -----------

   function Taken (Name : String) return Boolean is
   begin
      for I in Volumes'Range loop
         if Volumes (I).Used
           and then Volumes (I).Name (1 .. Volumes (I).Name_Last) = Name
         then
            return True;
         end if;
      end loop;
      return False;
   end Taken;

   --------------------
   -- Volume_Changed --
   --------------------

   procedure Volume_Changed is
   begin
      Changed_Time := Now;

      --  #2154: //media is Observable (ADR 0078, section 2; ADR 0061),
      --  and its observers are told here, once a directory can be
      --  observed.
   end Volume_Changed;

end Media.Server;
