with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with Interfaces;

with DCF.Streams;
with Zip_Trees;

with Byte_Streams;

with Rose.Configuration;
with Rose.Objects;
with Rose.Server;
with Rose.Time_Zones;
with Rose.Words;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Time.Zone.Client;
with Rose.Interfaces.Time.Zone.Server;
with Rose.Interfaces.Time.Zones.Server;

package body Zones_Server is

   use Ada.Strings.Unbounded;

   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Core.Units.Time;
   use type Rose.Time_Zones.Seconds;
   use type Rose.Words.Word_32;
   use type Zip_Trees.Node_Id;

   package Units renames Rose.Interfaces.Core.Units;
   package Zone_Server renames Rose.Interfaces.Time.Zone.Server;
   package Zones_Root_Server renames Rose.Interfaces.Time.Zones.Server;

   Archive_Name : constant String := "time-zones.zip";
   --  The tz database in the library (ADR 0079, section 2, as amended by
   --  #2155), until the library has files of the zip kind (#2162).

   Setting_Path : constant String := "rose-core/settings/time-zone";
   --  The system's zone, in the library (ADR 0079, section 3).

   Default_Zone : constant String := "UTC";

   Nanoseconds : constant := 1_000_000_000;

   Read_Size : constant := 8192;
   --  The most bytes asked of the archive's reader at once.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state:
   --
   --    the Time.Zones object's identifier
   --    the number of zones, then each zone's identifier and name, in the
   --    order they were given out
   --
   --  Cap_Set_Service and Library are the command's arguments, which
   --  Rose.Replacement hands over (#901).

   Context     : aliased Rose.Server.Server_Context;
   Library_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Tree_Cap    : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The library, and its Common.Tree, for its settings.

   --  The archive, read into memory the first time a zone is asked for.

   Archive_Bytes  : Byte_Streams.Bytes_Access;
   Archive_Stream : DCF.Streams.Zipstream_Class_Access;
   Archive        : Zip_Trees.Zip_Tree;

   procedure Open_Archive;
   --  Read the archive and its tree, unless they have been read. Raises
   --  if the library has no archive, or it can't be read.

   function Read_Zone (Name : String) return Rose.Time_Zones.Zone;
   --  The zone Name's file, from the archive. Raises Constraint_Error if
   --  there's no such zone.

   type Zone_Data_Access is access Rose.Time_Zones.Zone;

   type Zone_Object is
     limited new Zone_Server.Zone_Interface with
      record
         Name  : Unbounded_String;
         Data  : Zone_Data_Access;
         Tried : Boolean := False;
         --  Whether Data has been read, or reading it has failed, in which
         --  case Data is null and the zone is UTC.
      end record;

   procedure Ensure_Data (Item : in out Zone_Object'Class);
   --  Read Item's file, unless it has been read or has failed.

   overriding function Zone_Cap
     (Item : in out Zone_Object)
      return Rose.Capabilities.Capability
   is (Zone_Server.Cap_Of (Context, Item));

   overriding function Name
     (Item : in out Zone_Object)
      return String
   is (To_String (Item.Name));

   overriding function UTC_Offset
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return Standard.Interfaces.Integer_32;

   overriding function Offset_Until
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return Units.Time;

   overriding function Abbreviation
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return String;

   type Zone_Access is access all Zone_Object;

   package Zone_Vectors is
     new Ada.Containers.Vectors (Positive, Zone_Access);

   Zones_Given : Zone_Vectors.Vector;
   --  Every zone that has been given out, kept for good: a holder's cap
   --  can't be taken back, and a zone is small.

   package Identifier_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.Objects.Capability_Identifier,
        Rose.Objects."=");

   Taken_Over : Boolean := False;
   Zones_Id   : Rose.Objects.Capability_Identifier := 0;
   Zone_Ids   : Identifier_Vectors.Vector;
   --  Whether Read_State has read the state of the version that this one
   --  takes over from, and the identifiers of Time.Zones and of each zone
   --  there, in the order of Zones_Given.

   function Find_Zone (Name : String) return Zone_Access;
   --  The zone Name, made if it hasn't been. Raises Constraint_Error if
   --  there's no such zone.

   function To_Seconds (At_Time : Units.Time) return Rose.Time_Zones.Seconds
   is (Rose.Time_Zones.Seconds (At_Time / Nanoseconds));

   type Zones_Object is
     limited new Zones_Root_Server.Zones_Interface with null record;

   overriding function Zones_Cap
     (Item : in out Zones_Object)
      return Rose.Capabilities.Capability
   is (Zones_Root_Server.Cap_Of (Context, Item));

   overriding function Get_Zone
     (Item : in out Zones_Object;
      Name : String)
      return Rose.Interfaces.Time.Zone.Zone_Object'Class;

   overriding function System_Zone
     (Item : in out Zones_Object)
      return Rose.Interfaces.Time.Zone.Zone_Object'Class;

   The_Zones : aliased Zones_Object;

   function Client_Of
     (Zone : not null Zone_Access)
      return Rose.Interfaces.Time.Zone.Zone_Object'Class
   is (Rose.Interfaces.Time.Zone.Client.From_Cap (Zone.Zone_Cap));

   ------------------
   -- Abbreviation --
   ------------------

   overriding function Abbreviation
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return String
   is
   begin
      Ensure_Data (Item);
      if Item.Data = null then
         return Default_Zone;
      end if;
      return Rose.Time_Zones.Abbreviation
        (Item.Data.all, To_Seconds (At_Time));
   end Abbreviation;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Zones           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
   begin
      Library_Cap := Library;
      if Library /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Files.Directory.Client.Open (Directory, Library);
         Tree_Cap := Directory.Tree_Cap;
      end if;

      if Taken_Over then
         Zones_Root_Server.Attach (Context, The_Zones'Access, Zones_Id);
         for Index in 1 .. Zones_Given.Last_Index loop
            Zone_Server.Attach
              (Context, Zones_Given (Index), Zone_Ids (Index));
         end loop;
      else
         Zones_Root_Server.Attach (Context, The_Zones'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Zones := The_Zones.Zones_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -----------------
   -- Ensure_Data --
   -----------------

   procedure Ensure_Data (Item : in out Zone_Object'Class) is
   begin
      if not Item.Tried then
         Item.Tried := True;
         Item.Data :=
           new Rose.Time_Zones.Zone'(Read_Zone (To_String (Item.Name)));
      end if;
   exception
      when others =>
         Item.Data := null;
   end Ensure_Data;

   ---------------
   -- Find_Zone --
   ---------------

   function Find_Zone (Name : String) return Zone_Access is
   begin
      for Zone of Zones_Given loop
         if Zone.Name = Name then
            return Zone;
         end if;
      end loop;

      declare
         Data : constant Zone_Data_Access :=
           new Rose.Time_Zones.Zone'(Read_Zone (Name));
         Zone : constant Zone_Access :=
           new Zone_Object'
             (Name  => To_Unbounded_String (Name),
              Data  => Data,
              Tried => True);
      begin
         Zone_Server.Attach (Context, Zone);
         Zones_Given.Append (Zone);
         return Zone;
      end;
   end Find_Zone;

   --------------
   -- Get_Zone --
   --------------

   overriding function Get_Zone
     (Item : in out Zones_Object;
      Name : String)
      return Rose.Interfaces.Time.Zone.Zone_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Client_Of (Find_Zone (Name));
   end Get_Zone;

   ------------------
   -- Offset_Until --
   ------------------

   overriding function Offset_Until
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return Units.Time
   is
      Next : Rose.Time_Zones.Seconds;
   begin
      Ensure_Data (Item);
      if Item.Data = null then
         return Units.Time'Last;
      end if;

      Next := Rose.Time_Zones.Offset_Until
        (Item.Data.all, To_Seconds (At_Time));
      if Next = Rose.Time_Zones.Never
        or else Next > Rose.Time_Zones.Seconds (Units.Time'Last / Nanoseconds)
      then
         return Units.Time'Last;
      end if;

      --  Next is after At_Time, which isn't negative.

      return Units.Time (Next) * Nanoseconds;
   end Offset_Until;

   ------------------
   -- Open_Archive --
   ------------------

   procedure Open_Archive is
      Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Index     : Natural;
   begin
      if Archive.Is_Loaded then
         return;
      elsif Library_Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "zones: no library";
      end if;

      Rose.Interfaces.Files.Directory.Client.Open (Directory, Library_Cap);
      Index := Directory.Find_Entry (Archive_Name);
      if Index = 0 then
         raise Constraint_Error with "zones: no " & Archive_Name;
      end if;

      declare
         File   : Rose.Interfaces.Files.File.File_Object'Class :=
           Directory.Get_Ordinary_File (Index);
         Size   : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset (File.Size);
         Bytes  : constant Byte_Streams.Bytes_Access :=
           new Ada.Streams.Stream_Element_Array (1 .. Size);
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := File.Open_Reader;
         Next   : Ada.Streams.Stream_Element_Offset := 1;
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         Rose.Interfaces.Files.File.Client.Close
           (Rose.Interfaces.Files.File.Client.File_Client (File));
         while Next <= Size loop
            declare
               Chunk_Last : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset'Min
                   (Size, Next + Read_Size - 1);
            begin
               Reader.Read (Bytes (Next .. Chunk_Last), Last);
               exit when Last < Next;
               Next := Last + 1;
            end;
         end loop;
         Rose.Interfaces.Streams.Releasable_Reader.Client.Close
           (Rose.Interfaces.Streams.Releasable_Reader.Client
              .Releasable_Reader_Client (Reader));
         if Next <= Size then
            raise Constraint_Error with "zones: " & Archive_Name
              & " ends early";
         end if;

         Archive_Bytes := Bytes;
         Archive_Stream :=
           new Byte_Streams.Byte_Stream'
             (DCF.Streams.Root_Zipstream_Type with
              Bytes => Archive_Bytes,
              Next  => 1);
         Archive.Load (Archive_Stream);
      end;
   end Open_Archive;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "zones: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Zones_Id);
      Natural'Read (Stream, Count);
      for Index in 1 .. Count loop
         declare
            Id   : Rose.Objects.Capability_Identifier;
         begin
            Rose.Objects.Capability_Identifier'Read (Stream, Id);
            Zone_Ids.Append (Id);
            Zones_Given.Append
              (new Zone_Object'
                 (Name  => To_Unbounded_String (String'Input (Stream)),
                  Data  => null,
                  Tried => False));
         end;
      end loop;
      Taken_Over := True;
   end Read_State;

   ---------------
   -- Read_Zone --
   ---------------

   function Read_Zone (Name : String) return Rose.Time_Zones.Zone is
      Node  : Zip_Trees.Node_Id := Zip_Trees.Root;
      First : Positive := Name'First;
   begin
      Open_Archive;

      --  The zone's path in the archive, a name at a time, matched
      --  exactly. "." and ".." are never there, and an empty name is
      --  never found.

      if Name'Length = 0 then
         raise Constraint_Error with "zones: no zone named """"";
      end if;
      for Last in Name'Range loop
         if Last = Name'Last or else Name (Last + 1) = '/' then
            if Node = Zip_Trees.No_Node
              or else not Archive.Is_Directory (Node)
            then
               Node := Zip_Trees.No_Node;
               exit;
            end if;
            Node := Archive.Find (Node, Name (First .. Last));
            First := Last + 2;
         end if;
      end loop;

      if Node = Zip_Trees.No_Node or else Archive.Is_Directory (Node) then
         raise Constraint_Error with "zones: no zone named " & Name;
      end if;

      declare
         Size   : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset (Archive.Size (Node));
         Data   : Ada.Streams.Stream_Element_Array (1 .. Size);
         Next   : Ada.Streams.Stream_Element_Offset := 1;
         Last   : Ada.Streams.Stream_Element_Offset;
         Reader : Zip_Trees.File_Reader;
      begin
         Reader.Open (Archive, Node);
         while Next <= Size loop
            Reader.Read (Data (Next .. Size), Last);
            exit when Last < Next;
            Next := Last + 1;
         end loop;
         Reader.Close;
         return Rose.Time_Zones.Load (Data (1 .. Next - 1));
      exception
         when Rose.Time_Zones.Format_Error =>
            raise Constraint_Error with "zones: " & Name & " isn't a zone";
      end;
   end Read_Zone;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- System_Zone --
   -----------------

   overriding function System_Zone
     (Item : in out Zones_Object)
      return Rose.Interfaces.Time.Zone.Zone_Object'Class
   is
      pragma Unreferenced (Item);

      function Setting return String;
      --  The setting's zone name, or UTC if it is missing or can't be
      --  read.

      -------------
      -- Setting --
      -------------

      function Setting return String is
         Settings : Rose.Configuration.Settings :=
           Rose.Configuration.Open (Tree_Cap);
      begin
         declare
            Value : constant String :=
              Rose.Configuration.Get_String
                (Settings, Setting_Path, Default_Zone);
         begin
            Rose.Configuration.Close (Settings);
            return Value;
         end;
      exception
         when others =>
            Rose.Configuration.Close (Settings);
            return Default_Zone;
      end Setting;

      Name : constant String := Setting;

   begin
      begin
         return Client_Of (Find_Zone (Name));
      exception
         when Constraint_Error =>
            null;
      end;

      --  A name that isn't a zone is ignored (ADR 0079, section 3). UTC
      --  is a zone even when the archive can't be read, so that this
      --  never fails.

      begin
         return Client_Of (Find_Zone (Default_Zone));
      exception
         when Constraint_Error =>
            null;
      end;

      declare
         Zone : constant Zone_Access :=
           new Zone_Object'
             (Name  => To_Unbounded_String (Default_Zone),
              Data  => null,
              Tried => True);
      begin
         Zone_Server.Attach (Context, Zone);
         Zones_Given.Append (Zone);
         return Client_Of (Zone);
      end;
   end System_Zone;

   ----------------
   -- UTC_Offset --
   ----------------

   overriding function UTC_Offset
     (Item    : in out Zone_Object;
      At_Time : Units.Time)
      return Standard.Interfaces.Integer_32
   is
   begin
      Ensure_Data (Item);
      if Item.Data = null then
         return 0;
      end if;
      return Standard.Interfaces.Integer_32
        (Rose.Time_Zones.UTC_Offset (Item.Data.all, To_Seconds (At_Time)));
   end UTC_Offset;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Zones_Root_Server.Identifier_Of (Context, The_Zones'Access));
      Natural'Write (Stream, Natural (Zones_Given.Length));
      for Zone of Zones_Given loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Zone_Server.Identifier_Of (Context, Zone));
         String'Output (Stream, To_String (Zone.Name));
      end loop;
   end Write_State;

end Zones_Server;
