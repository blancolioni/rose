with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;

with DCF.Streams;
with Zip_Trees;

with Rose.Configuration;
with Rose.Objects;
with Rose.Paths;
with Rose.Server;
with Rose.Time_Zones;
with Rose.Words;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Time.Zone.Client;
with Rose.Interfaces.Time.Zone.Server;
with Rose.Interfaces.Time.Zones.Server;
with Rose.Interfaces.Time.Zones_Admin.Server;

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
   package Admin_Server renames Rose.Interfaces.Time.Zones_Admin.Server;

   Group_Name   : constant String := "time";
   Archive_Name : constant String := "zones";
   Archive_Path : constant String := Group_Name & "/" & Archive_Name;
   --  The tz database in the library (ADR 0079, section 2), a zip
   --  archive of the zip kind (#2162), time/zones, as the package
   --  Time.Zones is named in the library (ADR 0077, section 9; #2397).
   --  Its entry gives the archive's Files.File, whose bytes zones reads
   --  with the zip library.

   Setting_Path : constant String := "rose/core/settings/time-zone";
   --  The system's zone, in the library (ADR 0079, section 3).

   Default_Zone : constant String := "UTC";

   Nanoseconds : constant := 1_000_000_000;

   Read_Size : constant := 8192;
   --  The most bytes asked of the archive's reader at once.

   Format : constant Rose.Words.Word_32 := 2;
   --  The version of this server's part of the state:
   --
   --    the Time.Zones object's identifier
   --    the Time.Zones_Admin object's identifier (from format 2, #2161)
   --    the number of zones, then each zone's identifier and name, in the
   --    order they were given out
   --
   --  Cap_Set_Service, Library and Settings are the command's arguments,
   --  which Rose.Replacement hands over (#901). Read_State reads format 1
   --  too, from a version without Time.Zones_Admin.

   Context     : aliased Rose.Server.Server_Context;
   Library_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Tree_Cap    : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The library, and its Common.Tree, for its settings.

   Settings_Name      : constant String := "zone-settings";
   Settings_Directory : Rose.Interfaces.Files.Writable_Directory.Client
     .Writable_Directory_Client;
   Has_Settings       : Boolean := False;
   --  The library's rose/core/settings, writable, which Rose.Paths names
   --  //zone-settings, so that Set_System_Zone writes the setting with
   --  Ada.Text_IO, which commits it when it closes the file.

   Setting_Name : constant String := "time-zone";
   --  The setting's name in that directory, the last of Setting_Path.

   package Name_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   package Name_Sorting is new Name_Vectors.Generic_Sorting;

   Zone_Names : Name_Vectors.Vector;
   Listed     : Boolean := False;
   --  Every zone's name, in the order of their bytes, once Zone_Count or
   --  Zone_Name has asked for them.

   procedure List_Zones;
   --  Fill Zone_Names from the archive, unless it has been. Raises if the
   --  archive can't be read.

   Version_Name : constant String := "version";
   --  The tz database's version, a file of the archive that isn't a zone.

   --  The archive, read into memory the first time a zone is asked for.

   type Bytes_Access is access Ada.Streams.Stream_Element_Array;

   Archive_Bytes  : Bytes_Access;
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
   Admin_Id   : Rose.Objects.Capability_Identifier := 0;
   Has_Admin  : Boolean := False;
   Zone_Ids   : Identifier_Vectors.Vector;
   --  Whether Read_State has read the state of the version that this one
   --  takes over from, and the identifiers of Time.Zones, of
   --  Time.Zones_Admin if that version had one, and of each zone there,
   --  in the order of Zones_Given.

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

   overriding function Zone_Count
     (Item : in out Zones_Object)
      return Natural;

   overriding function Zone_Name
     (Item  : in out Zones_Object;
      Index : Positive)
      return String;

   The_Zones : aliased Zones_Object;

   type Admin_Object is
     limited new Admin_Server.Zones_Admin_Interface with null record;

   overriding function Zones_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability
   is (Admin_Server.Cap_Of (Context, Item));

   overriding procedure Set_System_Zone
     (Item : in out Admin_Object;
      Name : String);

   The_Admin : aliased Admin_Object;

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
      Settings        : Rose.Capabilities.Capability;
      Zones           : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
   begin
      Library_Cap := Library;
      if Library /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Files.Directory.Client.Open (Directory, Library);
         Tree_Cap := Directory.Tree_Cap;
      end if;

      if Settings /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Files.Writable_Directory.Client.Open
           (Settings_Directory, Settings);
         Rose.Paths.Add_Name (Settings_Name, Settings_Directory);
         Has_Settings := True;
      end if;

      if Taken_Over then
         Zones_Root_Server.Attach (Context, The_Zones'Access, Zones_Id);
         if Has_Admin then
            Admin_Server.Attach (Context, The_Admin'Access, Admin_Id);
         else
            Admin_Server.Attach (Context, The_Admin'Access);
         end if;
         for Index in 1 .. Zones_Given.Last_Index loop
            Zone_Server.Attach
              (Context, Zones_Given (Index), Zone_Ids (Index));
         end loop;
      else
         Zones_Root_Server.Attach (Context, The_Zones'Access);
         Admin_Server.Attach (Context, The_Admin'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Zones := The_Zones.Zones_Cap;
      Admin := The_Admin.Zones_Admin_Cap;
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

   ----------------
   -- List_Zones --
   ----------------

   procedure List_Zones is
   begin
      if Listed then
         return;
      end if;

      Open_Archive;
      for Node in Zip_Trees.Root .. Archive.Last_Node loop
         if not Archive.Is_Directory (Node)
           and then Archive.Path (Node) /= Version_Name
         then
            Zone_Names.Append (Archive.Path (Node));
         end if;
      end loop;
      Name_Sorting.Sort (Zone_Names);
      Listed := True;
   end List_Zones;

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
      Library : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Index   : Natural;
   begin
      if Archive.Is_Loaded then
         return;
      elsif Library_Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "zones: no library";
      end if;

      Rose.Interfaces.Files.Directory.Client.Open (Library, Library_Cap);
      Index := Library.Find_Entry (Group_Name);
      if Index = 0 then
         raise Constraint_Error with "zones: no " & Archive_Path;
      end if;

      declare
         Directory : Rose.Interfaces.Files.Directory.Directory_Object'Class
           := Library.Get_Directory (Index);
      begin
         Index := Directory.Find_Entry (Archive_Name);
         if Index = 0 then
            raise Constraint_Error with "zones: no " & Archive_Path;
         end if;

         declare
            File   : Rose.Interfaces.Files.File.File_Object'Class :=
              Directory.Get_Ordinary_File (Index);
            Size   : constant Ada.Streams.Stream_Element_Offset :=
              Ada.Streams.Stream_Element_Offset (File.Size);
            Bytes  : constant Bytes_Access :=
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
               raise Constraint_Error with "zones: " & Archive_Path
                 & " ends early";
            end if;

            Archive_Bytes := Bytes;
            Archive_Stream := new DCF.Streams.Array_Zipstream (Archive_Bytes);
            Archive.Load (Archive_Stream);
         end;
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
      if Version not in 1 | Format then
         raise Rose.Replacement.Bad_State with "zones: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Zones_Id);
      if Version >= 2 then
         Rose.Objects.Capability_Identifier'Read (Stream, Admin_Id);
         Has_Admin := True;
      end if;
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

   ---------------------
   -- Set_System_Zone --
   ---------------------

   overriding procedure Set_System_Zone
     (Item : in out Admin_Object;
      Name : String)
   is
      pragma Unreferenced (Item);
      Zone : constant Zone_Access := Find_Zone (Name);
      pragma Unreferenced (Zone);
      File : Ada.Text_IO.File_Type;
   begin
      --  Find_Zone raised if Name isn't a zone. The setting is written as
      --  a new version, which Close commits (ADR 0026).

      if not Has_Settings then
         raise Constraint_Error with "zones: the settings can't be written";
      end if;
      Ada.Text_IO.Create
        (File, Ada.Text_IO.Out_File,
         "//" & Settings_Name & "/" & Setting_Name);
      Ada.Text_IO.Put_Line (File, Name);
      Ada.Text_IO.Close (File);
   end Set_System_Zone;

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
      Rose.Objects.Capability_Identifier'Write
        (Stream, Admin_Server.Identifier_Of (Context, The_Admin'Access));
      Natural'Write (Stream, Natural (Zones_Given.Length));
      for Zone of Zones_Given loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Zone_Server.Identifier_Of (Context, Zone));
         String'Output (Stream, To_String (Zone.Name));
      end loop;
   end Write_State;

   ----------------
   -- Zone_Count --
   ----------------

   overriding function Zone_Count
     (Item : in out Zones_Object)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      List_Zones;
      return Natural (Zone_Names.Length);
   end Zone_Count;

   ---------------
   -- Zone_Name --
   ---------------

   overriding function Zone_Name
     (Item  : in out Zones_Object;
      Index : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      List_Zones;
      if Index > Zone_Names.Last_Index then
         raise Constraint_Error with "zones: no zone" & Index'Image;
      end if;
      return Zone_Names (Index);
   end Zone_Name;

end Zones_Server;
