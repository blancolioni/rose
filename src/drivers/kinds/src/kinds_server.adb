with Ada.Containers.Vectors;
with Ada.Strings.Fixed;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Files.Viewing_Kind_Registry;
with Rose.Interfaces.Files.Viewing_Kind_Registry.Server;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Launch.Client;

package body Kinds_Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word_32;

   package Registries renames Rose.Interfaces.Files.Viewing_Kind_Registry;
   package Registry_Server renames
     Rose.Interfaces.Files.Viewing_Kind_Registry.Server;

   Format : constant Rose.Words.Word_32 := 2;
   --  The version of this server's part of the state:
   --
   --    the registry object's identifier
   --    the number of kinds, then each kind's endpoint id, in the order
   --    they were added
   --    the number of viewers, then each one's kind (ADR 0074, section 9)
   --
   --  and, for kind I, counting from 1, the cap Kind.I, the launch
   --  interface of the command that serves it, and for viewer I, the cap
   --  Viewer.I. Format 1, from before viewers, has no viewers.
   --  Cap_Set_Service is the command's argument, which Rose.Replacement
   --  hands over (#901).

   Kinds_Only_Format : constant Rose.Words.Word_32 := 1;

   type Kind_Record is
      record
         Kind   : Rose.Objects.Endpoint_Id;
         Launch : Rose.Capabilities.Capability;
      end record;

   package Kind_Vectors is
     new Ada.Containers.Vectors (Positive, Kind_Record);

   Kinds   : Kind_Vectors.Vector;
   Viewers : Kind_Vectors.Vector;
   --  The kinds, and the commands that view a file as a kind, in the
   --  order they were added.

   Context     : aliased Rose.Server.Server_Context;
   Registry_Id : Rose.Objects.Capability_Identifier := 0;
   --  The identifier that the registry object had in the version that
   --  this one took over from, or 0.

   function Cap_Name
     (Prefix : String;
      Index  : Positive)
      return String
   is (Prefix & "."
       & Ada.Strings.Fixed.Trim (Positive'Image (Index), Ada.Strings.Left));
   --  The name in the state of the launch cap of kind Index, with the
   --  prefix Kind, or of viewer Index, with the prefix Viewer.

   function Find
     (Items : Kind_Vectors.Vector;
      Kind  : Rose.Objects.Endpoint_Id)
      return Natural;
   --  The index of Kind in Items, or 0.

   type Registry_Object is
     limited new Registry_Server.Viewing_Kind_Registry_Interface
   with null record;

   overriding function Kind_Table_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of
         (Context, Item, Registries.Kind_Table_Interface));

   overriding function Kind_Registry_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of
         (Context, Item, Registries.Kind_Registry_Interface));

   overriding function Viewing_Kind_Table_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of
         (Context, Item, Registries.Viewing_Kind_Table_Interface));

   overriding function Viewing_Kind_Registry_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of (Context, Item));

   overriding function View_For
     (Item : in out Registry_Object;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class;
   --  The launch interface of Kind's viewer. Raises if there is none.

   overriding procedure Add_Viewer
     (Item   : in out Registry_Object;
      Kind   : Rose.Objects.Endpoint_Id;
      Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class);
   --  Add the viewer of Kind, the command that Launch launches. Raises if
   --  Kind has a viewer already, or Kind is 0.

   overriding function Launch_For
     (Item : in out Registry_Object;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class;
   --  The launch interface of Kind's command. Raises if there is none.

   overriding procedure Add_Kind
     (Item   : in out Registry_Object;
      Kind   : Rose.Objects.Endpoint_Id;
      Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class);
   --  Add Kind, served by the command that Launch launches. Raises if the
   --  table has Kind already, or Kind is 0.

   The_Registry : aliased Registry_Object;

   procedure Read_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps;
      Prefix : String;
      Items  : in out Kind_Vectors.Vector);
   --  Read a count and that many kinds, each with the launch cap named
   --  with Prefix, into Items.

   procedure Write_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps;
      Prefix : String;
      Items  : Kind_Vectors.Vector);

   --------------
   -- Add_Kind --
   --------------

   overriding procedure Add_Kind
     (Item   : in out Registry_Object;
      Kind   : Rose.Objects.Endpoint_Id;
      Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      if Kind = 0 then
         raise Constraint_Error with "add kind: no kind";
      elsif Find (Kinds, Kind) /= 0 then
         raise Constraint_Error with "add kind: already a kind";
      end if;
      Kinds.Append ((Kind => Kind, Launch => Launch.Launch_Cap));
   end Add_Kind;

   ----------------
   -- Add_Viewer --
   ----------------

   overriding procedure Add_Viewer
     (Item   : in out Registry_Object;
      Kind   : Rose.Objects.Endpoint_Id;
      Launch : in out Rose.Interfaces.Processes.Launch.Launch_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      if Kind = 0 then
         raise Constraint_Error with "add viewer: no kind";
      elsif Find (Viewers, Kind) /= 0 then
         raise Constraint_Error with "add viewer: the kind has a viewer";
      end if;
      Viewers.Append ((Kind => Kind, Launch => Launch.Launch_Cap));
   end Add_Viewer;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Registry        : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Registry_Server.Attach (Context, The_Registry'Access, Registry_Id);
      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);
      Registry := The_Registry.Viewing_Kind_Registry_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ----------
   -- Find --
   ----------

   function Find
     (Items : Kind_Vectors.Vector;
      Kind  : Rose.Objects.Endpoint_Id)
      return Natural
   is
   begin
      for Index in 1 .. Items.Last_Index loop
         if Items (Index).Kind = Kind then
            return Index;
         end if;
      end loop;
      return 0;
   end Find;

   ----------------
   -- Launch_For --
   ----------------

   overriding function Launch_For
     (Item : in out Registry_Object;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Kinds, Kind);
   begin
      if Index = 0 then
         raise Constraint_Error with "launch for: not a kind";
      end if;
      return Rose.Interfaces.Processes.Launch.Client.From_Cap
        (Kinds (Index).Launch);
   end Launch_For;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format and then Version /= Kinds_Only_Format then
         raise Rose.Replacement.Bad_State with "kinds: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Registry_Id);
      Read_Table (Stream, Named, "Kind", Kinds);
      if Version = Format then
         Read_Table (Stream, Named, "Viewer", Viewers);
      end if;
   end Read_State;

   ----------------
   -- Read_Table --
   ----------------

   procedure Read_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps;
      Prefix : String;
      Items  : in out Kind_Vectors.Vector)
   is
      Count : Natural;
   begin
      Natural'Read (Stream, Count);
      for Index in 1 .. Count loop
         declare
            Item : Kind_Record;
         begin
            Rose.Objects.Endpoint_Id'Read (Stream, Item.Kind);
            Item.Launch := Named.Cap (Cap_Name (Prefix, Index));
            if Item.Kind = 0
              or else Item.Launch = Rose.Capabilities.Null_Capability
            then
               raise Rose.Replacement.Bad_State
                 with "kinds: no launch cap for a kind";
            end if;
            Items.Append (Item);
         end;
      end loop;
   end Read_Table;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   --------------
   -- View_For --
   --------------

   overriding function View_For
     (Item : in out Registry_Object;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Viewers, Kind);
   begin
      if Index = 0 then
         raise Constraint_Error with "view for: the kind has no viewer";
      end if;
      return Rose.Interfaces.Processes.Launch.Client.From_Cap
        (Viewers (Index).Launch);
   end View_For;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Registry_Server.Identifier_Of (Context, The_Registry'Access));
      Write_Table (Stream, Named, "Kind", Kinds);
      Write_Table (Stream, Named, "Viewer", Viewers);
   end Write_State;

   -----------------
   -- Write_Table --
   -----------------

   procedure Write_Table
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps;
      Prefix : String;
      Items  : Kind_Vectors.Vector)
   is
   begin
      Natural'Write (Stream, Natural (Items.Length));
      for Index in 1 .. Items.Last_Index loop
         Rose.Objects.Endpoint_Id'Write (Stream, Items (Index).Kind);
         Named.Add (Cap_Name (Prefix, Index), Items (Index).Launch);
      end loop;
   end Write_Table;

end Kinds_Server;
