with Ada.Containers.Vectors;
with Ada.Strings.Fixed;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Files.Kind_Registry;
with Rose.Interfaces.Files.Kind_Registry.Server;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Launch.Client;

package body Kinds_Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word_32;

   package Registries renames Rose.Interfaces.Files.Kind_Registry;
   package Registry_Server renames Rose.Interfaces.Files.Kind_Registry.Server;

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state:
   --
   --    the registry object's identifier
   --    the number of kinds, then each kind's endpoint id, in the order
   --    they were added
   --
   --  and, for kind I, counting from 1, the cap Kind.I, the launch
   --  interface of the command that serves it. Cap_Set_Service is the
   --  command's argument, which Rose.Replacement hands over (#901).

   type Kind_Record is
      record
         Kind   : Rose.Objects.Endpoint_Id;
         Launch : Rose.Capabilities.Capability;
      end record;

   package Kind_Vectors is
     new Ada.Containers.Vectors (Positive, Kind_Record);

   Kinds : Kind_Vectors.Vector;
   --  The kinds, in the order they were added.

   Context     : aliased Rose.Server.Server_Context;
   Registry_Id : Rose.Objects.Capability_Identifier := 0;
   --  The identifier that the registry object had in the version that
   --  this one took over from, or 0.

   function Cap_Name (Index : Positive) return String
   is ("Kind."
       & Ada.Strings.Fixed.Trim (Positive'Image (Index), Ada.Strings.Left));
   --  The name of kind Index's launch cap in the state.

   type Registry_Object is
     limited new Registry_Server.Kind_Registry_Interface with null record;

   overriding function Kind_Table_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of
         (Context, Item, Registries.Kind_Table_Interface));

   overriding function Kind_Registry_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of (Context, Item));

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
      elsif (for some Known of Kinds => Known.Kind = Kind) then
         raise Constraint_Error with "add kind: already a kind";
      end if;
      Kinds.Append ((Kind => Kind, Launch => Launch.Launch_Cap));
   end Add_Kind;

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
      Registry := The_Registry.Kind_Registry_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ----------------
   -- Launch_For --
   ----------------

   overriding function Launch_For
     (Item : in out Registry_Object;
      Kind : Rose.Objects.Endpoint_Id)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      for Known of Kinds loop
         if Known.Kind = Kind then
            return Rose.Interfaces.Processes.Launch.Client.From_Cap
              (Known.Launch);
         end if;
      end loop;
      raise Constraint_Error with "launch for: not a kind";
   end Launch_For;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "kinds: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Registry_Id);
      Natural'Read (Stream, Count);

      for Index in 1 .. Count loop
         declare
            Item : Kind_Record;
         begin
            Rose.Objects.Endpoint_Id'Read (Stream, Item.Kind);
            Item.Launch := Named.Cap (Cap_Name (Index));
            if Item.Kind = 0
              or else Item.Launch = Rose.Capabilities.Null_Capability
            then
               raise Rose.Replacement.Bad_State
                 with "kinds: no launch cap for a kind";
            end if;
            Kinds.Append (Item);
         end;
      end loop;
   end Read_State;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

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
      Natural'Write (Stream, Natural (Kinds.Length));

      for Index in 1 .. Kinds.Last_Index loop
         Rose.Objects.Endpoint_Id'Write (Stream, Kinds (Index).Kind);
         Named.Add (Cap_Name (Index), Kinds (Index).Launch);
      end loop;
   end Write_State;

end Kinds_Server;
