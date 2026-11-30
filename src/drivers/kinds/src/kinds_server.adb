with Ada.Containers.Vectors;

with Rose.Objects;
with Rose.Server;

with Rose.Interfaces.Files.Kind_Registry;
with Rose.Interfaces.Files.Kind_Registry.Server;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Launch.Client;

package body Kinds_Server is

   use type Rose.Objects.Endpoint_Id;

   package Registries renames Rose.Interfaces.Files.Kind_Registry;
   package Registry_Server renames Rose.Interfaces.Files.Kind_Registry.Server;

   type Kind_Record is
      record
         Kind   : Rose.Objects.Endpoint_Id;
         Launch : Rose.Capabilities.Capability;
      end record;

   package Kind_Vectors is
     new Ada.Containers.Vectors (Positive, Kind_Record);

   Kinds : Kind_Vectors.Vector;
   --  The kinds, in the order they were added.

   Context : aliased Rose.Server.Server_Context;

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

   procedure Create_Server (Registry : out Rose.Capabilities.Capability) is
   begin
      Registry_Server.Attach (Context, The_Registry'Access);
      Registry := The_Registry.Kind_Registry_Cap;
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

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Kinds_Server;
