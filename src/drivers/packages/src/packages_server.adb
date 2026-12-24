with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Packages.Maintenance.Server;
with Rose.Interfaces.Processes.Launch.Client;

package body Packages_Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;

   package Maintenance renames Rose.Interfaces.Packages.Maintenance;
   package Maintenance_Server renames Maintenance.Server;

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state:
   --
   --    the system's Packages.Maintenance object's identifier
   --    the number of packages in the system's table, which is 0 until
   --    installing is done (#2193)
   --
   --  Cap_Set_Service, Exec, Commands and Archives are the command's
   --  arguments, which Rose.Replacement hands over (#901).

   Context      : aliased Rose.Server.Server_Context;
   Commands     : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   --  The base system's registry, which a lookup asks first.

   Last_Found   : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The Launch that the last Find returned. The reply took a copy, and
   --  the next Find deletes this one, so that the server keeps one
   --  command's cap at most, and not one for each lookup.

   Taken_Over   : Boolean := False;
   System_Id    : Rose.Objects.Capability_Identifier := 0;
   --  Set by Read_State: the identifier of the system's object, which
   --  holders' caps name.

   --  The system's layer (ADR 0077, section 2).

   type Layer_Object is
     limited new Maintenance_Server.Maintenance_Interface with null record;

   overriding function Lookup_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of
         (Context, Item, Maintenance.Lookup_Interface));

   overriding function Installed_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of
         (Context, Item, Maintenance.Installed_Interface));

   overriding function Maintenance_Cap
     (Item : in out Layer_Object)
      return Rose.Capabilities.Capability
   is (Maintenance_Server.Cap_Of (Context, Item));

   overriding function Find
     (Item : in out Layer_Object;
      Name : String)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class;

   overriding function First_Position
     (Item : in out Layer_Object;
      From : String)
      return Natural;

   overriding function Name_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String;

   overriding function Installed_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String;

   overriding function Library
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class;

   overriding procedure Install
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Remove
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String);

   The_System : aliased Layer_Object;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Exec            : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Archives        : Rose.Capabilities.Capability;
      System          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Exec, Archives);
      --  Their caps stay in the process's table, for installing, which
      --  #2193 adds.
   begin
      Rose.Interfaces.Commands.Lookup.Client.Open
        (Packages_Server.Commands, Commands);

      if Taken_Over then
         Maintenance_Server.Attach (Context, The_System'Access, System_Id);
      else
         Maintenance_Server.Attach (Context, The_System'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      System := The_System.Maintenance_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ----------
   -- Find --
   ----------

   --  The base system's registry has every name that it knows, and the
   --  system's packages have none yet (#2193), so the registry's answer
   --  is the layer's.

   overriding function Find
     (Item : in out Layer_Object;
      Name : String)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if Last_Found /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Last_Found);
         Last_Found := Rose.Capabilities.Null_Capability;
      end if;

      declare
         Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Commands.Find (Name);
      begin
         Last_Found := Found.Launch_Cap;
      end;

      return Rose.Interfaces.Processes.Launch.Client.From_Cap (Last_Found);
   end Find;

   --------------------
   -- First_Position --
   --------------------

   overriding function First_Position
     (Item : in out Layer_Object;
      From : String)
      return Natural
   is
      pragma Unreferenced (Item);
   begin
      return Commands.First_Position (From);
   end First_Position;

   -------------
   -- Install --
   -------------

   overriding procedure Install
     (Item    : in out Layer_Object;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
      pragma Unreferenced (Item, Archive);
   begin
      raise Program_Error with "packages: installing is not done (#2193)";
   end Install;

   ------------------
   -- Installed_At --
   ------------------

   overriding function Installed_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String
   is
      pragma Unreferenced (Item, Position);
   begin
      return "";
   end Installed_At;

   -------------
   -- Library --
   -------------

   overriding function Library
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return raise Constraint_Error
        with "packages: no package " & Name & " in major " & Major;
   end Library;

   -------------
   -- Name_At --
   -------------

   overriding function Name_At
     (Item     : in out Layer_Object;
      Position : Positive)
      return String
   is
      pragma Unreferenced (Item);
   begin
      return Commands.Name_At (Position);
   end Name_At;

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
         raise Rose.Replacement.Bad_State with "packages: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, System_Id);
      Natural'Read (Stream, Count);
      if Count /= 0 then
         raise Rose.Replacement.Bad_State
           with "packages: a table of packages, which this version can't"
           & " read";
      end if;
      Taken_Over := True;
   end Read_State;

   ------------
   -- Remove --
   ------------

   overriding procedure Remove
     (Item  : in out Layer_Object;
      Name  : String;
      Major : String)
   is
      pragma Unreferenced (Item);
   begin
      raise Constraint_Error
        with "packages: no package " & Name & " in major " & Major;
   end Remove;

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
      pragma Unreferenced (Named);
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Maintenance_Server.Identifier_Of (Context, The_System'Access));
      Natural'Write (Stream, 0);
   end Write_State;

end Packages_Server;
