with Ada.Text_IO;

with Rose.Server;

with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;

package body Package_Holder is

   use type Rose.Capabilities.Capability;

   Context : Rose.Server.Server_Context;

   Package_Name : constant String := "Rose.Core.Package_Test";
   Major        : constant String := "1";
   Listed       : constant String := Package_Name & " 1 1.0.0";
   Command      : constant String := "package-echo";
   Qualified    : constant String := "rose.core.package_test.package-echo";
   Link_Name    : constant String := "rose-core-package-test-1";
   Archive_Name : constant String := "rose-core-package-test-1-1.0.0.zip";
   --  The test package, as scripts/make-test-packages makes it, and the
   --  names that the packages server gives it.

   type Holder_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Holder_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Holder_Object);

   The_Holder : aliased Holder_Object;

   Packages : Rose.Interfaces.Packages.Maintenance.Client
     .Maintenance_Client;
   Archives : Rose.Interfaces.Files.Writable_Directory.Client
     .Writable_Directory_Client;
   Library  : Rose.Interfaces.Files.Directory.Client.Directory_Client;

   Checked : Boolean := False;
   --  Set once the package has been checked after a restore. The check
   --  removes it, so it is made once; the variable is saved with the rest
   --  of the process.

   function Finds (Name : String) return Boolean;
   --  Whether the layer finds the command Name: a name that it doesn't
   --  have gives the null cap, as the registry's does.

   function Has_Library return Boolean;
   --  Whether the layer gives the package's library.

   function Installed_First return String;
   --  The first package that the layer lists.

   procedure Report (Failure : String);
   --  Write the result: Failure, if it isn't "".

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Layer    : Rose.Capabilities.Capability;
      Archives : Rose.Capabilities.Capability;
      Library  : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);
      Packages.Open (Layer);
      Package_Holder.Archives.Open (Archives);
      Package_Holder.Library.Open (Library);
      Ada.Text_IO.Put_Line ("hold_packages: holding the test package");
   end Create_Server;

   -----------
   -- Finds --
   -----------

   function Finds (Name : String) return Boolean is
   begin
      declare
         Launch : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Packages.Find (Name);
      begin
         return Launch.Launch_Cap /= Rose.Capabilities.Null_Capability;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Finds;

   -----------------
   -- Has_Library --
   -----------------

   function Has_Library return Boolean is
   begin
      declare
         Tree : constant Rose.Interfaces.Files.Directory
           .Directory_Object'Class := Packages.Library (Package_Name, Major);
         pragma Unreferenced (Tree);
      begin
         return True;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Has_Library;

   ---------------------
   -- Installed_First --
   ---------------------

   function Installed_First return String is
   begin
      return Packages.Installed_At (1);
   end Installed_First;

   ------------
   -- Report --
   ------------

   procedure Report (Failure : String) is
   begin
      if Failure = "" then
         Ada.Text_IO.Put_Line
           ("hold_packages: restored: the package was still installed, "
            & "and is removed");
      else
         Ada.Text_IO.Put_Line ("hold_packages: FAIL: restored: " & Failure);
      end if;
   end Report;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
   begin
      if Checked then
         return;
      end if;
      Checked := True;

      if Installed_First /= Listed then
         Report ("listed """ & Installed_First & """");
      elsif not Finds (Command) or else not Finds (Qualified) then
         Report ("its command was not found");
      elsif not Has_Library then
         Report ("its library was not found");
      elsif Library.Find_Entry (Link_Name) = 0 then
         Report ("its library was not linked");
      elsif Archives.Find_Entry (Archive_Name) = 0 then
         Report ("its archive was not there");
      else
         Packages.Remove (Package_Name, Major);
         if Installed_First /= "" then
            Report ("removed, but listed """ & Installed_First & """");
         elsif Finds (Command) or else Finds (Qualified) then
            Report ("removed, but its command was found");
         elsif Has_Library then
            Report ("removed, but its library was found");
         elsif Library.Find_Entry (Link_Name) /= 0 then
            Report ("removed, but its library was still linked");
         elsif Archives.Entry_Count /= 0 then
            Report ("removed, but an archive was left");
         else
            Report ("");
         end if;
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Report ("a call failed");
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Package_Holder;
