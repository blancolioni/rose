with Ada.Text_IO;

with Rose.Server;

with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;

package body Package_Holder is

   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   Context : Rose.Server.Server_Context;

   Package_Name : constant String := "Rose.Core.Package_Test";
   Major        : constant String := "1";
   Listed       : constant String := Package_Name & " 1 1.0.0";
   Command      : constant String := "package-echo";
   Qualified    : constant String := "rose.core.package_test.package-echo";
   Link_Path    : constant String := "rose/core/package-test/1";
   Archive_Name : constant String := "rose-core-package-test-1-1.0.0.zip";
   Tests_Path   : constant String := "rose/core/tests/1";
   Made_Name    : constant String := "rose-core-package-test-1.0.0.zip";
   --  The test package, as scripts/make-test-packages makes it, the
   --  names that the packages server gives it, and where the library
   --  has it.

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

   function Has_Path (Path : String) return Boolean;
   --  Whether the library has the directory Path, such as
   --  rose/core/package-test/1, reached a name at a time (ADR 0077,
   --  section 9; #2397).

   procedure With_Path
     (Parent  : in out Rose.Interfaces.Files.Directory
                  .Directory_Object'Class;
      Path    : String;
      Process : not null access procedure
        (Directory : in out Rose.Interfaces.Files.Directory
                       .Directory_Object'Class);
      Found   : out Boolean);
   --  Call Process with the directory at Path below Parent, if it has
   --  one, and say whether it did.

   function Is_Listed return Boolean;
   --  Whether the layer lists the test package, as Listed. It lists the
   --  packages that the install list installed too (#2079).

   function Reinstalled return Boolean;
   --  Install the test package again, from the library's
   --  rose/core/tests/1, the test install's package (#2336), so that
   --  test-boot finds it installed, and petal
   --  binding its command's roles to the package's directories (#2078).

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

   --------------
   -- Has_Path --
   --------------

   function Has_Path (Path : String) return Boolean is
      Found : Boolean;

      procedure Nothing
        (Directory : in out Rose.Interfaces.Files.Directory
                       .Directory_Object'Class)
      is null;

   begin
      With_Path (Library, Path, Nothing'Access, Found);
      return Found;
   end Has_Path;

   ---------------
   -- Is_Listed --
   ---------------

   function Is_Listed return Boolean is
      Position : Positive := 1;
   begin
      loop
         declare
            Text : constant String := Packages.Installed_At (Position);
         begin
            if Text = "" then
               return False;
            elsif Text = Listed then
               return True;
            end if;
         end;
         Position := Position + 1;
      end loop;
   end Is_Listed;

   -----------------
   -- Reinstalled --
   -----------------

   function Reinstalled return Boolean is
      Installed : Boolean := False;
      Found     : Boolean;

      procedure Install
        (Tests : in out Rose.Interfaces.Files.Directory
                   .Directory_Object'Class);

      -------------
      -- Install --
      -------------

      procedure Install
        (Tests : in out Rose.Interfaces.Files.Directory
                   .Directory_Object'Class)
      is
         Index : constant Natural := Tests.Find_Entry (Made_Name);
      begin
         if Index /= 0 then
            declare
               Archive : Rose.Interfaces.Files.File.File_Object'Class :=
                 Tests.Get_Ordinary_File (Index);
            begin
               Packages.Install (Archive);
               Installed := True;
            end;
         end if;
      end Install;

   begin
      With_Path (Library, Tests_Path, Install'Access, Found);
      return Found and then Installed and then Is_Listed;
   end Reinstalled;

   ------------
   -- Report --
   ------------

   procedure Report (Failure : String) is
   begin
      if Failure = "" then
         Ada.Text_IO.Put_Line
           ("hold_packages: restored: the package was still installed, "
            & "and is removed and installed again");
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

      if not Is_Listed then
         Report ("it was not listed");
      elsif not Finds (Command) or else not Finds (Qualified) then
         Report ("its command was not found");
      elsif not Has_Library then
         Report ("its library was not found");
      elsif not Has_Path (Link_Path) then
         Report ("its library was not linked");
      elsif Archives.Find_Entry (Archive_Name) = 0 then
         Report ("its archive was not there");
      else
         Packages.Remove (Package_Name, Major);
         if Is_Listed then
            Report ("removed, but still listed");
         elsif Finds (Command) or else Finds (Qualified) then
            Report ("removed, but its command was found");
         elsif Has_Library then
            Report ("removed, but its library was found");
         elsif Has_Path (Link_Path) then
            Report ("removed, but its library was still linked");
         elsif Archives.Find_Entry (Archive_Name) /= 0 then
            Report ("removed, but its archive was left");
         elsif not Reinstalled then
            Report ("removed, but not installed again");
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

   ---------------
   -- With_Path --
   ---------------

   procedure With_Path
     (Parent  : in out Rose.Interfaces.Files.Directory
                  .Directory_Object'Class;
      Path    : String;
      Process : not null access procedure
        (Directory : in out Rose.Interfaces.Files.Directory
                       .Directory_Object'Class);
      Found   : out Boolean)
   is
      Slash : Natural := 0;
   begin
      for I in Path'Range loop
         if Path (I) = '/' then
            Slash := I;
            exit;
         end if;
      end loop;

      declare
         Name  : constant String :=
           (if Slash = 0 then Path else Path (Path'First .. Slash - 1));
         Index : constant Natural := Parent.Find_Entry (Name);
      begin
         Found := False;
         if Index = 0
           or else Parent.Entry_File_Kind (Index)
             /= Rose.Interfaces.Files.Directory.Directory
         then
            return;
         end if;

         declare
            Child : Rose.Interfaces.Files.Directory.Directory_Object'Class :=
              Parent.Get_Directory (Index);
         begin
            if Slash = 0 then
               Process (Child);
               Found := True;
            else
               With_Path
                 (Child, Path (Slash + 1 .. Path'Last), Process, Found);
            end if;
         end;
      end;
   end With_Path;

end Package_Holder;
