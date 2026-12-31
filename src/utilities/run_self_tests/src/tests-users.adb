with Rose.System_Calls.Own_Bank;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Core.User_Client;
with Rose.System_Calls;
with Rose.Words;

with Ada.Streams;

with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Users.User.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Packages.Maintenance;
with Rose.Interfaces.Packages.User_Layers.Client;

with Tests.Files;
with Tests.Registry;

package body Tests.Users is

   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   -----------------
   -- Create_User --
   -----------------

   function Create_User
     (Name : String;
      Home : Rose.Capabilities.Capability;
      Bank : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
      return Rose.Capabilities.Capability
   is
      User_Launch : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                      renames Tests.Registry.Launcher ("user").all;
      User_Bank   : constant Rose.Capabilities.Capability :=
                      (if Bank = Rose.Capabilities.Null_Capability
                       then Rose.System_Calls.Own_Bank.Cap
                       else Bank);
      Endpoint    : constant Rose.Capabilities.Capability :=
                      User_Launch.Launch_Command (User_Bank);
      User        : Rose.Capabilities.Capability;
      Control     : Rose.Capabilities.Capability;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      Start_User (Endpoint, Name, Home, User_Bank, User, Control);
      return User;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return Rose.Capabilities.Null_Capability;
   end Create_User;

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": ");
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

   ------------------
   -- Session_Test --
   ------------------

   function Session_Test return Boolean is
      use Ada.Streams;
      use type Rose.Words.Word_64;
      package Files renames Rose.Interfaces.Files.Writable_File.Client;
      Hello   : constant Stream_Element_Array (1 .. 5) :=
                  (Character'Pos ('h'), Character'Pos ('e'),
                   Character'Pos ('l'), Character'Pos ('l'),
                   Character'Pos ('o'));
      Own     : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
                  Tests.Registry.Own_Bank_Client.all;
      User_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Own.Create_Sub_Bank (0, 0);

      function Check return Boolean;
      --  The test itself, so that the user's bank is destroyed however
      --  it ends.

      -----------
      -- Check --
      -----------

      function Check return Boolean is
         Home : Rose.Interfaces.Files.Writable_Directory.Client
           .Writable_Directory_Client;
         User : Rose.Interfaces.Users.User.Client.User_Client;
         Before_Pages, Pages, Page_Limit : Rose.Words.Word_64;
         Before_Regions, Regions, Region_Limit : Rose.Words.Word;
      begin
         Home.Open
           (Tests.Registry.Launch_Directory);
         User.Open
           (Create_User
              ("session", Home.Get_Interface_Cap, User_Bank.Bank_Cap));
         if User.User_Cap = Rose.Capabilities.Null_Capability then
            return Fail ("cannot launch a user");
         end if;

         User_Bank.Get_Usage
           (Before_Pages, Before_Regions, Page_Limit, Region_Limit);

         declare
            Session  : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                         User.New_Session;
            File     : Files.Writable_File_Client;
         begin
            File.Open (Tests.Registry.Launch_File (Session.Bank_Cap));
            if File.Get_Interface_Cap = Rose.Capabilities.Null_Capability
            then
               return Fail ("no file server");
            end if;
            Tests.Files.Append (File, Hello);
            if File.Size /= Hello'Length then
               return Fail ("the file doesn't work");
            end if;

            User_Bank.Get_Usage (Pages, Regions, Page_Limit, Region_Limit);
            if Regions <= Before_Regions then
               return Fail ("the session's storage is not in the user's");
            end if;

            --  Ending the session destroys its bank, which ends the
            --  server without asking it.

            Session.Destroy;

            begin
               Ada.Text_IO.Put (Storage_Count'Image (File.Size));
               return Fail ("the file answers after the session ended");
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end;

         User_Bank.Get_Usage (Pages, Regions, Page_Limit, Region_Limit);
         if Pages /= Before_Pages or else Regions /= Before_Regions then
            Ada.Text_IO.Put
              (Rose.Words.Word_64'Image (Before_Pages)
               & Rose.Words.Word'Image (Before_Regions)
               & Rose.Words.Word_64'Image (Pages)
               & Rose.Words.Word'Image (Regions));
            return Fail ("the session's storage was not released");
         end if;

         --  The user's packages bank is one bank, made once, and a
         --  region reserved from it is charged to the user's bank
         --  (#2076).

         declare
            Packages : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                         User.Packages_Bank;
            Again    : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                         User.Packages_Bank;
         begin
            if Packages.Index /= Again.Index then
               return Fail ("the packages bank is not the same bank");
            end if;

            declare
               Region : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                          Packages.Reserve_Storage (4096);
            begin
               User_Bank.Get_Usage
                 (Pages, Regions, Page_Limit, Region_Limit);
               if Regions <= Before_Regions then
                  return Fail
                    ("the packages bank is not charged to the user's");
               end if;
               Region.Release;
            end;
         end;

         return True;
      end Check;

      Result : Boolean;
   begin
      Ada.Text_IO.Put ("Session test");
      Result := Check;

      --  The user's bank ends the user and its home directory.

      User_Bank.Destroy;
      return Result;
   end Session_Test;

   ----------------
   -- Start_User --
   ----------------

   procedure Start_User
     (Endpoint : Rose.Capabilities.Capability;
      Name     : String;
      Home     : Rose.Capabilities.Capability;
      Bank     : Rose.Capabilities.Capability;
      User     : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Previous : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      Fresh : constant Boolean :=
        Previous = Rose.Capabilities.Null_Capability;

      function Given
        (Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability
      is (if Fresh then Cap else Rose.Capabilities.Null_Capability);
      --  A new version takes its caps from the old one (#901), so a
      --  handover passes Previous alone.

   begin
      Rose.Core.User_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Given (Tests.Registry.Create_Endpoint),
         Cap_Set_Service => Given (Tests.Registry.Cap_Sets),
         Name            => (if Fresh then Name else ""),
         Home            => Given (Home),
         Bank            => Given (Bank),
         First_Process   =>
           Given (Tests.Registry.Launcher_Cap ("petal")),
         User            => User,
         Control         => Control,
         Previous        => Previous);
   end Start_User;

   ----------------------
   -- User_Layers_Test --
   ----------------------

   function User_Layers_Test return Boolean is
      package Directories renames Rose.Interfaces.Files.Directory.Client;
      package Homes renames Rose.Interfaces.Files.Writable_Directory.Client;
      subtype Layer_Class is
        Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;

      Test_Package : constant String := "Rose.Core.Package_Test";
      Test_Archive : constant String := "rose-core-package-test-1.0.0.zip";
      --  The test package, as scripts/make-test-packages makes it.

      Maker       : Rose.Interfaces.Packages.User_Layers.Client
        .User_Layers_Client;
      Tests_Dir   : Directories.Directory_Client;
      Kinds       : Rose.Capabilities.Capability;
      First_Home  : Homes.Writable_Directory_Client;
      Second_Home : Homes.Writable_Directory_Client;
      First_User  : Rose.Interfaces.Users.User.Client.User_Client;
      Second_User : Rose.Interfaces.Users.User.Client.User_Client;

      function Lists_Test_Package (Layer : in out Layer_Class) return Boolean
      is (Layer.Installed_At (1)'Length > Test_Package'Length + 3
          and then Layer.Installed_At (1)
            (1 .. Test_Package'Length + 3) = Test_Package & " 1 ");
      --  Whether Layer's first package is major 1 of the test package.

   begin
      Ada.Text_IO.Put ("User layers test");

      if Tests.Registry.User_Layers = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no User_Layers)");
         return True;
      elsif Tests.Registry.Tests_Library = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory for Core.Tests_Library");
      end if;

      --  Homes with a table of kinds that has the zip kind, as auth gives
      --  each user's home, so that the packages server can keep the
      --  archive in home/packages.

      Kinds := Tests.Registry.Test_Kinds;
      if Kinds = Rose.Capabilities.Null_Capability then
         return Fail ("no kinds server");
      end if;

      Maker.Open (Tests.Registry.User_Layers);
      Tests_Dir.Open (Tests.Registry.Tests_Library);
      First_Home.Open (Tests.Registry.Launch_Directory (Kinds => Kinds));
      Second_Home.Open (Tests.Registry.Launch_Directory (Kinds => Kinds));
      First_User.Open
        (Create_User ("layers-first", First_Home.Get_Interface_Cap));
      Second_User.Open
        (Create_User ("layers-second", Second_Home.Get_Interface_Cap));
      if First_User.User_Cap = Rose.Capabilities.Null_Capability
        or else Second_User.User_Cap = Rose.Capabilities.Null_Capability
      then
         return Fail ("cannot launch the users");
      end if;

      declare
         First  : Layer_Class := Maker.For_User (First_User);
         Second : Layer_Class := Maker.For_User (Second_User);
         Index  : constant Natural := Tests_Dir.Find_Entry (Test_Archive);
      begin
         if Index = 0 then
            return Fail ("no " & Test_Archive);
         end if;

         declare
            Archive : Rose.Interfaces.Files.File.File_Object'Class :=
              Tests_Dir.Get_Ordinary_File (Index);
         begin
            First.Install (Archive);
         end;

         if not Lists_Test_Package (First) then
            return Fail ("the first user's layer doesn't list the package");
         elsif Second.Installed_At (1) /= "" then
            return Fail ("the second user's layer lists the first's package");
         elsif First.Archive_Deleted (Test_Package, "1") then
            return Fail ("the archive is deleted as soon as it is installed");
         end if;

         --  The user deletes the archive from home/packages, which the
         --  packages server made in the first user's home.

         declare
            Folder : constant Natural := First_Home.Find_Entry ("packages");
         begin
            if Folder = 0 then
               return Fail ("no home/packages");
            end if;

            declare
               Archives : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   First_Home.Get_Writable_Directory (Folder);
            begin
               if Archives.Entry_Count /= 1 then
                  return Fail ("home/packages doesn't hold one archive");
               end if;
               Archives.Delete_File (Archives.Entry_Name (1));
            end;
         end;

         if not First.Archive_Deleted (Test_Package, "1") then
            return Fail ("the layer didn't notice the deleted archive");
         elsif Second.Installed_At (1) /= "" then
            return Fail ("the second user's layer has a package");
         end if;

         First.Remove (Test_Package, "1");
         if First.Installed_At (1) /= "" then
            return Fail ("the package was not removed");
         end if;
      end;

      return True;
   end User_Layers_Test;

   ---------------
   -- User_Test --
   ---------------

   function User_Test return Boolean is
      User_Name : constant String := "test";
      Home      : Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;
      User      : Rose.Interfaces.Users.User.Client.User_Client;
   begin
      Ada.Text_IO.Put ("User test");

      Home.Open
        (Tests.Registry.Launch_Directory);

      --  The user is launched as a command, whose launch call gives it a
      --  create endpoint cap, the cap set server, its home directory, its
      --  bank, and its name.

      User.Open (Create_User (User_Name, Home.Get_Interface_Cap));
      if User.User_Cap = Rose.Capabilities.Null_Capability then
         return Fail ("cannot launch a user");
      end if;

      if User.Name /= User_Name then
         return Fail ("wrong name");
      end if;

      --  A file created through the user's home directory is in the
      --  directory that the user was given.

      declare
         User_Home : Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class :=
             User.Home_Directory;
         Created   : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class :=
             User_Home.Create_File (".petalrc");
      begin
         if Created.Writable_File_Cap = Rose.Capabilities.Null_Capability
         then
            return Fail ("cannot create a file in the home directory");
         end if;
      end;

      if Home.Entry_Count /= 1
        or else Home.Find_Entry (".petalrc") /= 1
      then
         return Fail ("the home directory is not the one given");
      end if;

      --  The user starts with petal (#525): its first process is petal's
      --  Launch, whose metadata is petal's.

      declare
         First : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                   User.First_Process;
         Petal : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
                   Tests.Registry.Launcher ("petal").all;
      begin
         if First.Metadata'Length = 0
           or else First.Metadata /= Petal.Metadata
         then
            return Fail ("the first process is not petal");
         end if;
      end;

      return True;
   end User_Test;

end Tests.Users;
