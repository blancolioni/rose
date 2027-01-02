with System.Storage_Elements;

with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Rose.Console_IO;

with Rose.Invocation;
with Rose.Launch_Calls;
with Rose.Launch_Manifests;
with Rose.System_Calls;

with Rose.Interfaces.Devices.Network_Device.Client;
with Rose.Interfaces.Caps.Constructor.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Processes.Exec.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Commands.Map.Client;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client.Conversions;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Screens.Lockable_Terminal;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Time.Clock_Admin;
with Rose.Interfaces.Devices.Event_Source;

with Restore.Checkpoints;
with Restore.Command_Line;
with Restore.Replacing;

package body Restore.Installer is

   Set_Commands_Endpoint        : constant Rose.Objects.Endpoint_Id :=
     16#A31D_902D_8161_19F0#;
   Set_Cap_Set_Service_Endpoint : constant Rose.Objects.Endpoint_Id :=
     16#7853_68A7_304C_B079#;
   --  The endpoint ids of Screens.Session_Console's Set_Commands and
   --  Set_Cap_Set_Service, as interfaces/endpoint-ids.txt lists them.
   --  The kernel target has no Session_Console package, since its
   --  operations take interfaces that the kernel target doesn't build,
   --  so restore binds them by these ids (#2080, #2206).

   function Skip_Test_Program
     (Name  : String;
      Flags : Install_Flag_Array)
      return Boolean;
   --  True if Name is a program only for the tests, and this isn't a
   --  test install (#1009), or a program only for the display, and this
   --  is a text-only install or the update of a text-only system (#1941),
   --  in which case it says so on the console.

   type Array_Of_Capabilities is
     array (Positive range <>) of Rose.Capabilities.Capability;

   procedure Get_Interface
     (Cap            : Rose.Capabilities.Capability;
      Interface_Caps : out Array_Of_Capabilities);
   --  Every cap of the reply to an invocation of Cap, which isn't an
   --  interface's: an interface's caps are bound by endpoint id (ADR
   --  0075, #2206).

   function Get_Public_Interface_From_Process
     (Process_Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;

   procedure Launch_Command_Program
     (Launch_Cap : Rose.Capabilities.Capability;
      Name       : String;
      Flags      : Install_Flag_Array;
      First      : out Rose.Capabilities.Capability;
      Second     : out Rose.Capabilities.Capability;
      Third      : out Rose.Capabilities.Capability);
   --  Launch the command whose Launch interface is Launch_Cap, which the
   --  install list names with Is_Command, against exec's bank, with the
   --  cap set server's Constructor as its Caps.Cap_Set_Service, and with
   --  input's Input_Sources as Devices.Input_Sources_Service if Flags has
   --  Requires_Input_Sources (#1779), and with random's Entropy.Random as
   --  Entropy.Random_Service and its Entropy.Sink as
   --  Entropy.Sink_Service once random is installed (#1874, #1875), and
   --  with a new Entropy.Source of random's as Entropy.Source_Service if
   --  Flags has Requires_Entropy (#1875). First,
   --  Second and Third are its first three results, or null for each it
   --  doesn't have, as for a command with no results, and all are null
   --  if its launch call failed, which the console reports with Name
   --  (#1094).

   function Get_Ancestor_Interface
     (Interface_Cap : Rose.Capabilities.Capability;
      Ancestor      : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   renames Rose.System_Calls.Ancestor_Cap;
   --  The interface cap of the ancestor whose interface id is Ancestor,
   --  of the interface of Interface_Cap (#2206).

   Reader_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Screens.Terminal.Reader_Interface;
   Writer_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Screens.Terminal.Writer_Interface;
   --  The ancestors of Terminal (interfaces/terminal.idl).

   Terminal_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Screens.Terminal.Terminal_Interface;
   --  Terminal, the ancestor of Lockable_Terminal and Surface_Console
   --  (interfaces/screens-surface_console.idl, #655).

   Lockable_Terminal_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Screens.Lockable_Terminal
               .Lockable_Terminal_Interface;
   --  Lockable_Terminal, the ancestor of Surface_Console (#507).

   function Has_Network_Card
     (Device_Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  True if the Network_Device that Device_Cap names has a MAC address,
   --  which a card's process gives only when it has its card (#1760).

   function Take_Console_Lock
     (Lockable_Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  The console's Console_Lock, from Take_Lock on its Lockable_Terminal,
   --  for the lock process that init launches (ADR 0018, #507), or null.

   Clock_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Time.Clock_Admin.Clock_Interface;
   --  The ancestor of Clock_Admin (interfaces/clock_admin.idl).

   Remote_Hosts_Ancestor   : constant Rose.Objects.Endpoint_Id :=
     16#ABAE_A1AC_D09C_9C93#;
   Local_Ports_Ancestor    : constant Rose.Objects.Endpoint_Id :=
     16#0416_D1C5_17A2_5655#;
   Network_Status_Ancestor : constant Rose.Objects.Endpoint_Id :=
     16#9524_9146_C968_6F89#;
   --  Ancestors of Network.Stack (interfaces/network-stack.idl, #297):
   --  the interface ids of Remote_Hosts, Local_Ports and Status, as
   --  interfaces/endpoint-ids.txt lists them. The kernel target doesn't
   --  build the network interfaces.

   Event_Source_Ancestor : Rose.Objects.Endpoint_Id
     renames Rose.Interfaces.Devices.Event_Source.Event_Source_Interface;
   --  The keyboard's ancestor of Input_Controller, which ps2 and input
   --  publish (interfaces/devices-input_controller.idl, #588, #1777).

   Keyboard_Interface_Cap : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Screen_Surface_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Input_Controller_Cap   : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The Input_Controller of the last program installed with
   --  Provides_Keyboard_Interface, for Requires_Input_Controller: ps2's
   --  for input, and input's for the screen (#1777).
   Input_Stream_Cap       : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Surface_Console_Cap    : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Cap_Set_Service_Cap    : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The console's Surface_Console interface, and the cap set server's
   --  Constructor, which the console is given once the install has
   --  finished, for the display server (#655). The console finds the
   --  display server itself, by name (#2080).
   Terminal_Cap           : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Console_Writer_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The Terminal's Writer, for init and for Requires_Console.
   Console_Lock_Cap       : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The console's Console_Lock, for init (#507).
   Network_Device_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The card's Network_Device, for Requires_Network_Device (#296).
   Have_Network_Card      : Boolean := False;
   --  Whether Network_Device_Cap has a card behind it. Every card's
   --  process publishes a Network_Device, with a MAC address of 0 when
   --  its card isn't there, so net is given the first that has an
   --  address, or else the last (#1760).
   Network_Hosts_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   Network_Status_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  net's Remote_Hosts and Status, for Requires_Network (#300).
   USB_Registry_Cap       : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  usb's USB_Registry, for Requires_USB (ADR 0070, #2012).
   Input_Sources_Cap      : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  input's Input_Sources, its second result, for
   --  Requires_Input_Sources (ADR 0070 section 7, #1779).
   Block_Devices_Cap      : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  usb-storage's Block_Devices, for Requires_Block_Devices (#1780).
   Clock_Service_Cap      : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  The clock's Clock, which each command that the install launches
   --  is given as its role Time.Clock_Service (ADR 0078, #2035).
   Random_Service_Cap     : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  random's Entropy.Random, which each command that the install
   --  launches after it is given as its role Entropy.Random_Service
   --  (ADR 0016, #1874).
   Entropy_Sink_Cap       : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  random's Entropy.Sink, which each command that the install
   --  launches after it is given as its role Entropy.Sink_Service
   --  (#1875).
   Entropy_Sources_Cap    : Rose.Capabilities.Capability :=
                              Rose.Capabilities.Null_Capability;
   --  random's Constructor of Entropy.Source objects, one for each
   --  command with Requires_Entropy (#1875).

   Invoke_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => 4096;

   List_Path     : constant String := "/rose/install/list";
   Max_Line      : constant := 200;
   Max_Name      : constant := 100;

   Line_Buffer      : String (1 .. Max_Line) := (others => ' ');
   Exec_Path_Buffer : String (1 .. 200);
   Cap_Path_Buffer  : String (1 .. 200);
   --  For_Each_Program's line, and Install_Executable's paths, here
   --  rather than on the stack, which has room for only 1 KiB a frame
   --  (projects/boot_server.gpr). Restore is single threaded, and built
   --  with No_Recursion.

   Library_Category : constant String := "library";
   Max_Library_Path : constant := 64;
   --  The category of the library's files (ADR 0050), and the longest
   --  path of one, which is the longest name that init takes.

   Package_Category  : constant String := "package";
   Package_Directory : constant String := "packages";
   Archive_Suffix    : constant String := ".zip";
   --  The category of a package's archive (ADR 0077, section 8; #2079),
   --  NAME.zip in the directory packages of /rose/install. The name has
   --  no version: the archive's manifest has it, so a new version of the
   --  package changes nothing here.

   Archive_Name_Buffer : String (1 .. Max_Name + Archive_Suffix'Length);
   --  Install_Package's file name, here rather than on the stack, as the
   --  paths below are.

   procedure Install_Package
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String);
   --  Give init the archive NAME.zip in Directory, /rose/install/packages,
   --  which it gives the packages server to install for the system's
   --  layer, and say on the console whether it was installed.

   function Is_Library_Path (Path : String) return Boolean;
   --  True if Path is names separated by '/', none of them empty or
   --  starting with '.'.

   procedure Copy_Library_File
     (Library : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Path    : String;
      Flags   : Install_Flag_Array);
   --  Give init the file at Path in Library, /rose/install/library, to
   --  copy to the same path in the library directory (ADR 0050), with
   --  Flags in the message, as for a program, of which init reads
   --  Zip_Archive (#2162).

   List_Text : System.Storage_Elements.Storage_Array (1 .. Max_List_Size);
   --  The install list (#1100), read whole before anything is installed,
   --  so that its reader is released first.

   List_Transfer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => 4096;
   --  The invocation buffer while the list is read, which each part of
   --  it arrives in, as in Restore.Boot_Sets, rather than whatever
   --  buffer Rose.Console_IO left.

   procedure Read_List
     (Install_Directory : Rose.Interfaces.Files.Directory.Client
        .Directory_Client;
      Last              : out System.Storage_Elements.Storage_Count;
      Success           : out Boolean);
   --  Read the list in Install_Directory into List_Text (1 .. Last).
   --  Success is False, and the console says why, if there is no list,
   --  or it is too big, or it can't be read.

   procedure Find_Flag
     (Word  : String;
      Flag  : out Install_Flag;
      Found : out Boolean);
   --  The flag that Word names in the list: its name in lower case.
   --  Is_Driver has none, because the category sets it.

   function Is_Space (Ch : Character) return Boolean
   is (Ch = ' '
       or else Ch = Character'Val (9)
       or else Ch = Character'Val (13));
   --  Spaces and tabs separate the fields of a line of the list, and a
   --  carriage return before a line feed is ignored.

   --  procedure Install_From_Directory
   --    (Directory_Entry : Rose.Directories.Directory_Entry_Type);
   --
   --  procedure Install_With_Caps
   --    (Cap_File_Entry : Rose.Directories.Directory_Entry_Type);

   procedure Install_Executable
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array);
   --  Install Name from Directory, which is Root_Path/Category. The
   --  path is only for messages.

   type Program_Handler is access
     procedure (Directory : Rose.Interfaces.Files.Directory.Client
       .Directory_Client;
                Root_Path : String;
                Category  : String;
                Name      : String;
                Action    : Install_Action;
                Flags     : Install_Flag_Array);

   procedure For_Each_Program
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client;
      Handle      : Program_Handler;
      Found       : out Boolean);
   --  Call Handle for each program that the install list names, in its
   --  order, with its category's directory in /rose/install. Found is
   --  False if there is no /rose/install, or no list in it that can be
   --  read.

   Exec_Client : Rose.Interfaces.Processes.Exec.Client.Exec_Client;
   Map_Client  : Rose.Interfaces.Commands.Map.Client.Map_Client;
   --  The restored exec and command registry, for Update.

   Not_Updated : Natural := 0;
   --  The programs that Update couldn't install again, which keep their
   --  installed versions.

   procedure Report_Not_Updated;
   --  Say how many programs Update couldn't install again, on restore's
   --  console and on the restored persistent console, which is the one
   --  left on the screen (#1109).

   procedure Give_Console_Commands;
   --  Give the console on a surface the registry's Commands, on the
   --  update boot, once the servers are replaced (#2080).

   procedure Update_Executable
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array);
   --  Install Name from Directory again in the restored exec, if it is a
   --  saved program, and add it to the restored registry.

   Packages_Client : Rose.Interfaces.Packages.Maintenance.Client
     .Maintenance_Client;
   --  The restored packages server's system layer, for Update_Packages.

   procedure Update_Package
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array);
   --  Offer the system's layer the archive NAME.zip in Directory,
   --  /rose/install/packages, if the line is a package's, and say on the
   --  console what the layer did with it.

   procedure Update_Packages
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client);
   --  The update boot's last step (ADR 0077, section 8; #2088): offer
   --  each package on the install media to the system's layer of the
   --  restored packages server, which by now is the new version, if it
   --  could be replaced. It installs a newer version of a major that the
   --  system has, or a new major beside it, and leaves the rest.

   procedure Open_Directory
     (Parent    : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String;
      Directory : out Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Found     : out Boolean);
   --  Directory is the directory Name in Parent. Found is False if
   --  Parent has no directory called Name.

   function Find_File
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String)
      return Natural;
   --  The index of the ordinary file Name in Directory, or 0 if there
   --  is none.

   --  The installer has no cap to delete caps, so every cap it gets
   --  stays in its cap table, which holds 4,095 (#667). Directory
   --  clients cost 8 caps each, so it opens /rose/install once, and a
   --  category's directory only when the category changes, rather than
   --  looking up each program's path with Rose.Directories.

   procedure Append
     (To   : in out String;
      Last : in out Natural;
      S    : String);

   procedure Send_Console (Console_Cap : Rose.Capabilities.Capability);
   --  Give init the persistent console's Writer interface, so
   --  that it replaces the boot console before anything else is
   --  installed.

   procedure Send_Clock
     (Admin_Cap : Rose.Capabilities.Capability;
      Sync_Cap  : Rose.Capabilities.Capability);
   --  Give init the clock's Clock_Admin, its Clock, and, if it isn't
   --  null, its Clock_Sync, the clock's third result, which init gives
   --  to ntp alone (ADR 0072, section 3; #1884).

   procedure Send_Random (Random : Rose.Capabilities.Capability);
   --  Give init random's Entropy.Random (ADR 0016; #1874) and its
   --  Entropy.Sink (#1875), and keep Random for the commands launched
   --  after it.

   procedure Send_Network (Stack_Cap : Rose.Capabilities.Capability);
   --  Give init the Remote_Hosts, Status and Local_Ports ancestors of
   --  net's Network.Stack (#297), and keep the first two for
   --  Requires_Network (#300). Init gives Local_Ports to the rights
   --  broker, for the Local_Ports_Service role (ADR 0007, section 3;
   --  #1441).

   procedure Send_Resolver (Resolver_Cap : Rose.Capabilities.Capability);
   --  Give init dns's Network.Resolver (#300).
   --  Give init the clock's Clock_Admin interface, and its Clock
   --  ancestor. Nothing is sent if there is no Clock_Admin, because a
   --  message with no caps is the restore server's last.

   procedure Send_Screen (Surface_Cap : Rose.Capabilities.Capability);
   --  Give init the screen driver's surface (#582). Nothing is sent if
   --  there is none, as for the clock.

   procedure Send_Cap_Sets (Constructor_Cap : Rose.Capabilities.Capability);

   procedure Send_Copy_Test
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client);
   --  Send init the five images of its test of exec's Update copying an
   --  installed image's matching pages (#1110), one call each, from the
   --  files copy_test, copy_test_a and copy_test_b in Directory, which
   --  the build makes from replaceable_test: copy_test, then each of the
   --  others twice. Init updates the program copy_test with each. If a
   --  file is missing, nothing is sent, and init doesn't pass the test.

   procedure Send_Forward_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive);
   --  Send init replaceable_test's image again, from Directory, for its
   --  test of exec's Update (#902). Init updates the program with it, and
   --  then launches it through the first version's Launch interface,
   --  which a retired version's launch caps do: they launch the newest
   --  version.

   procedure Send_Retire_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive);

   procedure Send_Bank_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive;
      Step       : Positive);
   --  Send init replaceable_test's image again, from Directory, for step
   --  Step, 1 or 2, of its test of exec's Update_In_Bank (#2076). Init
   --  installs it into a test bank.
   --  Send init replaceable_test's image again, from Directory, for its
   --  test of exec's Retire (#2075). Init installs it under another
   --  name, launches it, and retires it while it runs.

   --  Give init the Constructor of the userland cap set server (#825).
   --  Nothing is sent if there is none, as for the clock.


   function Call_By_Id
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id;
      Argument      : Rose.Capabilities.Capability)
      return Boolean;
   --  Call the operation Id of the interface whose cap is Interface_Cap,
   --  with the one cap Argument, as a generated client would: bind the
   --  operation's cap by its endpoint id, and call it. False if the
   --  interface has no such operation, or the call failed.

   ------------
   -- Append --
   ------------

   procedure Append
     (To   : in out String;
      Last : in out Natural;
      S    : String)
   is
   begin
      for Ch of S loop
         Last := Last + 1;
         To (Last) := Ch;
      end loop;
   end Append;

   ----------------
   -- Call_By_Id --
   ----------------

   function Call_By_Id
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id;
      Argument      : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Params    : aliased Rose.Invocation.Invocation_Record;
      Operation : constant Rose.Capabilities.Capability :=
                    Rose.System_Calls.Bound_Cap (Interface_Cap, Id);
      Failed    : Boolean;
   begin
      if Operation = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Operation);
      Rose.System_Calls.Send_Cap (Params, Argument);
      Rose.System_Calls.Invoke_Capability (Params);
      Failed := Params.Control.Flags (Rose.Invocation.Error);
      Rose.System_Calls.Delete_Cap (Operation);
      return not Failed;
   end Call_By_Id;

   -----------------------
   -- Copy_Library_File --
   -----------------------

   procedure Copy_Library_File
     (Library : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Path    : String;
      Flags   : Install_Flag_Array)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      use type Rose.Words.Word;
      Directory : Directory_Client := Library;
      Start     : Positive := Path'First;
      Found     : Boolean;
      Index     : Natural;
      Reader    : Releasable_Reader_Client;

      procedure Cannot_Find;

      -----------------
      -- Cannot_Find --
      -----------------

      procedure Cannot_Find is
      begin
         Rose.Console_IO.Put ("install: cannot find /rose/install/");
         Rose.Console_IO.Put (Library_Category);
         Rose.Console_IO.Put ("/");
         Rose.Console_IO.Put (Path);
         Rose.Console_IO.New_Line;
      end Cannot_Find;

   begin
      for I in Path'Range loop
         if Path (I) = '/' then
            declare
               Child : Directory_Client;
            begin
               Open_Directory (Directory, Path (Start .. I - 1), Child, Found);
               if not Found then
                  Cannot_Find;
                  return;
               end if;
               Directory := Child;
            end;
            Start := I + 1;
         end if;
      end loop;

      Index := Find_File (Directory, Path (Start .. Path'Last));
      if Index = 0 then
         Cannot_Find;
         return;
      end if;

      Reader :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Index));

      declare
         use System.Storage_Elements;
         Params : aliased Rose.Invocation.Invocation_Record;
         Last   : Storage_Count := 0;
      begin
         Invoke_Buffer := (others => 0);
         for Ch of Path loop
            Last := Last + 1;
            Invoke_Buffer (Last) := Character'Pos (Ch);
         end loop;

         --  As for a program, but with only the file's reader. Of the
         --  flags, only Zip_Archive is set, if it is. Init replies with no
         --  caps.

         Rose.System_Calls.Initialize_Send (Params, Init_Cap);
         Rose.System_Calls.Send_Cap
           (Params,
            Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
              (Conversions.To_Reader (Reader)));
         Rose.System_Calls.Send_Word
           (Params, Natural (Entry_Size (Directory, Index)));
         Rose.System_Calls.Send_Word
           (Params, Rose.Words.Word'(Install_Action'Pos (Copy)));
         Rose.System_Calls.Send_Word
           (Params,
            Rose.Words.Word'
              (if Flags (Zip_Archive)
               then 2 ** Install_Flag'Pos (Zip_Archive)
               else 0));
         Rose.System_Calls.Send_Buffer
           (Params, Last, Invoke_Buffer'Address, False);
         Rose.System_Calls.Invoke_Capability (Params);

         --  The line is written in one piece once the copy is done, so
         --  that nothing another process writes meanwhile lands in the
         --  middle of it (#2270).

         Rose.Console_IO.Put ("restore: copying: ");
         Rose.Console_IO.Put (Path);
         Rose.Console_IO.Put (": ");
         if Params.Control.Flags (Rose.Invocation.Error) then
            Rose.Console_IO.Put_Line ("FAIL");
         else
            Rose.Console_IO.Put_Line ("done");
         end if;
      end;

      Release (Reader);
   end Copy_Library_File;

   ---------------
   -- Find_File --
   ---------------

   function Find_File
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String)
      return Natural
   is
      use Rose.Interfaces.Files.Directory.Client;
      use type Rose.Interfaces.Files.Directory.File_Kind;
      Index : constant Natural := Find_Entry (Directory, Name);
   begin
      if Index /= 0
        and then Entry_File_Kind (Directory, Index)
        = Rose.Interfaces.Files.Directory.Ordinary_File
      then
         return Index;
      else
         return 0;
      end if;
   end Find_File;

   ---------------
   -- Find_Flag --
   ---------------

   procedure Find_Flag
     (Word  : String;
      Flag  : out Install_Flag;
      Found : out Boolean)
   is
      Matches : Boolean;
   begin
      Flag := Install_Flag'First;
      Found := False;

      --  A case, so that a new flag can't be left without a name.

      for Candidate in Install_Flag loop
         case Candidate is
            when Provides_Keyboard_Interface =>
               Matches := Word = "provides_keyboard_interface";
            when Requires_Keyboard_Interface =>
               Matches := Word = "requires_keyboard_interface";
            when Provides_Input_Stream =>
               Matches := Word = "provides_input_stream";
            when Requires_Input_Stream =>
               Matches := Word = "requires_input_stream";
            when Provides_Console =>
               Matches := Word = "provides_console";
            when Is_Driver =>
               Matches := False;
            when Provides_Clock =>
               Matches := Word = "provides_clock";
            when Requires_Framebuffer =>
               Matches := Word = "requires_framebuffer";
            when Provides_Screen =>
               Matches := Word = "provides_screen";
            when Requires_No_Framebuffer =>
               Matches := Word = "requires_no_framebuffer";
            when Requires_Screen =>
               Matches := Word = "requires_screen";
            when Provides_Cap_Sets =>
               Matches := Word = "provides_cap_sets";
            when Requires_Console =>
               Matches := Word = "requires_console";
            when Test_Only =>
               Matches := Word = "test_only";
            when Requires_Input_Controller =>
               Matches := Word = "requires_input_controller";
            when Provides_Surface_Console =>
               Matches := Word = "provides_surface_console";
            when Provides_Network_Device =>
               Matches := Word = "provides_network_device";
            when Requires_Network_Device =>
               Matches := Word = "requires_network_device";
            when Provides_Network =>
               Matches := Word = "provides_network";
            when Requires_Network =>
               Matches := Word = "requires_network";
            when Provides_Resolver =>
               Matches := Word = "provides_resolver";
            when Is_Command =>
               Matches := Word = "is_command";
            when Display_Only =>
               Matches := Word = "display_only";
            when Provides_USB =>
               Matches := Word = "provides_usb";
            when Requires_USB =>
               Matches := Word = "requires_usb";
            when Provides_Input_Sources =>
               Matches := Word = "provides_input_sources";
            when Requires_Input_Sources =>
               Matches := Word = "requires_input_sources";
            when Provides_Block_Devices =>
               Matches := Word = "provides_block_devices";
            when Requires_Block_Devices =>
               Matches := Word = "requires_block_devices";
            when Provides_Random =>
               Matches := Word = "provides_random";
            when Zip_Archive =>
               Matches := Word = "zip_archive";
            when Requires_Entropy =>
               Matches := Word = "requires_entropy";
         end case;

         if Matches then
            Flag := Candidate;
            Found := True;
            return;
         end if;
      end loop;
   end Find_Flag;

   ----------------------
   -- For_Each_Program --
   ----------------------

   procedure For_Each_Program
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client;
      Handle      : Program_Handler;
      Found       : out Boolean)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use type System.Storage_Elements.Storage_Offset;
      Install_Path       : constant String := "/rose/install";
      Install_Directory  : Directory_Client;
      Category_Directory : Directory_Client;
      Category_Name      : String (1 .. 32);
      Category_Last      : Natural := 0;
      Have_Category      : Boolean := False;
      List_Last          : System.Storage_Elements.Storage_Count;

      procedure Process_Executable
        (Name     : String;
         Category : String;
         Action   : Install_Action;
         Flags    : Install_Flag_Array);

      procedure Process_Line
        (Line        : String;
         Line_Number : Positive);
      --  Install the program that Line of the list names, unless it is
      --  blank or only a comment, or refuse it.

      procedure Refuse
        (Line_Number : Positive;
         Reason      : String;
         Detail      : String := "");
      --  Say that line Line_Number of the list is refused, and why:
      --  Reason, then Detail, which is the field at fault, if any. They
      --  are separate so that nothing is concatenated, which would make
      --  the stack unbounded.

      ------------------------
      -- Process_Executable --
      ------------------------

      procedure Process_Executable
        (Name     : String;
         Category : String;
         Action   : Install_Action;
         Flags    : Install_Flag_Array)
      is
         Install_Flags : Install_Flag_Array := Flags;
         Is_Package    : constant Boolean := Category = Package_Category;
         --  A package's archive is in packages, and the others are in
         --  the directory their category names.
      begin
         Install_Flags (Is_Driver) := Category = "drivers";

         if not Have_Category
           or else Category_Name (1 .. Category_Last) /= Category
         then
            if Is_Package then
               Open_Directory
                 (Install_Directory, Package_Directory, Category_Directory,
                  Have_Category);
            else
               Open_Directory
                 (Install_Directory, Category, Category_Directory,
                  Have_Category);
            end if;

            if not Have_Category then
               Rose.Console_IO.Put ("install: cannot find directory ");
               Rose.Console_IO.Put (Install_Path);
               Rose.Console_IO.Put ("/");
               if Is_Package then
                  Rose.Console_IO.Put (Package_Directory);
               else
                  Rose.Console_IO.Put (Category);
               end if;
               Rose.Console_IO.New_Line;
               return;
            end if;

            --  A name too long to remember is opened every time.

            if Category'Length <= Category_Name'Length then
               Category_Last := Category'Length;
               Category_Name (1 .. Category_Last) := Category;
            else
               Have_Category := False;
            end if;
         end if;

         Handle
           (Directory => Category_Directory,
            Root_Path => Install_Path,
            Category  => Category,
            Name      => Name,
            Action    => Action,
            Flags     => Install_Flags);
      end Process_Executable;

      ------------------
      -- Process_Line --
      ------------------

      procedure Process_Line
        (Line        : String;
         Line_Number : Positive)
      is
         type Field is
            record
               First : Positive;
               Last  : Natural;
            end record;

         Max_Fields : constant := 3 + Install_Flag_Array'Length;

         Fields : array (1 .. Max_Fields) of Field;
         Count  : Natural := 0;
         Stop   : Natural := Line'Last;
         Next   : Positive := Line'First;
         Action : Install_Action;
         Flags  : Install_Flag_Array := (others => False);
      begin
         for I in Line'Range loop
            if Line (I) = '#' then
               Stop := I - 1;
               exit;
            end if;
         end loop;

         while Next <= Stop loop
            if Is_Space (Line (Next)) then
               Next := Next + 1;
            else
               if Count = Max_Fields then
                  Refuse (Line_Number, "too many fields");
                  return;
               end if;
               Count := Count + 1;
               Fields (Count).First := Next;
               while Next <= Stop and then not Is_Space (Line (Next)) loop
                  Next := Next + 1;
               end loop;
               Fields (Count).Last := Next - 1;
            end if;
         end loop;

         if Count = 0 then
            return;
         elsif Count < 3 then
            Refuse (Line_Number,
                    "a line needs a name, a category and an action");
            return;
         end if;

         declare
            Name     : String renames
                         Line (Fields (1).First .. Fields (1).Last);
            Category : String renames
                         Line (Fields (2).First .. Fields (2).Last);
            Act      : String renames
                         Line (Fields (3).First .. Fields (3).Last);
         begin
            if Name'Length > Max_Name then
               Refuse (Line_Number, "the name is too long");
               return;
            elsif Name (Name'First) = '.' then
               Refuse (Line_Number, "a name can't start with .");
               return;
            end if;

            if Category = Library_Category then
               if Name'Length > Max_Library_Path then
                  Refuse (Line_Number, "the path is too long");
                  return;
               elsif not Is_Library_Path (Name) then
                  Refuse (Line_Number,
                          "a path's parts can't be empty or start with .");
                  return;
               end if;
            else
               for Ch of Name loop
                  if Ch = '/' then
                     Refuse (Line_Number, "a name can't have / in it");
                     return;
                  end if;
               end loop;
            end if;

            if Category /= "bin"
              and then Category /= "drivers"
              and then Category /= Library_Category
              and then Category /= Package_Category
            then
               Refuse (Line_Number, "unknown category", Category);
               return;
            end if;

            if Act = "launch" then
               Action := Launch;
            elsif Act = "save" then
               Action := Save;
            elsif Act = "copy" then
               Action := Copy;
            elsif Act = "install" then
               Action := Install;
            else
               Refuse (Line_Number, "unknown action", Act);
               return;
            end if;

            if (Action = Install) /= (Category = Package_Category) then
               Refuse (Line_Number,
                       "a package's action is install, and nothing "
                       & "else is installed so");
               return;
            elsif Action = Install then
               for I in 4 .. Count loop
                  declare
                     Flag : String renames
                              Line (Fields (I).First .. Fields (I).Last);
                  begin
                     if Flag /= "test_only"
                       and then Flag /= "display_only"
                     then
                        Refuse (Line_Number,
                                "a package's only flags are test_only "
                                & "and display_only");
                        return;
                     end if;
                  end;
               end loop;
            end if;

            if (Action = Copy) /= (Category = Library_Category) then
               Refuse (Line_Number,
                       "a library file's action is copy, and nothing "
                       & "else is copied");
               return;
            elsif Action = Copy then
               for I in 4 .. Count loop
                  declare
                     Flag : String renames
                              Line (Fields (I).First .. Fields (I).Last);
                  begin
                     if Flag /= "test_only"
                       and then Flag /= "display_only"
                       and then Flag /= "zip_archive"
                     then
                        Refuse (Line_Number,
                                "a library file's only flags are "
                                & "test_only, display_only and "
                                & "zip_archive");
                        return;
                     end if;
                  end;
               end loop;
            end if;

            for I in 4 .. Count loop
               declare
                  Word  : String renames
                            Line (Fields (I).First .. Fields (I).Last);
                  Flag  : Install_Flag;
                  Known : Boolean;
               begin
                  Find_Flag (Word, Flag, Known);
                  if not Known then
                     Refuse (Line_Number, "unknown flag", Word);
                     return;
                  end if;
                  Flags (Flag) := True;
               end;
            end loop;

            if Flags (Zip_Archive) and then Action /= Copy then
               Refuse (Line_Number, "only a library file is a zip_archive");
               return;
            end if;

            Process_Executable (Name, Category, Action, Flags);
         end;
      end Process_Line;

      ------------
      -- Refuse --
      ------------

      procedure Refuse
        (Line_Number : Positive;
         Reason      : String;
         Detail      : String := "")
      is
      begin
         Rose.Console_IO.Put ("install: ");
         Rose.Console_IO.Put (List_Path);
         Rose.Console_IO.Put (" line ");
         Rose.Console_IO.Put (Num => Line_Number);
         Rose.Console_IO.Put (": ");
         Rose.Console_IO.Put (Reason);
         if Detail /= "" then
            Rose.Console_IO.Put (" ");
            Rose.Console_IO.Put (Detail);
         end if;
         Rose.Console_IO.Put_Line (": refused");
      end Refuse;

   begin

      declare
         Rose_Directory : Directory_Client;
      begin
         Open_Directory
           (Rose.Interfaces.Files.File_System.Client
             .Root_Directory (File_System),
            "rose", Rose_Directory, Found);
         if Found then
            Open_Directory
              (Rose_Directory, "install", Install_Directory, Found);
         end if;
      end;

      if not Found then
         Rose.Console_IO.Put_Line
           ("install: cannot find directory /rose/install");
         return;
      end if;

      Read_List (Install_Directory, List_Last, Found);
      if not Found then
         return;
      end if;

      declare
         Line        : String renames Line_Buffer;
         Line_Length : Natural := 0;
         Too_Long    : Boolean := False;
         Line_Number : Natural := 0;
      begin

         --  One past the end of the list ends a last line that has no
         --  line feed.

         for Index in 1 .. List_Last + 1 loop
            declare
               Ch : constant Character :=
                      (if Index > List_Last
                       then Character'Val (10)
                       else Character'Val (List_Text (Index)));
            begin
               if Ch = Character'Val (10) then
                  Line_Number := Line_Number + 1;
                  if Too_Long then
                     Refuse (Line_Number, "the line is too long");
                  else
                     Process_Line (Line (1 .. Line_Length), Line_Number);
                  end if;
                  Line_Length := 0;
                  Too_Long := False;
               elsif Line_Length = Line'Last then
                  Too_Long := True;
               else
                  Line_Length := Line_Length + 1;
                  Line (Line_Length) := Ch;
               end if;
            end;
         end loop;
      end;
   end For_Each_Program;

   -------------------
   -- Get_Interface --
   -------------------

   procedure Get_Interface
     (Cap            : Rose.Capabilities.Capability;
      Interface_Caps : out Array_Of_Capabilities)
   is
      use Rose.Invocation;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Params.Cap := Cap;
      Params.Control.Flags := (Send             => True,
                               Block            => True,
                               Recv_Caps        => True,
                               Create_Reply_Cap => True,
                               others           => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Control.Last_Recv_Cap :=
        Capability_Index (Interface_Caps'Length - 1);

      Rose.System_Calls.Invoke_Capability (Params);

      Interface_Caps := (others => 0);

      if not (Params.Control.Flags (Error)
              or else not Params.Control.Flags (Send_Caps))
      then
         declare
            Last : Natural := Interface_Caps'First - 1;
         begin
            for Index in 0 .. Params.Control.Last_Sent_Cap loop
               Last := Last + 1;
               exit when Last > Interface_Caps'Length;
               Interface_Caps (Last) := Params.Caps (Index);
            end loop;
         end;
      end if;
   end Get_Interface;

   ---------------------------------------
   -- Get_Public_Interface_From_Process --
   ---------------------------------------

   function Get_Public_Interface_From_Process
     (Process_Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use Rose.Capabilities;
      Caps          : Array_Of_Capabilities (1 .. 1);
      Public_Cap    : Rose.Capabilities.Capability;
      Interface_Cap : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   begin
      --  The Published_Interface cap of the Process_Control interface
      --  that elf's launch returns (#99).

      Public_Cap :=
        Rose.System_Calls.Bound_Cap
          (Process_Cap,
           Rose.Interfaces.Processes.Process_Control
             .Published_Interface_Endpoint);

      if Public_Cap /= Null_Capability then
         Get_Interface (Public_Cap, Caps);
         Interface_Cap := Caps (1);
      end if;

      return Interface_Cap;
   end Get_Public_Interface_From_Process;

   ---------------------------
   -- Give_Console_Commands --
   ---------------------------

   procedure Give_Console_Commands is
      use Rose.Capabilities;
      Session_Console_Interface : constant := 16#7EC4_0737_ABC1_69F9#;
      --  Screens.Session_Console's interface endpoint, as
      --  interfaces/endpoint-ids.txt pins it. The kernel target has no
      --  package for it (Set_Commands_Endpoint), and the console's
      --  Surface_Console endpoint serves only that interface's own
      --  operations.

      Console_Cap : constant Capability :=
                      Restore.Checkpoints.Find_Server
                        (Session_Console_Interface);
   begin
      --  The console on a surface finds the display server by name in
      --  the registry (#2080). One installed before that has only the
      --  Launch cap that its install gave it, so it is given the
      --  registry's Commands here, once it has been replaced by this
      --  version. A system with the VGA console has none to give.

      if Console_Cap = Null_Capability then
         return;
      end if;

      declare
         Commands : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client :=
                      Rose.Interfaces.Commands.Map.Client.Get_Commands
                        (Map_Client);
      begin
         if not Call_By_Id
           (Console_Cap, Set_Commands_Endpoint,
            Rose.Interfaces.Commands.Lookup.Client.Get_Interface_Cap
              (Commands))
         then
            Rose.Console_IO.Put_Line
              ("restore: the console keeps the display server it was "
               & "installed with");
         end if;
         Rose.Interfaces.Commands.Lookup.Client.Close (Commands);
      end;
   end Give_Console_Commands;

   ----------------------
   -- Has_Network_Card --
   ----------------------

   function Has_Network_Card
     (Device_Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Interfaces.Devices.Network_Device.Client;
      use type Rose.Capabilities.Capability;
      use type Rose.Words.Word_64;
      Device  : Network_Device_Client;
      Address : Rose.Words.Word_64;
   begin
      if Device_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Open (Device, Device_Cap);
      if Has_Error then
         return False;
      end if;

      Address := Mac_Address (Device);

      declare
         Found : constant Boolean := not Has_Error and then Address /= 0;
      begin

         --  Close would delete Device_Cap too, which net is given, so
         --  only the caps of the methods that Open fetched are deleted.

         Rose.System_Calls.Delete_Cap (Get_Mac_Address_Cap (Device));
         Rose.System_Calls.Delete_Cap (Get_Link_Up_Cap (Device));
         Rose.System_Calls.Delete_Cap (Get_Notify_Cap (Device));
         Rose.System_Calls.Delete_Cap (Get_Send_Frame_Cap (Device));
         Rose.System_Calls.Delete_Cap (Get_Receive_Frame_Cap (Device));
         return Found;
      end;
   end Has_Network_Card;

   -------------
   -- Install --
   -------------

   procedure Install
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client)
   is
      use type Rose.Capabilities.Capability;
      Found : Boolean;
   begin
      For_Each_Program
        (File_System, Install_Executable'Access, Found);
      if not Found then
         return;
      end if;

      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         --  The console's lock, which init gives the lock process (#507),
         --  or null, comes first. Init has no use for the keyboard, whose
         --  place it took: a message has room for four caps.

         Rose.System_Calls.Initialize_Send (Params, Init_Cap);
         Rose.System_Calls.Send_Cap (Params, Console_Lock_Cap);
         Rose.System_Calls.Send_Cap (Params, Input_Stream_Cap);
         Rose.System_Calls.Send_Cap (Params, Terminal_Cap);

         --  The console on a surface, whose published interface is its
         --  Session_Console: init gives it to the supervisor, which gives
         --  it each session's caps, for the windows it opens (#586). Null
         --  for the VGA console.

         Rose.System_Calls.Send_Cap (Params, Surface_Console_Cap);
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(99));

         Rose.System_Calls.Invoke_Capability (Params);
      end;

      --  The console on a surface launches the display server when
      --  Ctrl+Alt+D is typed (#655), which it finds by name in the
      --  registry that init gives it (#2080). The cap set server, which
      --  the display server needs, is installed after the console. The
      --  VGA console has no surface, and isn't told.

      if Surface_Console_Cap /= Rose.Capabilities.Null_Capability
        and then Cap_Set_Service_Cap /= Rose.Capabilities.Null_Capability
      then
         if not Call_By_Id
           (Surface_Console_Cap, Set_Cap_Set_Service_Endpoint,
            Cap_Set_Service_Cap)
         then
            Rose.Console_IO.Put_Line
              ("restore: the console can't launch the display server");
         end if;
      end if;

   end Install;

   ------------------------
   -- Install_Executable --
   ------------------------

   procedure Install_Executable
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      Caps_Reader    : Releasable_Reader_Client;
      Binary_Reader  : Releasable_Reader_Client;
      --  Released once exec has read them, which frees their slots in
      --  isofs (ADR 0009). Restore has no cap to delete caps, so they
      --  are not closed.
      Exec_Path      : String renames Exec_Path_Buffer;
      Exec_Path_Last : Natural := 0;
      Cap_Path       : String renames Cap_Path_Buffer;
      Cap_Path_Last  : Natural := 0;
      Exec_Index     : Natural;
      Caps_Index     : Natural;
      use type Rose.Words.Word;
      Flag_Word      : Rose.Words.Word := 0;
   begin
      --  A library file for the tests is copied only by a test install,
      --  as a program for the tests is installed (#1217).

      if Action = Copy then
         if not Skip_Test_Program (Name, Flags) then
            Copy_Library_File (Directory, Name, Flags);
         end if;
         return;
      end if;

      --  A package's archive, which init gives the packages server
      --  (#2079). The list has it after the base commands. test_only and
      --  display_only leave it out as they leave out a program (#2331).

      if Action = Install then
         if not Skip_Test_Program (Name, Flags) then
            Install_Package (Directory, Name);
         end if;
         return;
      end if;

      if Skip_Test_Program (Name, Flags) then
         return;
      end if;

      --  The bit of each flag is 2 ** its position, in a word of 32 bits,
      --  which holds 32 flags; a Natural held only 31 (#2162, #1875).

      for Flag in Install_Flag loop
         if Flags (Flag) then
            Flag_Word := Flag_Word + 2 ** Install_Flag'Pos (Flag);
         end if;
      end loop;

      Append (Exec_Path, Exec_Path_Last, Root_Path);
      Append (Exec_Path, Exec_Path_Last, "/");
      if Category /= "" then
         Append (Exec_Path, Exec_Path_Last, Category);
         Append (Exec_Path, Exec_Path_Last, "/");
      end if;
      Append (Exec_Path, Exec_Path_Last, Name);
      Cap_Path := Exec_Path;
      Cap_Path_Last := Exec_Path_Last;
      Append (Cap_Path, Cap_Path_Last, ".caps");

      Exec_Index := Find_File (Directory, Name);

      if Exec_Index = 0 then
         Rose.Console_IO.Put ("install: cannot find ");
         Rose.Console_IO.Put (Exec_Path (1 .. Exec_Path_Last));
         Rose.Console_IO.New_Line;
         return;
      end if;

      Caps_Index :=
        Find_File
          (Directory,
           Cap_Path (Cap_Path_Last - Name'Length - 4 .. Cap_Path_Last));

      --  A program with no caps file asks for no caps (#2117), and init
      --  is sent a null in the place of its reader.

      if Caps_Index /= 0 then
         Caps_Reader :=
           Rose.Interfaces.Files.File.Client.Open_Reader
             (Get_Ordinary_File (Directory, Caps_Index));
      end if;

      Binary_Reader :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Exec_Index));

      declare
         use System.Storage_Elements;
         Params : aliased Rose.Invocation.Invocation_Record;
         Last   : Storage_Count := 0;
      begin

         Invoke_Buffer := (others => 0);
         for Ch of Name loop
            Last := Last + 1;
            Invoke_Buffer (Last) := Character'Pos (Ch);
         end loop;

         Rose.System_Calls.Initialize_Send (Params, Init_Cap);
         Rose.System_Calls.Send_Cap
           (Params,
            (if Caps_Index = 0
             then Rose.Capabilities.Null_Capability
             else Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
               (Conversions.To_Reader (Caps_Reader))));
         Rose.System_Calls.Send_Cap
           (Params,
            Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
              (Conversions.To_Reader (Binary_Reader)));
         Rose.System_Calls.Send_Word
           (Params,
            Natural (Entry_Size (Directory, Exec_Index)));
         Rose.System_Calls.Send_Word
           (Params, Rose.Words.Word'(Install_Action'Pos (Action)));
         Rose.System_Calls.Send_Word
           (Params, Flag_Word);

         Rose.System_Calls.Send_Buffer
           (Params, Last, Invoke_Buffer'Address, False);

         if Flags (Requires_Keyboard_Interface) then
            Rose.System_Calls.Send_Cap (Params, Keyboard_Interface_Cap);
         elsif Flags (Requires_Input_Controller) then
            Rose.System_Calls.Send_Cap (Params, Input_Controller_Cap);
         elsif Flags (Requires_Screen) then
            Rose.System_Calls.Send_Cap (Params, Screen_Surface_Cap);
         elsif Flags (Requires_Network_Device) then

            --  net: the card, and the console for its test (#296). With
            --  the two streams, that is the four caps a message holds.

            Rose.System_Calls.Send_Cap (Params, Network_Device_Cap);
            Rose.System_Calls.Send_Cap (Params, Console_Writer_Cap);
         elsif Flags (Requires_Network) then

            --  dns: net's Remote_Hosts, the hosts it may return, and its
            --  Status, which gives the name servers (#300).

            Rose.System_Calls.Send_Cap (Params, Network_Hosts_Cap);
            Rose.System_Calls.Send_Cap (Params, Network_Status_Cap);
         elsif Flags (Requires_USB) then

            --  A USB controller or class process: the console, in the slot
            --  that Requires_Console gives it, then usb's registry (ADR
            --  0070, section 1, #2012).

            Rose.System_Calls.Send_Cap (Params, Console_Writer_Cap);
            Rose.System_Calls.Send_Cap (Params, USB_Registry_Cap);
         elsif Flags (Requires_Block_Devices) then

            --  A user of the USB sticks' block arrays: the console, then
            --  usb-storage's Block_Devices (#1780).

            Rose.System_Calls.Send_Cap (Params, Console_Writer_Cap);
            Rose.System_Calls.Send_Cap (Params, Block_Devices_Cap);
         elsif Flags (Requires_Console) then
            Rose.System_Calls.Send_Cap (Params, Console_Writer_Cap);
         end if;

         --  Init replies with the Launch cap and the Launch interface for a
         --  launch (#1094), and with the command map's Add cap and the
         --  Launch interface for a save (#895).

         Rose.System_Calls.Receive_Caps (Params, 2);
         Rose.System_Calls.Invoke_Capability (Params);

         --  The line is written in one piece once init has replied, so
         --  that nothing the program or another process writes meanwhile
         --  lands in the middle of it (#2270). The serial shows the
         --  process that the kernel creates for a program that hangs.

         Rose.Console_IO.Put ("restore: installing: ");
         Rose.Console_IO.Put (Name);
         Rose.Console_IO.Put (": ");
         if Params.Control.Flags (Rose.Invocation.Error) then
            Rose.Console_IO.Put_Line ("FAIL");
         elsif Flags (Requires_Framebuffer)
           and then not Params.Control.Flags (Rose.Invocation.Send_Caps)
         then
            Rose.Console_IO.Put_Line ("skipped: no framebuffer");
         elsif Flags (Requires_No_Framebuffer)
           and then not Params.Control.Flags (Rose.Invocation.Send_Caps)
         then
            Rose.Console_IO.Put_Line ("skipped: framebuffer");
         else
            Rose.Console_IO.Put_Line ("done");
            if Params.Control.Flags (Rose.Invocation.Send_Caps) then
               declare
                  Reply          : aliased Rose.Invocation.Invocation_Record;
                  Command_Result : Rose.Capabilities.Capability :=
                                     Rose.Capabilities.Null_Capability;
                  Second_Result  : Rose.Capabilities.Capability :=
                                     Rose.Capabilities.Null_Capability;
                  Third_Result   : Rose.Capabilities.Capability :=
                                     Rose.Capabilities.Null_Capability;
                  --  A command's second result: input's Input_Sources

                  function Public return Rose.Capabilities.Capability
                  is (if Flags (Is_Command)
                      then Command_Result
                      else Get_Public_Interface_From_Process
                        (Rose.Invocation.Sent_Cap (Reply, 0)));
                  --  The launched program's interface: a command's first
                  --  result, or what another program publishes.

               begin
                  case Action is
                     when Launch =>
                        --  Launch takes the bank to launch against; a
                        --  null bank is exec's own. It used to send the
                        --  name instead, and no bank, which exec read as
                        --  null only because the slot held 0 (#892). A
                        --  command is launched with Launch_Command, and
                        --  its first result is its interface (#1094).

                        if Flags (Is_Command) then
                           Launch_Command_Program
                             (Launch_Cap => Params.Caps (1),
                              Name       => Name,
                              Flags      => Flags,
                              First      => Command_Result,
                              Second     => Second_Result,
                              Third      => Third_Result);
                        else
                           Rose.System_Calls.Initialize_Send
                             (Reply, Params.Caps (0));
                           Rose.System_Calls.Send_Cap
                             (Reply, Rose.Capabilities.Null_Capability);
                           Rose.System_Calls.Receive_Caps (Reply, 1);
                           Rose.System_Calls.Invoke_Capability (Reply);
                        end if;

                        if Flags (Provides_Keyboard_Interface) then

                           --  ps2, and then input, publish
                           --  Input_Controller, whose ancestors are the
                           --  keyboard and the mouse (#588, #1777).

                           Input_Controller_Cap := Public;
                           Keyboard_Interface_Cap :=
                             Get_Ancestor_Interface
                               (Input_Controller_Cap, Event_Source_Ancestor);
                        end if;

                        if Flags (Provides_Network_Device)
                          and then not Have_Network_Card
                        then
                           Network_Device_Cap := Public;
                           Have_Network_Card :=
                             Has_Network_Card (Network_Device_Cap);
                        end if;

                        if Flags (Provides_USB) then
                           USB_Registry_Cap := Public;
                        end if;

                        if Flags (Provides_Block_Devices) then
                           Block_Devices_Cap := Public;
                        end if;

                        --  input's Input_Sources is its second result,
                        --  after its Input_Controller (#1779).

                        if Flags (Provides_Input_Sources) then
                           Input_Sources_Cap := Second_Result;
                        end if;

                        if Flags (Provides_Network) then
                           Send_Network (Public);
                        end if;

                        if Flags (Provides_Resolver) then
                           Send_Resolver (Public);
                        end if;

                        if Flags (Provides_Clock) then
                           Send_Clock (Public, Third_Result);
                        end if;

                        --  random's first result is its
                        --  Entropy.Random; its second and third, its
                        --  Entropy.Sink and Constructor of sources, are
                        --  for the feeds (#1875).

                        if Flags (Provides_Random) then
                           Entropy_Sink_Cap := Second_Result;
                           Entropy_Sources_Cap := Third_Result;
                           Send_Random (Public);
                        end if;

                        if Flags (Provides_Cap_Sets) then
                           Cap_Set_Service_Cap := Public;
                           Send_Cap_Sets (Cap_Set_Service_Cap);
                        end if;

                        if Flags (Provides_Screen) then
                           Screen_Surface_Cap := Public;
                           Send_Screen (Screen_Surface_Cap);
                        end if;

                        if Flags (Provides_Console) then

                           --  The console is a Terminal (#454). Init gets
                           --  its Writer as the console, its
                           --  Reader as standard input, and the
                           --  Terminal itself.

                           Terminal_Cap := Public;

                           --  The console publishes Lockable_Terminal, or
                           --  on a surface Session_Console, and its
                           --  Terminal is an ancestor (#655). Its lock is
                           --  taken for init, which gives it to the lock
                           --  process (#507).

                           declare
                              Lockable_Cap : Rose.Capabilities.Capability
                                := Terminal_Cap;
                           begin
                              if Flags (Provides_Surface_Console) then
                                 Surface_Console_Cap := Terminal_Cap;
                                 Lockable_Cap :=
                                   Get_Ancestor_Interface
                                     (Surface_Console_Cap,
                                      Lockable_Terminal_Ancestor);
                              end if;

                              Terminal_Cap :=
                                Get_Ancestor_Interface
                                  (Lockable_Cap, Terminal_Ancestor);
                              Console_Lock_Cap :=
                                Take_Console_Lock (Lockable_Cap);
                           end;
                           Console_Writer_Cap :=
                             Get_Ancestor_Interface
                               (Terminal_Cap, Writer_Ancestor);
                           Send_Console (Console_Writer_Cap);
                           if Flags (Provides_Input_Stream) then
                              Input_Stream_Cap :=
                                Get_Ancestor_Interface
                                  (Terminal_Cap, Reader_Ancestor);
                           end if;

                        elsif Flags (Provides_Input_Stream) then
                           Input_Stream_Cap := Public;
                        end if;

                     when Save =>
                        Rose.System_Calls.Initialize_Send
                          (Reply, Params.Caps (0));
                        Rose.System_Calls.Send_Text (Reply, Name);
                        Rose.System_Calls.Send_Cap (Reply, Params.Caps (1));
                        Rose.System_Calls.Invoke_Capability (Reply);

                        if Name = "replaceable_test" then
                           Send_Forward_Test (Directory, Exec_Index);
                           Send_Copy_Test (Directory);
                           Send_Retire_Test (Directory, Exec_Index);
                           Send_Bank_Test (Directory, Exec_Index, 1);
                           Send_Bank_Test (Directory, Exec_Index, 2);
                        end if;

                     when Copy | Install =>

                        --  Copy_Library_File sends a library file, and
                        --  Install_Package a package's archive, and this
                        --  isn't called for either.

                        null;
                  end case;
               end;
            end if;
         end if;
      end;

      if Caps_Index /= 0 then
         Release (Caps_Reader);
      end if;
      Release (Binary_Reader);
   end Install_Executable;

   ---------------------
   -- Install_Package --
   ---------------------

   procedure Install_Package
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String)
   is
      use Rose.Interfaces.Files.Directory.Client;
      Archive_Name : String renames Archive_Name_Buffer;
      Archive_Last : Natural := 0;
      Index        : Natural;
   begin
      Append (Archive_Name, Archive_Last, Name);
      Append (Archive_Name, Archive_Last, Archive_Suffix);

      --  The line is written once init has replied, since init writes
      --  its own line while the packages server installs the package.

      Index := Find_File (Directory, Archive_Name (1 .. Archive_Last));
      if Index = 0 then
         Rose.Console_IO.Put ("restore: installing package: ");
         Rose.Console_IO.Put (Name);
         Rose.Console_IO.Put (": cannot find /rose/install/");
         Rose.Console_IO.Put (Package_Directory);
         Rose.Console_IO.Put ("/");
         Rose.Console_IO.Put_Line (Archive_Name (1 .. Archive_Last));
         return;
      end if;

      declare
         use System.Storage_Elements;
         Archive : constant Rose.Interfaces.Files.File.Client.File_Client :=
                     Get_Ordinary_File (Directory, Index);
         Params  : aliased Rose.Invocation.Invocation_Record;
         Last    : Storage_Count := 0;
      begin
         Invoke_Buffer := (others => 0);
         for Ch of Name loop
            Last := Last + 1;
            Invoke_Buffer (Last) := Character'Pos (Ch);
         end loop;

         --  As for a library file, but with the archive's File
         --  interface, which the packages server reads it through
         --  while init waits for it. The size isn't needed, and there
         --  are no flags. Init replies with no caps.

         Rose.System_Calls.Initialize_Send (Params, Init_Cap);
         Rose.System_Calls.Send_Cap
           (Params,
            Rose.Interfaces.Files.File.Client.Get_Interface_Cap (Archive));
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
         Rose.System_Calls.Send_Word
           (Params, Rose.Words.Word'(Install_Action'Pos (Install)));
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
         Rose.System_Calls.Send_Buffer
           (Params, Last, Invoke_Buffer'Address, False);
         Rose.System_Calls.Invoke_Capability (Params);

         Rose.Console_IO.Put ("restore: installing package: ");
         Rose.Console_IO.Put (Name);
         if Params.Control.Flags (Rose.Invocation.Error) then
            Rose.Console_IO.Put_Line (": FAIL");
         else
            Rose.Console_IO.Put_Line (": done");
         end if;
      end;
   end Install_Package;

   ---------------------
   -- Is_Library_Path --
   ---------------------

   function Is_Library_Path (Path : String) return Boolean is
      Start : Positive := Path'First;
   begin
      for I in Path'Range loop
         if Path (I) = '/' then
            if I = Start or else Path (Start) = '.' then
               return False;
            end if;
            Start := I + 1;
         end if;
      end loop;

      return Start <= Path'Last and then Path (Start) /= '.';
   end Is_Library_Path;

   ----------------------------
   -- Launch_Command_Program --
   ----------------------------

   procedure Launch_Command_Program
     (Launch_Cap : Rose.Capabilities.Capability;
      Name       : String;
      Flags      : Install_Flag_Array;
      First      : out Rose.Capabilities.Capability;
      Second     : out Rose.Capabilities.Capability;
      Third      : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Words.Word;
      Completed : constant Rose.Words.Word := 0;
      Launcher  : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint  : Rose.Capabilities.Capability;
      Params    : aliased Rose.Invocation.Invocation_Record;
      Roles     : Rose.Capabilities.Capability_Array (1 .. 6) :=
                    (others => Rose.Capabilities.Null_Capability);
      Count     : Natural := 0;

      procedure Add_Role
        (Role : String;
         Cap  : Rose.Capabilities.Capability);
      --  Send Cap as the command's role Role, if it isn't null.

      function New_Source return Rose.Capabilities.Capability;
      --  A new Entropy.Source from random, or null if there is no
      --  random, or it makes no more.

      --------------
      -- Add_Role --
      --------------

      procedure Add_Role
        (Role : String;
         Cap  : Rose.Capabilities.Capability)
      is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Count := Count + 1;
            Roles (Count) := Cap;
            Rose.Launch_Calls.Add_Name
              (Rose.Launch_Manifests.Cap_Entry, Role);
         end if;
      end Add_Role;

      ----------------
      -- New_Source --
      ----------------

      function New_Source return Rose.Capabilities.Capability is
         Sources : Rose.Interfaces.Caps.Constructor.Client
           .Constructor_Client;
      begin
         if Entropy_Sources_Cap = Rose.Capabilities.Null_Capability then
            return Rose.Capabilities.Null_Capability;
         end if;
         Rose.Interfaces.Caps.Constructor.Client.Open
           (Sources, Entropy_Sources_Cap);
         return Rose.Interfaces.Caps.Constructor.Client.Create (Sources);
      end New_Source;

   begin
      First := Rose.Capabilities.Null_Capability;
      Second := Rose.Capabilities.Null_Capability;
      Third := Rose.Capabilities.Null_Capability;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);

      if Endpoint = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put ("restore: cannot launch ");
         Rose.Console_IO.Put_Line (Name);
         return;
      end if;

      --  The cap set server is installed before any launched command, so
      --  that a replaceable one can hand its caps over (#1094). usb-hid's
      --  role Devices.Input_Sources_Service is input's, which a message of
      --  install caps has no room for, after its console and usb's
      --  registry (#1779).

      --  A command takes the roles it declares, and the rest are
      --  dropped. There can be more than four, so each is named and
      --  they are sent together (#234).

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Add_Role ("Caps.Cap_Set_Service", Cap_Set_Service_Cap);
      Add_Role ("Time.Clock_Service", Clock_Service_Cap);
      Add_Role ("Entropy.Random_Service", Random_Service_Cap);
      Add_Role ("Entropy.Sink_Service", Entropy_Sink_Cap);
      if Flags (Requires_Entropy) then
         Add_Role ("Entropy.Source_Service", New_Source);
      end if;
      if Flags (Requires_Input_Sources) then
         Add_Role ("Devices.Input_Sources_Service", Input_Sources_Cap);
      end if;
      Rose.System_Calls.Send_Caps (Params, Roles (1 .. Count));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
      then
         Rose.Console_IO.Put ("restore: ");
         Rose.Console_IO.Put (Name);
         Rose.Console_IO.Put_Line (" failed its launch call");
         return;
      end if;

      First := Rose.Invocation.Sent_Cap (Params, 0);
      Second := Rose.Invocation.Sent_Cap (Params, 1);
      Third := Rose.Invocation.Sent_Cap (Params, 2);
   end Launch_Command_Program;

   --------------------
   -- Open_Directory --
   --------------------

   procedure Open_Directory
     (Parent    : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Name      : String;
      Directory : out Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Found     : out Boolean)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use type Rose.Interfaces.Files.Directory.File_Kind;
      Index : constant Natural := Find_Entry (Parent, Name);
   begin
      Found := Index /= 0
        and then Entry_File_Kind (Parent, Index)
        = Rose.Interfaces.Files.Directory.Directory;
      if Found then
         Directory := Get_Directory (Parent, Index);
      end if;
   end Open_Directory;

   ---------------
   -- Read_List --
   ---------------

   procedure Read_List
     (Install_Directory : Rose.Interfaces.Files.Directory.Client
        .Directory_Client;
      Last              : out System.Storage_Elements.Storage_Count;
      Success           : out Boolean)
   is
      use System.Storage_Elements;
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      Index         : constant Natural :=
                        Find_File (Install_Directory, "list");
      Reader        : Releasable_Reader_Client;
      Saved_Address : System.Address;
      Saved_Length  : Storage_Count;
      Failed        : Boolean := False;
   begin
      Last := 0;
      Success := False;

      if Index = 0 then
         Rose.Console_IO.Put_Line ("install: cannot find " & List_Path);
         return;
      end if;

      if Entry_Size (Install_Directory, Index) > Max_List_Size then
         Rose.Console_IO.Put_Line
           ("install: " & List_Path & " is bigger than 64 KiB");
         return;
      end if;

      Reader :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Install_Directory, Index));

      Saved_Address := Rose.System_Calls.Buffer_Address;
      Saved_Length := Rose.System_Calls.Buffer_Length;
      Rose.System_Calls.Use_Buffer
        (List_Transfer'Address, List_Transfer'Length);

      while Last < List_Text'Last loop
         declare
            Chunk_Last : constant Storage_Count :=
                           Storage_Count'Min
                             (Last + List_Transfer'Length, List_Text'Last);
            Next       : Storage_Offset;
         begin
            Read (Reader, List_Text (Last + 1 .. Chunk_Last), Next);
            if Rose.Interfaces.Streams.Releasable_Reader.Client.Has_Error
              or else Next < Last
              or else Next > Chunk_Last
            then
               Failed := True;
               exit;
            end if;
            exit when Next = Last;
            Last := Next;
         end;
      end loop;

      Rose.System_Calls.Use_Buffer (Saved_Address, Saved_Length);
      Release (Reader);

      if Failed then
         Rose.Console_IO.Put_Line ("install: cannot read " & List_Path);
         Last := 0;
         return;
      end if;

      Success := True;
   end Read_List;

   ------------------------
   -- Report_Not_Updated --
   ------------------------

   procedure Report_Not_Updated is
      use System.Storage_Elements;
      use type Rose.Capabilities.Capability;
      Text     : String (1 .. 100);
      Data     : Storage_Array (1 .. Text'Length);
      Last     : Natural := 0;
      Digits_N : String (1 .. 10);
      First    : Positive := Digits_N'Last + 1;
      N        : Natural := Not_Updated;
      Terminal : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
      Cap      : Rose.Capabilities.Capability;
   begin
      if Not_Updated = 0 then
         return;
      end if;

      loop
         First := First - 1;
         Digits_N (First) := Character'Val (Character'Pos ('0') + N mod 10);
         N := N / 10;
         exit when N = 0;
      end loop;

      Append (Text, Last, "restore: ");
      Append (Text, Last, Digits_N (First .. Digits_N'Last));
      Append (Text, Last,
              (if Not_Updated = 1 then " program" else " programs"));
      Append (Text, Last,
              " not installed again; installed versions kept");

      Rose.Console_IO.Put_Line (Text (1 .. Last));

      Cap := Restore.Checkpoints.Find_Server
        (Rose.Interfaces.Screens.Terminal.Terminal_Interface);
      if Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Last := Last + 1;
      Text (Last) := Character'Val (10);

      for I in 1 .. Last loop
         Data (Storage_Offset (I)) := Character'Pos (Text (I));
      end loop;
      Rose.Interfaces.Screens.Terminal.Client.Open (Terminal, Cap);
      Rose.Interfaces.Screens.Terminal.Client.Write
        (Terminal, Data (1 .. Storage_Offset (Last)));
      Rose.Interfaces.Screens.Terminal.Client.Close (Terminal);
   end Report_Not_Updated;

   --------------------
   -- Send_Bank_Test --
   --------------------

   procedure Send_Bank_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive;
      Step       : Positive)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      Binary_Reader : constant Releasable_Reader_Client :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Exec_Index));
      Params        : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
           (Conversions.To_Reader (Binary_Reader)));
      Rose.System_Calls.Send_Word
        (Params, Natural (Entry_Size (Directory, Exec_Index)));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(89));
      Rose.System_Calls.Send_Word (Params, Step);
      Rose.System_Calls.Invoke_Capability (Params);

      --  Init has installed the program from the reader, and run that
      --  step, by the time it replies.

      Release (Binary_Reader);
   end Send_Bank_Test;

   -------------------
   -- Send_Cap_Sets --
   -------------------

   procedure Send_Cap_Sets
     (Constructor_Cap : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Constructor_Cap = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line ("restore: no cap set constructor");
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Constructor_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(95));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Cap_Sets;

   ----------------
   -- Send_Clock --
   ----------------

   procedure Send_Clock
     (Admin_Cap : Rose.Capabilities.Capability;
      Sync_Cap  : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Clock_Cap : constant Rose.Capabilities.Capability :=
                    (if Admin_Cap = Rose.Capabilities.Null_Capability
                     then Rose.Capabilities.Null_Capability
                     else Get_Ancestor_Interface (Admin_Cap, Clock_Ancestor));
      Params    : aliased Rose.Invocation.Invocation_Record;
   begin
      if Clock_Cap = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line ("restore: no clock interface");
         return;
      end if;

      Clock_Service_Cap := Clock_Cap;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Admin_Cap);
      Rose.System_Calls.Send_Cap (Params, Clock_Cap);
      if Sync_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Send_Cap (Params, Sync_Cap);
      end if;
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(97));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Clock;

   ------------------
   -- Send_Console --
   ------------------

   procedure Send_Console (Console_Cap : Rose.Capabilities.Capability) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Console_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(98));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Console;

   --------------------
   -- Send_Copy_Test --
   --------------------

   procedure Send_Copy_Test
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;

      type Image_Name is (Base, Changed_End, Shorter);
      Images  : constant array (Image_Name) of Natural :=
        (Base        => Find_File (Directory, "copy_test"),
         Changed_End => Find_File (Directory, "copy_test_a"),
         Shorter     => Find_File (Directory, "copy_test_b"));
      Steps   : constant array (Rose.Words.Word range 1 .. 5) of Image_Name :=
        (Base, Changed_End, Changed_End, Shorter, Shorter);
   begin
      if (for some Index of Images => Index = 0) then
         Rose.Console_IO.Put_Line
           ("restore: exec copy test: an image is missing");
         return;
      end if;

      for Step in Steps'Range loop
         declare
            Index         : constant Positive := Images (Steps (Step));
            Binary_Reader : constant Releasable_Reader_Client :=
              Rose.Interfaces.Files.File.Client.Open_Reader
                (Get_Ordinary_File (Directory, Index));
            Params        : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Init_Cap);
            Rose.System_Calls.Send_Cap
              (Params,
               Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
                 (Conversions.To_Reader (Binary_Reader)));
            Rose.System_Calls.Send_Word
              (Params, Natural (Entry_Size (Directory, Index)));
            Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(93));
            Rose.System_Calls.Send_Word (Params, Step);
            Rose.System_Calls.Invoke_Capability (Params);

            --  Init has updated copy_test from the reader by the time it
            --  replies.

            Release (Binary_Reader);
         end;
      end loop;
   end Send_Copy_Test;

   -----------------------
   -- Send_Forward_Test --
   -----------------------

   procedure Send_Forward_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      Binary_Reader : constant Releasable_Reader_Client :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Exec_Index));
      Params        : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
           (Conversions.To_Reader (Binary_Reader)));
      Rose.System_Calls.Send_Word
        (Params, Natural (Entry_Size (Directory, Exec_Index)));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(94));
      Rose.System_Calls.Invoke_Capability (Params);

      --  Init has updated the program from the reader, and run its
      --  test, by the time it replies.

      Release (Binary_Reader);
   end Send_Forward_Test;

   ------------------
   -- Send_Network --
   ------------------

   procedure Send_Network (Stack_Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Hosts_Cap  : constant Rose.Capabilities.Capability :=
                     (if Stack_Cap = Rose.Capabilities.Null_Capability
                      then Rose.Capabilities.Null_Capability
                      else Get_Ancestor_Interface
                        (Stack_Cap, Remote_Hosts_Ancestor));
      Status_Cap : constant Rose.Capabilities.Capability :=
                     (if Stack_Cap = Rose.Capabilities.Null_Capability
                      then Rose.Capabilities.Null_Capability
                      else Get_Ancestor_Interface
                        (Stack_Cap, Network_Status_Ancestor));
      Ports_Cap  : constant Rose.Capabilities.Capability :=
                     (if Stack_Cap = Rose.Capabilities.Null_Capability
                      then Rose.Capabilities.Null_Capability
                      else Get_Ancestor_Interface
                        (Stack_Cap, Local_Ports_Ancestor));
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Hosts_Cap = Rose.Capabilities.Null_Capability
        or else Status_Cap = Rose.Capabilities.Null_Capability
      then
         Rose.Console_IO.Put_Line ("restore: no network interface");
         return;
      end if;

      Network_Hosts_Cap := Hosts_Cap;
      Network_Status_Cap := Status_Cap;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Hosts_Cap);
      Rose.System_Calls.Send_Cap (Params, Status_Cap);
      if Ports_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Send_Cap (Params, Ports_Cap);
      end if;
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(92));
      Rose.System_Calls.Invoke_Capability (Params);

      --  Init has its own copy of Local_Ports, and restore needs none.

      if Ports_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Ports_Cap);
      end if;
   end Send_Network;

   -----------------
   -- Send_Random --
   -----------------

   procedure Send_Random (Random : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Random = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line ("restore: no random interface");
         return;
      end if;

      Random_Service_Cap := Random;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Random);
      Rose.System_Calls.Send_Cap (Params, Entropy_Sink_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(101));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Random;

   -------------------
   -- Send_Resolver --
   -------------------

   procedure Send_Resolver (Resolver_Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Resolver_Cap = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line ("restore: no resolver interface");
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Resolver_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(91));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Resolver;

   ----------------------
   -- Send_Retire_Test --
   ----------------------

   procedure Send_Retire_Test
     (Directory  : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Exec_Index : Positive)
   is
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      Binary_Reader : constant Releasable_Reader_Client :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Exec_Index));
      Params        : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Interfaces.Streams.Reader.Client.Get_Interface_Cap
           (Conversions.To_Reader (Binary_Reader)));
      Rose.System_Calls.Send_Word
        (Params, Natural (Entry_Size (Directory, Exec_Index)));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(90));
      Rose.System_Calls.Invoke_Capability (Params);

      --  Init has installed the program from the reader, and run its
      --  test, by the time it replies.

      Release (Binary_Reader);
   end Send_Retire_Test;

   -----------------
   -- Send_Screen --
   -----------------

   procedure Send_Screen (Surface_Cap : Rose.Capabilities.Capability) is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Surface_Cap = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line ("restore: no screen surface");
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Init_Cap);
      Rose.System_Calls.Send_Cap (Params, Surface_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(96));
      Rose.System_Calls.Invoke_Capability (Params);
   end Send_Screen;

   -----------------------
   -- Skip_Test_Program --
   -----------------------

   Test_Install_Known : Boolean := False;
   Test_Install       : Boolean := False;
   --  Whether the kernel's command line has self-tests, once it is read.

   Text_Only_Known : Boolean := False;
   Text_Only       : Boolean := False;
   --  Whether this is a text-only install, with text-only on the kernel's
   --  command line, once it is read, or the update of a text-only system,
   --  which Update finds out before it installs anything (#1941).

   function Skip_Test_Program
     (Name  : String;
      Flags : Install_Flag_Array)
      return Boolean
   is
   begin
      if Flags (Display_Only) then
         if not Text_Only_Known then
            Text_Only := Restore.Command_Line.Has_Argument ("text-only");
            Text_Only_Known := True;
         end if;

         if Text_Only then
            Rose.Console_IO.Put ("restore: installing: ");
            Rose.Console_IO.Put (Name);
            Rose.Console_IO.Put_Line (": skipped: text-only install");
            return True;
         end if;
      end if;

      if not Flags (Test_Only) then
         return False;
      end if;

      if not Test_Install_Known then
         Test_Install := Restore.Command_Line.Has_Argument ("self-tests");
         Test_Install_Known := True;
      end if;

      if Test_Install then
         return False;
      end if;

      Rose.Console_IO.Put ("restore: installing: ");
      Rose.Console_IO.Put (Name);
      Rose.Console_IO.Put_Line (": skipped: not a test install");
      return True;
   end Skip_Test_Program;

   -----------------------
   -- Take_Console_Lock --
   -----------------------

   function Take_Console_Lock
     (Lockable_Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use Rose.Capabilities;
      package Lockable renames Rose.Interfaces.Screens.Lockable_Terminal;
      Take_Lock : Capability;
      Params    : aliased Rose.Invocation.Invocation_Record;
      Lock      : Capability := Null_Capability;
   begin
      if Lockable_Cap = Null_Capability then
         return Null_Capability;
      end if;

      Take_Lock :=
        Rose.System_Calls.Bound_Cap
          (Lockable_Cap, Lockable.Take_Lock_Endpoint);

      if Take_Lock /= Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Take_Lock);
         Rose.System_Calls.Receive_Caps (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         if not Params.Control.Flags (Rose.Invocation.Error)
           and then Params.Control.Flags (Rose.Invocation.Send_Caps)
         then
            Lock := Params.Caps (0);
         end if;
      end if;

      --  The installer is close to its limit of caps (#667).

      Rose.System_Calls.Delete_Cap (Take_Lock);

      return Lock;
   end Take_Console_Lock;

   ------------
   -- Update --
   ------------

   procedure Update
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client)
   is
      use Rose.Capabilities;
      Exec_Cap : constant Capability :=
                   Restore.Checkpoints.Find_Server
                     (Rose.Interfaces.Processes.Exec.Exec_Interface);
      Map_Cap  : constant Capability :=
                   Restore.Checkpoints.Find_Server
                     (Rose.Interfaces.Commands.Map.Map_Interface);
      Found    : Boolean;
   begin
      if Exec_Cap = Null_Capability or else Map_Cap = Null_Capability then
         Rose.Console_IO.Put_Line
           ("restore: cannot find the restored exec and command registry, "
            & "so the commands are unchanged");
         return;
      end if;

      Rose.Interfaces.Processes.Exec.Client.Open (Exec_Client, Exec_Cap);
      Rose.Interfaces.Commands.Map.Client.Open (Map_Client, Map_Cap);

      --  An exec installed before Exec.Update has no cap for it.

      if Rose.Interfaces.Processes.Exec.Client.Get_Update_Cap (Exec_Client)
        = Null_Capability
      then
         Rose.Console_IO.Put_Line
           ("restore: the restored exec can't update programs, so the "
            & "commands are unchanged");
         return;
      end if;

      --  A text-only system has no display server in its registry, and
      --  an update leaves the display out of it too (#1941).

      declare
         Name     : constant String := "trellis";
         Position : constant Natural :=
                      Rose.Interfaces.Commands.Map.Client.First_Position
                        (Map_Client, Name);
         Found    : String (1 .. 64);
         Last     : Natural := 0;
      begin
         if Position > 0 then
            Rose.Interfaces.Commands.Map.Client.Name_At
              (Map_Client, Position, Found, Last);
         end if;
         Text_Only := Found (1 .. Last) /= Name;
         Text_Only_Known := True;
         if Text_Only then
            Rose.Console_IO.Put_Line
              ("restore: a text-only system, so the display stays out");
         end if;
      end;

      Rose.Console_IO.Put_Line ("restore: installing the commands again");
      For_Each_Program
        (File_System, Update_Executable'Access, Found);
      Report_Not_Updated;

      --  Then the restored servers that can take over from themselves,
      --  with the programs just installed (ADR 0031 section 5, #830).

      Restore.Replacing.Replace_Servers;

      --  Then the packages, by the packages server that took over, which
      --  has the new version's checks (#2088).

      Update_Packages (File_System);

      Give_Console_Commands;
   end Update;

   -----------------------
   -- Update_Executable --
   -----------------------

   procedure Update_Executable
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array)
   is
      pragma Unreferenced (Root_Path, Category);
      use Rose.Interfaces.Files.Directory.Client;
      use Rose.Interfaces.Streams.Releasable_Reader.Client;
      use type Rose.Capabilities.Capability;
      Exec_Index : Natural;
      Reader     : Releasable_Reader_Client;

      function Is_Restored return Boolean;
      --  True if a restored process runs the program Name

      -----------------
      -- Is_Restored --
      -----------------

      function Is_Restored return Boolean is
         Restored : String (1 .. 64);
         Last     : Natural;
      begin
         for Index in 1 .. Restore.Checkpoints.Restored_Process_Count loop
            Restore.Checkpoints.Get_Restored_Name (Index, Restored, Last);
            if Restored (1 .. Last) = Name then
               return True;
            end if;
         end loop;
         return False;
      end Is_Restored;

      Persistent : constant Boolean := Action = Launch;
      --  A launched command, which is installed again so that the
      --  restored process can be replaced (#1094), but isn't a command
      --  that the registry finds

   begin
      if Skip_Test_Program (Name, Flags) then
         return;
      elsif Persistent then

         --  Only a command can be replaced, and only one that a restored
         --  process runs: the screen driver of a system without a
         --  framebuffer was never installed.

         if not Flags (Is_Command) or else not Is_Restored then
            return;
         end if;
      elsif Action /= Save then

         --  A library file stays as it is, and a package is offered to
         --  the packages server once the servers are replaced
         --  (Update_Packages).

         return;
      end if;

      Exec_Index := Find_File (Directory, Name);
      if Exec_Index = 0 then
         Rose.Console_IO.Put ("restore: cannot find ");
         Rose.Console_IO.Put_Line (Name);
         return;
      end if;

      Reader :=
        Rose.Interfaces.Files.File.Client.Open_Reader
          (Get_Ordinary_File (Directory, Exec_Index));

      declare
         Launch : constant Rose.Interfaces.Processes.Launch.Client
           .Launch_Client :=
                    Rose.Interfaces.Processes.Exec.Client.Update
                      (Exec_Client, Conversions.To_Reader (Reader), Name,
                       Rose.Capabilities.Null_Capability);
      begin
         if Rose.Interfaces.Processes.Exec.Client.Has_Error
           or else Rose.Interfaces.Processes.Launch.Client
             .Get_Interface_Cap (Launch)
           = Rose.Capabilities.Null_Capability
         then
            Rose.Console_IO.Put ("restore: cannot install ");
            Rose.Console_IO.Put (Name);
            Rose.Console_IO.Put_Line (" again");
            Not_Updated := Not_Updated + 1;
         else
            if not Persistent then
               Rose.Interfaces.Commands.Map.Client.Add
                 (Map_Client, Name, Launch);
               if Rose.Interfaces.Commands.Map.Client.Has_Error then
                  Rose.Console_IO.Put ("restore: cannot add ");
                  Rose.Console_IO.Put (Name);
                  Rose.Console_IO.Put_Line (" to the registry");
               end if;
            end if;
            Restore.Replacing.Add_Program
              (Name, Rose.Interfaces.Processes.Launch.Client
                .Get_Interface_Cap (Launch));
         end if;
      end;

      Release (Reader);
   end Update_Executable;

   --------------------
   -- Update_Package --
   --------------------

   procedure Update_Package
     (Directory : Rose.Interfaces.Files.Directory.Client.Directory_Client;
      Root_Path : String;
      Category  : String;
      Name      : String;
      Action    : Install_Action;
      Flags     : Install_Flag_Array)
   is
      pragma Unreferenced (Root_Path, Category, Flags);
      use Rose.Interfaces.Files.Directory.Client;
      package Maintenance renames Rose.Interfaces.Packages.Maintenance;
      Archive_Name : String renames Archive_Name_Buffer;
      Archive_Last : Natural := 0;
      Index        : Natural;
   begin
      --  Only a package's line has the action install.

      if Action /= Install then
         return;
      end if;

      Append (Archive_Name, Archive_Last, Name);
      Append (Archive_Name, Archive_Last, Archive_Suffix);

      Rose.Console_IO.Put ("restore: updating package ");
      Rose.Console_IO.Put (Name);

      Index := Find_File (Directory, Archive_Name (1 .. Archive_Last));
      if Index = 0 then
         Rose.Console_IO.Put (": cannot find /rose/install/");
         Rose.Console_IO.Put (Package_Directory);
         Rose.Console_IO.Put ("/");
         Rose.Console_IO.Put_Line (Archive_Name (1 .. Archive_Last));
         return;
      end if;

      declare
         Archive : Rose.Interfaces.Files.File.Client.File_Client :=
                     Get_Ordinary_File (Directory, Index);
         Result  : constant Maintenance.Offer_Result :=
                     Maintenance.Client.Offer (Packages_Client, Archive);
      begin
         if Maintenance.Client.Has_Error then
            Rose.Console_IO.Put_Line (": FAIL");
         else
            case Result is
               when Maintenance.Updated =>
                  Rose.Console_IO.Put_Line (": updated");
               when Maintenance.New_Major =>
                  Rose.Console_IO.Put_Line
                    (": a new major, installed beside the old");
               when Maintenance.Current =>
                  Rose.Console_IO.Put_Line (": current");
               when Maintenance.Newer_Installed =>
                  Rose.Console_IO.Put_Line
                    (": left, a newer version is installed");
               when Maintenance.Held =>
                  Rose.Console_IO.Put_Line (": left, held");
               when Maintenance.Not_Installed =>
                  Rose.Console_IO.Put_Line (": left, not installed");
            end case;
         end if;
         Rose.Interfaces.Files.File.Client.Close (Archive);
      end;
   end Update_Package;

   ---------------------
   -- Update_Packages --
   ---------------------

   procedure Update_Packages
     (File_System : Rose.Interfaces.Files.File_System.Client
       .File_System_Client)
   is
      use Rose.Capabilities;
      package Maintenance renames Rose.Interfaces.Packages.Maintenance;
      Server_Name : constant String := "packages";
      Cap         : Capability := Null_Capability;
      Found       : Boolean;
   begin
      --  By its name, since the rights broker serves the interface too,
      --  for sudo (ADR 0021).

      for Index in 1 .. Restore.Checkpoints.Restored_Process_Count loop
         declare
            Restored : String (1 .. 64);
            Last     : Natural;
         begin
            Restore.Checkpoints.Get_Restored_Name (Index, Restored, Last);
            if Restored (1 .. Last) = Server_Name then
               Cap :=
                 Restore.Checkpoints.Find_Endpoint
                   (Index, Maintenance.Maintenance_Interface);
               exit;
            end if;
         end;
      end loop;

      if Cap = Null_Capability then
         Rose.Console_IO.Put_Line
           ("restore: no packages server was restored, so the packages "
            & "are unchanged");
         return;
      end if;

      Maintenance.Client.Open (Packages_Client, Cap);

      --  A packages server that wasn't replaced may be too old to offer
      --  a package to.

      if not Maintenance.Client.Has_Offer_Operation (Packages_Client) then
         Rose.Console_IO.Put_Line
           ("restore: the packages server can't update packages, so the "
            & "packages are unchanged");
         return;
      end if;

      Rose.Console_IO.Put_Line ("restore: updating the packages");
      For_Each_Program (File_System, Update_Package'Access, Found);
   end Update_Packages;

end Restore.Installer;
