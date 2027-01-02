with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Init_Capabilities;
with Rose.Limits;
with Rose.Words;

with Rose.Interfaces.Processes.Exec;
with Rose.Interfaces.Commands.Map;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Streams.Writer;

with Rose.Invocation;
with Rose.System_Calls;

with Init.Boot;
with Init.Boot_Steps;
with Init.Calls;
with Init.Command_Line;
with Init.Grants;
with Init.Installer;
with Init.Library;
with Init.Packages;
with Init.Self_Tests;
with Init.Users;

package body Init.Run is

   NL : constant Character := Character'Val (10);

   Is_Driver_Flag     : constant := 32;
   --  Set in the flags of an install message for a program from the
   --  drivers directory (Restore.Installer.Is_Driver).

   Copy_Action : constant := 2;
   --  The action of an install message for a file of the library, the
   --  position of Restore.Installer.Copy (ADR 0050).

   Install_Package_Action : constant := 3;
   --  The action of an install message for a package's archive, the
   --  position of Restore.Installer.Install (ADR 0077, section 8; #2079).

   Zip_Archive_Flag : constant := 2 ** 30;
   --  Set in the flags of an install message for a library file that is
   --  a zip archive, which init creates with the zip kind
   --  (Restore.Installer.Zip_Archive, #2162).

   Requires_Framebuffer_Flag : constant := 128;
   Requires_No_Framebuffer_Flag : constant := 512;
   --  Set for a program that is installed only if the boot loader gave a
   --  framebuffer: the screen driver (Restore.Installer
   --  .Requires_Framebuffer, #582). Requires_No_Framebuffer_Flag is set
   --  for one that is installed only if there isn't, vga-console (#653).

   Invoke_Buffer : System.Storage_Elements.Storage_Array
     (1 .. Rose.Limits.Page_Size)
     with Alignment => 4096;

   --------------
   -- Run_Init --
   --------------

   First_User_Buffer     : String (1 .. Init.Users.Max_Name_Length);
   First_Password_Buffer : String (1 .. Init.Users.Max_Password_Length);
   --  Run_Init's first user, here rather than on the stack, which is a
   --  page before mem runs (#1004). Init isn't persistent, so the password
   --  never reaches the disk from here.

   Install_Params : aliased Rose.Invocation.Invocation_Record;
   Install_Reply  : aliased Rose.Invocation.Invocation_Record;
   --  The records of Run_Init's install loop, which receives restore's
   --  install messages, here rather than on the stack for the same
   --  reason: they are two of the biggest things in its frame, and
   --  bigger on x86_64 (#1968).

   Console_Lock_Cap : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The console's Console_Lock, which the installer took for the lock
   --  process (#507), or null.

   Lock_Control     : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The lock process's Session_Lock interface (#507), or null.
   --  Both are here, with Start_Console_Lock, rather than in Run_Init,
   --  whose stack is at init's limit (-Wstack-usage).

   Zones_Cap        : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  zones's Time.Zones (ADR 0079, section 4; #2156).
   Zones_Admin_Cap  : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  zones's Time.Zones_Admin (ADR 0079, section 8; #2161), which init
   --  gives to the rights broker, keeps until the install has asked for
   --  the system's zone, and then deletes.
   Servers_Admin_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   --  ntp's Time.Time_Servers_Admin (ADR 0072, section 5; #1885), which
   --  init gives to the rights broker, and then deletes.
   Random_Cap       : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The random driver's Entropy.Random, which init gives the
   --  supervisor (ADR 0016; #1874), or null.
   Sink_Cap         : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The random driver's Entropy.Sink, which init gives the
   --  supervisor (#1875), or null.
   Exec_Interface_Cap : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
   --  exec's Processes.Exec, which init gives the packages server.
   Packages_Cap     : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   Archives_Cap     : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The packages server's Packages.Maintenance, which init gives the
   --  rights broker, and the Writable_Directory of its archives, which it
   --  links into the system directory, and then deletes (ADR 0077,
   --  section 2; #2192).
   Tests_Package    : constant String := "Rose.Core.Tests";
   Tests_Major      : constant String := "1";
   --  The test install's package, whose library has the self tests'
   --  files, the test packages and the boot checks (#2336).
   User_Tests_Cap   : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  Its library, for the user packages test, which runs after init
   --  has given Packages_Cap away, or null.
   Exec_Update_In_Bank_Cap : Rose.Capabilities.Capability :=
                               Rose.Capabilities.Null_Capability;
   Bank_Test_Failed        : Boolean := False;
   --  Exec's Update_In_Bank, for the test of installing a program into
   --  a bank, and whether a step of that test failed (#2076). Here for
   --  the same reason.
   Exec_Ids : constant Init.Calls.Array_Of_Endpoint_Ids :=
                (Rose.Interfaces.Processes.Exec.Install_Endpoint,
                 Rose.Interfaces.Processes.Exec.Set_Standard_Output_Endpoint,
                 Rose.Interfaces.Processes.Exec.Update_Endpoint,
                 Rose.Interfaces.Processes.Exec.Retire_Endpoint,
                 Rose.Interfaces.Processes.Exec.Update_In_Bank_Endpoint);
   Map_Ids : constant Init.Calls.Array_Of_Endpoint_Ids :=
               (Rose.Interfaces.Commands.Map.Find_Endpoint,
                Rose.Interfaces.Commands.Map.Add_Endpoint,
                Rose.Interfaces.Commands.Map.Get_Commands_Endpoint);
   Writer_Ids : constant Init.Calls.Array_Of_Endpoint_Ids :=
                  (1 => Rose.Interfaces.Streams.Writer.Write_Endpoint);
   Launch_Ids : constant Init.Calls.Array_Of_Endpoint_Ids :=
                  (1 => Rose.Interfaces.Processes.Launch.Launch_Endpoint);
   --  The members that init binds of exec's Exec, the command registry's
   --  Map, the console's Writer and a command's Launch (#2206). They are
   --  here, not in Run_Init, whose frame is at the stack limit.

   Http_Cap         : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  http's Network.HTTP, for the HTTP_Service role (#1382), or null.
   --  It is here for the same reason.

   Statistics_Cap   : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  observe's System_Statistics, for the System_Statistics_Service
   --  role (ADR 0054, section 6; #198), or null. Here for the same
   --  reason.

   Observing_Cap    : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  observe's Observing (ADR 0054, section 1), which gives an observer
   --  for a bank's Observer_Token, or null. Here for the same reason.

   Network_Ports_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   --  net's Local_Ports interface, from the installer, which init gives
   --  to the rights broker and then deletes (#1441), or null. Here for
   --  the same reason.

   procedure Start_Console_Lock
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability)
     with No_Inline;
   --  Launch the lock process with Console_Lock_Cap, if the installer
   --  took the console's lock, and set Lock_Control (ADR 0018, #507).
   --  System is the system directory, whose library the lock binds
   --  login's library roles from (ADR 0067).

   procedure Bind_Command_Registry
     (Registry : Rose.Capabilities.Capability;
      Console  : Rose.Capabilities.Capability;
      Find     : out Rose.Capabilities.Capability;
      Add      : out Rose.Capabilities.Capability;
      Commands : out Rose.Capabilities.Capability)
     with No_Inline;
   --  Bind Find, Add and Get_Commands of the command registry's Map
   --  interface, whose cap is Registry, trying again while it starts,
   --  and call Get_Commands for its Commands interface (#460). A cap
   --  that can't be had is null, and Console says so. It is here, not
   --  in Run_Init, whose frame is at the stack limit (#2206).

   ---------------------------
   -- Bind_Command_Registry --
   ---------------------------

   procedure Bind_Command_Registry
     (Registry : Rose.Capabilities.Capability;
      Console  : Rose.Capabilities.Capability;
      Find     : out Rose.Capabilities.Capability;
      Add      : out Rose.Capabilities.Capability;
      Commands : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Null_Cap : constant Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
      Caps     : Init.Calls.Array_Of_Capabilities (1 .. 3);
      No_Words : Init.Calls.Array_Of_Words (1 .. 0);
   begin
      for I in 1 .. 4 loop
         Init.Calls.Open_Interface (Registry, Map_Ids, Caps);
         exit when Caps (2) /= Null_Cap;
         Init.Boot_Steps.Wait (500);
      end loop;

      Find := Caps (1);
      Add := Caps (2);
      Commands := Null_Cap;

      if Add = Null_Cap then
         Init.Calls.Send_String
           (Console, "unable to find command interface" & NL);
      end if;
      if Find = Null_Cap then
         Init.Calls.Send_String (Console, "find cap was null" & NL);
      end if;

      --  The registry's Commands interface, which finds commands but
      --  cannot change the registry, for petal and the self tests (#460).

      if Caps (3) /= Null_Cap then
         Commands := Init.Calls.Call (Caps (3), No_Words);
      end if;
      if Commands = Null_Cap then
         Init.Calls.Send_String (Console, "commands cap was null" & NL);
      end if;
   end Bind_Command_Registry;

   procedure Exec_Bank_Step
     (Binary_Stream   : Rose.Capabilities.Capability;
      Binary_Length   : Rose.Words.Word;
      Step            : Rose.Words.Word;
      Standard_Output : Rose.Capabilities.Capability)
     with No_Inline;
   --  Step Step, 1 or 2, of the test of exec's Update_In_Bank (#2076),
   --  with replaceable_test's image from restore-install's message 89.
   --  Not in Run_Init, whose frame is at init's -Wstack-usage limit
   --  under GCC 15: the call and its strings would take it over (#2204).

   --------------------
   -- Exec_Bank_Step --
   --------------------

   procedure Exec_Bank_Step
     (Binary_Stream   : Rose.Capabilities.Capability;
      Binary_Length   : Rose.Words.Word;
      Step            : Rose.Words.Word;
      Standard_Output : Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
   begin
      if Init.Self_Tests.Exec_Bank_Test
        (Update_In_Bank_Cap => Exec_Update_In_Bank_Cap,
         Binary_Stream      => Binary_Stream,
         Binary_Length      => Binary_Length,
         Step               => Step,
         Standard_Output    => Standard_Output)
      then
         if Step = 2 and then not Bank_Test_Failed then
            Init.Calls.Send_String
              (Standard_Output, "init: exec bank test: PASS" & NL);
         end if;
      else
         Bank_Test_Failed := True;
      end if;
   end Exec_Bank_Step;

   procedure Run_Packages_Tests
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability)
     with No_Inline;
   --  Test the packages server, with Packages_Cap, and installs from the
   --  test install's package, Rose.Core.Tests (#2336), counting its caps
   --  through an observer of
   --  the root bank, from Observing_Cap, and launch hold_packages, which
   --  checks
   --  the installed package after a restore and removes it (#2193). Out
   --  of Run_Init, whose stack is bounded.

   procedure Run_User_Packages_Test
     (Console : Rose.Capabilities.Capability;
      User    : Rose.Capabilities.Capability)
     with No_Inline;
   --  Test User's own packages, from the packages server's
   --  User_Layers, with the test packages of the test install's package,
   --  Rose.Core.Tests (ADR 0077, section 3; #2083, #2336). Out of
   --  Run_Init,
   --  whose stack is bounded.

   procedure Start_Packages_Step
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability)
     with No_Inline;
   --  Start the packages server, with Exec_Interface_Cap, Commands,
   --  Kinds and the library's Linking_Directory, and set Archives_Cap and
   --  Packages_Cap, or say on Console that it didn't start (#2193). Out
   --  of Run_Init, whose stack is bounded: the call takes it over the
   --  limit under GCC 15 (#2204). Nothing is done if the packages server
   --  has started already, for a package that the install list installs
   --  (#2079).

   procedure Install_Package_Step
     (Find_Cap    : Rose.Capabilities.Capability;
      Cap_Sets    : Rose.Capabilities.Capability;
      Commands    : Rose.Capabilities.Capability;
      Kinds_Tried : in out Boolean;
      Kinds       : in out Rose.Capabilities.Capability)
     with No_Inline;
   --  Install_Params is restore-install's install message for a
   --  package's archive (ADR 0077, section 8; #2079): cap 0 is the
   --  archive's Files.File interface, and the buffer has the package's
   --  name in the install list. Start the kinds, unless Kinds_Tried, and
   --  the packages server, if they haven't started, and give it the
   --  archive for the system's layer. The console says whether it was
   --  installed, and if it wasn't, Install_Reply is an error. Out of
   --  Run_Init, whose stack is at its bound under GCC 15 (#2204): the
   --  rest comes from the package's variables and init's own caps.

   --------------------------
   -- Install_Package_Step --
   --------------------------

   procedure Install_Package_Step
     (Find_Cap    : Rose.Capabilities.Capability;
      Cap_Sets    : Rose.Capabilities.Capability;
      Commands    : Rose.Capabilities.Capability;
      Kinds_Tried : in out Boolean;
      Kinds       : in out Rose.Capabilities.Capability)
   is
      use System.Storage_Elements;
      Message         : Rose.Invocation.Invocation_Record
        renames Install_Params;
      Create_Endpoint : constant Rose.Capabilities.Capability :=
        Rose.Init_Capabilities.Create_Endpoint_Cap;
      Console         : constant Rose.Capabilities.Capability :=
        Init.Boot.Console_Stream_Cap;
      Success         : Boolean;
      Max_Name : constant := 64;
      Length   : constant Storage_Count :=
        (if Message.Control.Flags (Rose.Invocation.Send_Buffer)
         then Storage_Count'Min (Message.Buffer_Length, Max_Name)
         else 0);
      Buffer   : Storage_Array (1 .. Length);
      pragma Import (Ada, Buffer);
      for Buffer'Address use Message.Buffer_Address;
      Name     : String (1 .. Max_Name);
      Last     : Natural := 0;
   begin
      for Element of Buffer loop
         Last := Last + 1;
         Name (Last) := Character'Val (Element);
      end loop;

      --  The packages server's archives are files of the zip kind, so
      --  the kinds start first, as for a library file (#2162).

      if not Kinds_Tried then
         Kinds_Tried := True;
         Init.Users.Start_Kinds
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint,
            Cap_Sets        => Cap_Sets,
            Table           => Kinds);
         Init.Library.Set_Kinds (Kinds);
      end if;

      Start_Packages_Step
        (Find_Cap, Create_Endpoint, Cap_Sets, Console, Commands, Kinds);

      --  The archive's cap goes, whether or not the server started.

      Success := Init.Packages.Install (Packages_Cap, Message.Caps (0));

      if Success then
         Init.Calls.Send_String (Console, "init: installed package ");
      else
         Init.Calls.Send_String (Console, "init: cannot install package ");
      end if;
      Init.Calls.Send_String (Console, Name (1 .. Last));
      Init.Calls.Send_String (Console, (1 => NL));

      if not Success then
         Rose.System_Calls.Send_Error
           (Install_Reply, Rose.Invocation.Request_Error);
      end if;
   end Install_Package_Step;

   procedure Run_Init (Install : Boolean) is
      use Rose.Capabilities, Rose.Words;
      package Init_Caps renames Rose.Init_Capabilities;

      --  The caps the kernel gives init

      Reserve_Cap          : constant Capability :=
                               Init_Caps.Reserve_Memory_Cap;
      Create_Endpoint_Cap  : constant Capability :=
                               Init_Caps.Create_Endpoint_Cap;
      Delete_Cap           : constant Capability := Init_Caps.Delete_Cap;
      --  Retired (#1023): only the derive test uses it, to check that
      --  the kernel still answers it.
      Rescind_Cap          : constant Capability := Init_Caps.Rescind_Cap;
      Derive_Cap           : constant Capability := Init_Caps.Derive_Cap;
      Exit_Cap             : constant Capability := Init_Caps.Exit_Cap;
      Restart_Cap          : constant Capability := Init_Caps.Restart_Cap;
      Trace_Cap            : constant Capability := Init_Caps.Trace_Cap;
      --  For trace events (Rose.Trace), given to the processes that
      --  launch commands.

      --  The boot servers' caps, which Init.Boot sets when it launches
      --  them (boot.yaml)

      Console_Interface_Cap  : Capability
                                 renames Init.Boot.Console_Interface_Cap;
      Console_Stream_Cap     : Capability
                                 renames Init.Boot.Console_Stream_Cap;
      Console_Redirect_Cap   : Capability
                                 renames Init.Boot.Console_Redirect_Cap;
      Storage_Cap            : Capability renames Init.Boot.Storage_Cap;
      System_Bank_Cap        : Capability := Null_Capability;
      Reserve_Bank_Cap       : Capability := Null_Capability;
      --  The system bank's Bank interface and its Reserve_Storage
      --  endpoint (ADR 0014, #450): exec and the command registry are
      --  launched against it, exec launches everything else against it,
      --  unless given a bank, and the installer reserves from it.
      Launch_Elf_Cap         : Capability renames Init.Boot.Launch_Elf_Cap;
      Launch_Command_Elf_Cap : Capability
                                 renames Init.Boot.Launch_Command_Elf_Cap;
      Install_Receiver       : Capability
                                 renames Init.Boot.Install_Receiver_Cap;

      Console_Input_Stream_Cap : Rose.Capabilities.Capability :=
                                   Null_Capability;
      Console_Terminal_Cap     : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The console as a Terminal, for the console role (#454).

      Session_Console_Cap      : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The console on a surface, which opens windows for a session
      --  (#586), or null.

      Clock_Cap                : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The clock's Clock interface, from the installer (ADR 0020).
      Network_Hosts_Cap        : Rose.Capabilities.Capability :=
                                   Null_Capability;
      Network_Status_Cap       : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  net's Remote_Hosts and Status interfaces, from the installer
      --  (#297).
      Network_Resolver_Cap     : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  dns's Network.Resolver, from the installer (#300).
      Clock_Sync_Cap           : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The clock's Time.Clock_Sync, from the installer, which init
      --  gives to ntp alone, and then deletes (ADR 0072, section 3;
      --  #1884).
      Media_Cap                : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  media's root directory, from Init.Users.Start_Media, which the
      --  system directory links as media (ADR 0078, section 2).
      Clock_Admin_Cap          : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The clock's Clock_Admin interface, which init gives to the rights
      --  broker and then deletes (ADR 0021).
      Screen_Cap               : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The screen driver's surface, from the installer, if there is a
      --  framebuffer (#582).
      Cap_Sets_Cap             : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  The userland cap set server's Constructor interface, from the
      --  installer (#825), for the self tests' Cap_Set_Service role.

      Exec_Update_Cap          : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  Exec's Update, for the test of a retired version's launch caps
      --  (#902).
      Exec_Retire_Cap          : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  Exec's Retire, for the test of retiring a program by name
      --  (#2075).
      Forward_Launch_Cap       : Rose.Capabilities.Capability :=
                                   Null_Capability;
      --  For that test, the Launch interface of replaceable_test's first
      --  version, from its install.
      Copy_Test_Failed         : Boolean := False;
      --  Set if a step of the exec copy test failed (#1110).

      Restored           : Boolean := False;
      --  Set if the restore server restored a checkpoint, in which case
      --  the programs it would have installed are running already.
      Updated            : Boolean := False;
      --  Set if, as well, the update boot has written the install
      --  media's boot set to hd0 (#828), so that init restarts into it.
      Restore_Failed     : Boolean := False;
      --  Set if nothing was restored, though there was a checkpoint: the
      --  system is still on the disk (#1924).
      Restore_Reply_Cap    : Rose.Capabilities.Capability := 0;
      --  The reply cap of the restore server's last message.

      Find_Cap    : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;

      Commands_Cap : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
      --  The command registry's Commands interface (#460).

      First_User     : String renames First_User_Buffer;
      First_Last     : Natural := 0;
      First_Password : String renames First_Password_Buffer;
      Password_Last  : Natural := 0;
      --  The first user's name and password, which the person installing
      --  types (#456).
      Auth_Cap       : Rose.Capabilities.Capability;
      Auth_Admin_Cap : Rose.Capabilities.Capability;
      System_Directory_Cap : Rose.Capabilities.Capability :=
        Null_Capability;
      --  The system directory, as a Fixed_Directory (ADR 0035, 0036).
      Auth_Control   : Rose.Capabilities.Capability;
      Kinds_Cap      : Rose.Capabilities.Capability := Null_Capability;
      Kinds_Tried    : Boolean := False;
      --  The kind table, and whether init has tried to start kinds, which
      --  it does before the install copies the first library file, so
      --  that the library's directories can hold a file of a kind
      --  (#2162), or else after the install.
      --  Auth's Replaceable interface, which init replaces it through
      --  once the first user is made (#831), and then deletes.
      Supervisor_Control : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      --  The console supervisor's Supervisor interface (#526).
      User_Cap       : Rose.Capabilities.Capability;
      Home_Cap   : Rose.Capabilities.Capability;
      --  The first user, and its home directory, created on first boot.
      Rights_Cap       : Rose.Capabilities.Capability := Null_Capability;
      Rights_Admin_Cap : Rose.Capabilities.Capability := Null_Capability;
      --  The rights broker's Rights and Rights_Admin interfaces
      --  (ADR 0021).

      function Get_Public_Interface_From_Process
        (Process_Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability;

      procedure Wait (Milliseconds : Natural)
                      renames Init.Boot_Steps.Wait;

      Test_Install : constant Boolean :=
                       Install
                       and then Init.Command_Line.Has_Argument ("self-tests");
      --  A test install, which runs the tests and starts the persistent
      --  holders (#1009).

      procedure Run_Install_Tests;
      --  Init's own tests, and the self tests' command, and the persistent
      --  holders that the boot tests check after a restore, on a test
      --  install.

      function Take_Checkpoint return Boolean;
      --  Take the new system's first checkpoint, through the checkpoint
      --  server (#413), trying again if the kernel can't take its
      --  snapshot.  False, and a message, if there is none.

      ---------------------------------------
      -- Get_Public_Interface_From_Process --
      ---------------------------------------

      function Get_Public_Interface_From_Process
        (Process_Cap : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability
      is
         Caps          : Init.Calls.Array_Of_Capabilities (1 .. 1);
         Public_Cap    : Rose.Capabilities.Capability;
         Interface_Cap : Rose.Capabilities.Capability := Null_Capability;
      begin
         --  The Published_Interface cap of the Process_Control interface
         --  that elf's launch returns (#99).

         Public_Cap :=
           Rose.System_Calls.Bound_Cap
             (Process_Cap,
              Rose.Interfaces.Processes.Process_Control
                .Published_Interface_Endpoint);

         if Public_Cap /= Null_Capability then
            for I in 1 .. 4 loop
               Init.Calls.Get_Interface (Public_Cap, Caps);
               Interface_Cap := Caps (1);
               exit when Interface_Cap /= Null_Capability;
               Wait (500);
            end loop;
         end if;

         return Interface_Cap;
      end Get_Public_Interface_From_Process;

      -----------------------
      -- Run_Install_Tests --
      -----------------------

      procedure Run_Install_Tests is
         Leander_Library : constant Rose.Capabilities.Capability :=
           Init.Library.Package_Directory ("language/leander");
         --  The self tests' library role (ADR 0062, ADR 0065). There is
         --  no system directory yet, so no null directory to give if the
         --  library has no language/leander, and the test of the role
         --  fails then.
         Tests_Library   : constant Rose.Capabilities.Capability :=
           Init.Packages.Library
             (Packages_Cap, Tests_Package, Tests_Major);
         --  The tests' library role, from which the contract test reads
         --  its archive (ADR 0074; #1932): the test install's package,
         --  which the install list installed (#2336), or the null cap.
      begin
         --  The self tests run as a command, and init waits for them to
         --  finish before it goes on (#460).

         Init.Calls.Send_String
           (Console_Stream_Cap, "running self tests" & NL);
         if not Init.Self_Tests.Derive_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Derive_Cap      => Derive_Cap,
            Rescind_Cap     => Rescind_Cap,
            Delete_Cap      => Delete_Cap,
            Cap_Sets        => Cap_Sets_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: derive test failed" & NL);
         end if;

         --  DMA pages from low memory, for the process that owns a
         --  device (#291).

         if not Init.Self_Tests.DMA_Test
           (Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: dma test failed" & NL);
         end if;

         --  Ports claimed for reading and for writing apart (#2378).

         if not Init.Self_Tests.Ports_Test
           (Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: ports test failed" & NL);
         end if;

         --  The caps a process holds, for observing it (ADR 0054,
         --  section 3; #1266).

         if not Init.Self_Tests.Process_Caps_Test
           (Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: process caps test failed" & NL);
         end if;

         --  The kernel's process table, for observing the system (ADR
         --  0054).

         if not Init.Self_Tests.Process_Readings_Test
           (Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: process readings test failed" & NL);
         end if;

         --  The pci server's interfaces and init's PCI grants (#292).

         if not Init.Self_Tests.PCI_Test
           (Bus             => Init.Boot.PCI_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: pci test failed" & NL);
         end if;

         --  The kernel's part of replacing a running process (ADR 0032,
         --  #862). It ends its probes before the first checkpoint.

         if not Init.Self_Tests.Swap_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Derive_Cap      => Derive_Cap,
            Record_Swapper  => Init.Boot.Mem_Record_Swapper_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: swap test failed" & NL);
         end if;

         --  Binding an interface's operations by endpoint id (ADR 0075,
         --  #2021), on endpoints that init registers.

         if not Init.Self_Tests.Bind_Test
           (Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Derive_Cap      => Derive_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: bind test failed" & NL);
         end if;

         --  The store's part: a replaced process's sub-banks move to its
         --  successor (ADR 0032, #863).

         if not Init.Self_Tests.Hand_Over_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Process_Banks   => Init.Boot.Process_Banks_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hand over test failed" & NL);
         end if;

         --  Mem drops clean pages to keep a reserve of free pages, but not
         --  the pages of a buffer lent for a call in progress (ADR 0028,
         --  section 5; #972, #973). It ends its probes before the first
         --  checkpoint that init takes.

         if not Init.Self_Tests.Page_Out_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Checkpointer    => Init.Boot.Checkpointer_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: page test failed" & NL);
         end if;

         --  A persistent holder of more memory than the machine has,
         --  which checks every page after each restore (#975).

         if not Init.Self_Tests.Start_Page_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_pages did not start" & NL);
         end if;

         --  A transient holder of a marker, which no checkpoint may save,
         --  and the restored system mustn't have (#524).

         if not Init.Self_Tests.Start_Transient_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_transient did not start" & NL);
         end if;

         --  A persistent holder of derived caps, which checks them after a
         --  restore (#691).

         if not Init.Self_Tests.Start_Derived_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Commands        => Commands_Cap,
            Derive_Cap      => Derive_Cap,
            Rescind_Cap     => Rescind_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_derived did not start" & NL);
         end if;

         --  A persistent holder of a file that init replaces, which checks
         --  the file and its streams after a restore (#867).

         if Init.Self_Tests.Replace_Held_File
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Commands        => Commands_Cap,
            Cap_Sets        => Cap_Sets_Cap,
            Replace_Process => Init.Boot.Mem_Replace_Process_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: file replace test: PASS" & NL);
         else
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: file replace test: FAIL" & NL);
         end if;

         if not Init.Self_Tests.Run
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Commands        => Commands_Cap,
            Clock           => Clock_Cap,
            Screen          => Screen_Cap,
            Create_Signal   => Rose.Init_Capabilities.Create_Signal_Cap,
            Cap_Sets        => Cap_Sets_Cap,
            Replace_Process => Init.Boot.Mem_Replace_Process_Cap,
            Timer           => Init.Boot.Timer_Interface_Cap,
            Remote_Hosts    => Network_Hosts_Cap,
            Network_Status  => Network_Status_Cap,
            Resolver        => Network_Resolver_Cap,
            Http            => Http_Cap,
            Leander_Library => Leander_Library,
            Tests_Library   => Tests_Library,
            User_Layers     => Init.Users.Package_Layers)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: self tests failed" & NL);
         end if;
         if Leander_Library /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Leander_Library);
         end if;
         if Tests_Library /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Tests_Library);
         end if;

         --  A persistent holder of a user server that init replaces, which
         --  checks the user after a restore (#831). It comes after the self
         --  tests, which come close to the kernel's 64 processes, since it
         --  keeps four: itself, the home directory, its file and the user
         --  server.

         if Init.Self_Tests.Replace_Held_User
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Commands        => Commands_Cap,
            Cap_Sets        => Cap_Sets_Cap,
            Replace_Process => Init.Boot.Mem_Replace_Process_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: user replace test: PASS" & NL);
         else
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: user replace test: FAIL" & NL);
         end if;

         --  A persistent holder of a cap set, which checks the set after a
         --  restore (#825, #1310). Like hold_home, it comes after the self
         --  tests, since it keeps a process.

         if not Init.Self_Tests.Start_Cap_Set_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Commands        => Commands_Cap,
            Cap_Sets        => Cap_Sets_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_cap_set did not start" & NL);
         end if;

         --  A persistent holder of 2,000 caps, which checks them after a
         --  restore (#1924).

         if not Init.Self_Tests.Start_Caps_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_caps did not start" & NL);
         end if;

         --  A persistent holder of a timer, which says after a restore
         --  that its timer fired (#1378).

         if not Init.Self_Tests.Start_Timer_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Signal   => Rose.Init_Capabilities.Create_Signal_Cap,
            Timer           => Init.Boot.Timer_Interface_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_timer did not start" & NL);
         end if;

         --  A persistent holder of a suspended probe, which checks after
         --  a restore that the probe is still suspended (ADR 0006,
         --  section 3; #1074).

         if not Init.Self_Tests.Start_Suspended_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_suspended did not start" & NL);
         end if;

         --  A persistent holder of a probe's pausable call, which checks
         --  after a restore that the probe heard of it while the call
         --  waited (ADR 0006, section 5; #2482).

         if not Init.Self_Tests.Start_Paused_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_paused did not start" & NL);
         end if;

         --  Accounts, which a command's processes and the servers that
         --  serve them are charged to (ADR 0081; #2365).

         if not Init.Self_Tests.Accounting_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: accounting test failed" & NL);
         end if;

         --  Trace flags, set while the system runs (ADR 0083; #2426).

         if not Init.Self_Tests.Trace_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: trace test failed" & NL);
         end if;

         --  A persistent holder of bytes from the random driver, which
         --  says after a restore whether the driver refused to read until
         --  it was seeded again, and whether its bytes differ (#1877).

         if not Init.Self_Tests.Start_Random_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Signal   => Rose.Init_Capabilities.Create_Signal_Cap,
            Random          => Random_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_random did not start" & NL);
         end if;

         --  A persistent holder of two open calls, one to a persistent
         --  server and one to a transient one, which checks after a
         --  restore that the first goes on and the second ends with
         --  Restarted (#1068).

         if not Init.Self_Tests.Start_Open_Call_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: hold_open_calls did not start" & NL);
         end if;

         --  A persistent holder of three threads of Rose.Threads, which
         --  checks after a restore that they carry on (#1069).

         if not Init.Self_Tests.Start_Thread_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Signal   => Rose.Init_Capabilities.Create_Signal_Cap,
            Timer           => Init.Boot.Timer_Interface_Cap,
            Clock           => Clock_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_threads did not start" & NL);
         end if;

         --  A persistent holder of two Ada tasks, which checks after a
         --  restore that they carry on (#363).

         if not Init.Self_Tests.Start_Task_Holder
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Signal   => Rose.Init_Capabilities.Create_Signal_Cap,
            Timer           => Init.Boot.Timer_Interface_Cap,
            Clock           => Clock_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: hold_tasks did not start" & NL);
         end if;

         --  The read-only interfaces of mem and the store, for the
         --  observe server (ADR 0054), once the holders have banks.

         if not Init.Self_Tests.Observer_Sources_Test
           (Standard_Output => Console_Stream_Cap,
            Mem_Observer    => Init.Boot.Mem_Observer_Cap,
            Store_Observer  => Init.Boot.Store_Observer_Cap,
            Log_Observer    => Init.Boot.Log_Observer_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: observer sources test failed" & NL);
         end if;

         --  The observe server's totals (ADR 0054, section 6).

         if not Init.Self_Tests.Statistics_Test
           (Standard_Output => Console_Stream_Cap,
            Statistics      => Statistics_Cap,
            Checkpointer    => Init.Boot.Checkpointer_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: statistics test failed" & NL);
         end if;

         --  The time zones, by name (ADR 0079, section 4; #2156).

         if not Init.Self_Tests.Zones_Test
           (Standard_Output => Console_Stream_Cap,
            Zones           => Zones_Cap,
            Admin           => Zones_Admin_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: zones test failed" & NL);
         end if;

         --  The system's packages (ADR 0077, section 2; #2192, #2193).

         Run_Packages_Tests
           (Find_Cap, Create_Endpoint_Cap, Console_Stream_Cap, Commands_Cap);

         --  An observer sees only its bank's scope (ADR 0054, section 1).

         if not Init.Self_Tests.Observer_Test
           (Find_Cap        => Find_Cap,
            Standard_Output => Console_Stream_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Storage         => Storage_Cap,
            Observing       => Observing_Cap)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: observer test failed" & NL);
         end if;
      end Run_Install_Tests;

      ---------------------
      -- Take_Checkpoint --
      ---------------------

      function Take_Checkpoint return Boolean is
      begin
         for Attempt in 1 .. 5 loop
            declare
               Params : aliased Rose.Invocation.Invocation_Record;
            begin
               Rose.System_Calls.Initialize_Send
                 (Params, Init.Boot.Checkpointer_Cap);
               Rose.System_Calls.Receive_Words (Params, 1);
               Rose.System_Calls.Invoke_Capability (Params);
               if not Params.Control.Flags (Rose.Invocation.Error)
                 and then Params.Control.Flags (Rose.Invocation.Send_Words)
                 and then Params.Data (0) = 1
               then
                  return True;
               end if;
            end;
            Wait (1000);
         end loop;

         Init.Calls.Send_String
           (Console_Stream_Cap, "init: no checkpoint; not restarting" & NL);
         return False;
      end Take_Checkpoint;

   begin

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Rescind_Cap     => Rescind_Cap);

      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Last);

      Init.Calls.Send (Reserve_Cap, (16#0000_1000#, 16#0009_F000#));

      --  The boot servers, up to the restore server, which restores a
      --  checkpoint, or on the install media, installs a new system.

      Init.Boot.Start (Install);
      Init.Boot.Launch_Boot_Servers;

      declare
         Params : Rose.Invocation.Invocation_Record renames Install_Params;
         Reply  : Rose.Invocation.Invocation_Record renames Install_Reply;
         Install_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
         Add_Cap     : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
         Do_Exec     : Boolean := True;
         Do_Command  : Boolean := True;
         Set_Output_Cap : Rose.Capabilities.Capability :=
                            Rose.Capabilities.Null_Capability;

         function Installs (Name : String) return Boolean;
         --  True if Params asks to install the program called Name.

         --------------
         -- Installs --
         --------------

         function Installs (Name : String) return Boolean is
            use System.Storage_Elements;
            Buffer : Storage_Array (1 .. Params.Buffer_Length);
            pragma Import (Ada, Buffer);
            for Buffer'Address use Params.Buffer_Address;
         begin
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else Buffer'Length /= Name'Length
            then
               return False;
            end if;

            for I in Name'Range loop
               if Character'Val
                 (Buffer (Storage_Offset (I - Name'First + 1)))
                 /= Name (I)
               then
                  return False;
               end if;
            end loop;

            return True;
         end Installs;

      begin
         loop
            Rose.System_Calls.Initialize_Receive (Params, Install_Receiver);
            Rose.System_Calls.Receive_Caps (Params, 4);
            Rose.System_Calls.Receive_Words (Params, 3);
            Rose.System_Calls.Receive_Buffer (Params, 4096);
            Rose.System_Calls.Invoke_Capability (Params);
            --  The restore server's last message has no caps.  Its first
            --  data word is 1 if it restored a checkpoint, and 2 if it
            --  did, and updated hd0's boot set too, and 3 if there was a
            --  checkpoint that it couldn't restore.  The restore init
            --  installs nothing, so that is the only message it takes.

            if not Install
              or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
            then
               Restored := Params.Control.Flags (Rose.Invocation.Send_Words)
                 and then Params.Data (0) in 1 .. 2;
               Updated := Restored and then Params.Data (0) = 2;
               Restore_Failed :=
                 Params.Control.Flags (Rose.Invocation.Send_Words)
                 and then Params.Data (0) = 3;
               Restore_Reply_Cap := Params.Reply_Cap;
               exit;
            end if;

            Rose.System_Calls.Initialize_Reply (Reply, Params.Reply_Cap);

            if Do_Exec then
               Do_Exec := False;

               --  The system bank is made only now, when a new system is
               --  installed. On the update boot the install media restores
               --  a checkpoint instead, and a bank made before the restore
               --  would take the number of the checkpoint's own system
               --  bank (#873).

               Init.Grants.System_Bank
                 (Storage_Cap, System_Bank_Cap, Reserve_Bank_Cap);

               declare
                  Exec_Cap : constant Rose.Capabilities.Capability :=
                               Init.Installer.Install_Exec_Library
                                 (Bank_Cap        => System_Bank_Cap,
                                  Reserve_Cap     => Reserve_Bank_Cap,
                                  Launch_Cap      => Launch_Elf_Cap,
                                  Launch_Command_Cap =>
                                    Launch_Command_Elf_Cap,
                                  Trace_Cap       => Trace_Cap,
                                  Cap_Stream      => Params.Caps (0),
                                  Standard_Output => Console_Interface_Cap,
                                  Binary_Stream   => Params.Caps (1),
                                  Binary_Length   => Params.Data (0));
                  Caps     : Init.Calls.Array_Of_Capabilities (1 .. 5);
                  Public_Cap : constant Rose.Capabilities.Capability :=
                                 Get_Public_Interface_From_Process (Exec_Cap);
               begin
                  Install_Cap := Null_Capability;

                  if Public_Cap = Null_Capability then
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "unable to find exec interface" & NL);
                  else
                     Init.Calls.Open_Interface (Public_Cap, Exec_Ids, Caps);
                     Exec_Interface_Cap := Public_Cap;
                     Install_Cap := Caps (1);
                     Set_Output_Cap := Caps (2);
                     Exec_Update_Cap := Caps (3);
                     Exec_Retire_Cap := Caps (4);
                     Exec_Update_In_Bank_Cap := Caps (5);
                  end if;
               end;

            elsif Do_Command and then Installs ("command") then
               Do_Command := False;

               declare
                  Command_Cap : constant Rose.Capabilities.Capability :=
                                  Init.Installer.Install_Command_Library
                                    (Bank_Cap        => System_Bank_Cap,
                                     Reserve_Cap     => Reserve_Bank_Cap,
                                     Launch_Cap      => Launch_Elf_Cap,
                                     Cap_Stream      => Params.Caps (0),
                                     Standard_Output => Console_Interface_Cap,
                                     Binary_Stream   => Params.Caps (1),
                                     Binary_Length   => Params.Data (0));
                  Public_Cap : constant Rose.Capabilities.Capability :=
                                  Get_Public_Interface_From_Process
                                    (Command_Cap);
               begin
                  Bind_Command_Registry
                    (Public_Cap, Console_Stream_Cap,
                     Find_Cap, Add_Cap, Commands_Cap);
               end;
            elsif Params.Data (1) = 99 then
               Console_Lock_Cap := Params.Caps (0);
               Console_Input_Stream_Cap := Params.Caps (1);
               Console_Terminal_Cap := Params.Caps (2);
               Session_Console_Cap := Params.Caps (3);
               if Console_Input_Stream_Cap = Null_Capability then
                  Init.Calls.Send_String
                    (Console_Stream_Cap,
                     "did not receive input stream cap" & NL);
               else
                  Init.Calls.Send_String
                    (Console_Stream_Cap, "received input stream cap" & NL);
               end if;
            elsif Params.Data (1) = 94 then

               --  Replaceable_test's image again, for the test of exec's
               --  Update: a retired version's launch caps launch the
               --  newest version (#902). It runs now, because
               --  restore-install releases the reader once this replies.

               case Init.Self_Tests.Exec_Forward_Test
                 (Update_Cap    => Exec_Update_Cap,
                  Binary_Stream => Params.Caps (0),
                  Old_Launch    => Forward_Launch_Cap,
                  Install_Cap   => Console_Stream_Cap)
               is
                  when Init.Self_Tests.Passed =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: PASS" & NL);
                  when Init.Self_Tests.No_Update_Cap =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: FAIL: no Update cap" & NL);
                  when Init.Self_Tests.Nothing_From_Restore =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: FAIL: nothing from restore"
                        & NL);
                  when Init.Self_Tests.Update_Failed =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: FAIL: Update failed" & NL);
                  when Init.Self_Tests.No_Test_Bank =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: FAIL: no test bank" & NL);
                  when Init.Self_Tests.Launch_Failed =>
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec forward test: FAIL: the launch through"
                        & " the old cap failed" & NL);
               end case;
            elsif Params.Data (1) = 90 then

               --  Replaceable_test's image again, for the test of exec's
               --  Retire (#2075). Restore-install releases the reader once
               --  this replies.

               if Init.Self_Tests.Exec_Retire_Test
                 (Update_Cap      => Exec_Update_Cap,
                  Retire_Cap      => Exec_Retire_Cap,
                  Binary_Stream   => Params.Caps (0),
                  Standard_Output => Console_Stream_Cap)
               then
                  Init.Calls.Send_String
                    (Console_Stream_Cap,
                     "init: exec retire test: PASS" & NL);
               end if;
            elsif Params.Data (1) = 89 then

               --  Replaceable_test's image again, for step Data (2), 1
               --  or 2, of the test of exec's Update_In_Bank (#2076).
               --  Restore-install releases the reader once this replies.

               Exec_Bank_Step
                 (Binary_Stream   => Params.Caps (0),
                  Binary_Length   => Params.Data (0),
                  Step            => Params.Data (2),
                  Standard_Output => Console_Stream_Cap);
            elsif Params.Data (1) = 93 then

               --  Step Data (2), from 1 to 5, of the test of exec's
               --  Update copying an installed image's matching pages
               --  (#1110). Cap 0 reads that step's image, which
               --  restore-install releases once this replies.

               declare
                  Step   : constant Rose.Words.Word := Params.Data (2);
                  Result : constant Init.Self_Tests.Forward_Result :=
                    Init.Self_Tests.Exec_Copy_Test
                      (Update_Cap    => Exec_Update_Cap,
                       Binary_Stream => Params.Caps (0));
               begin
                  case Result is
                     when Init.Self_Tests.Passed =>
                        null;
                     when Init.Self_Tests.No_Update_Cap =>
                        Copy_Test_Failed := True;
                        Init.Calls.Send_String
                          (Console_Stream_Cap,
                           "init: exec copy test: FAIL: no Update cap"
                           & NL);
                     when Init.Self_Tests.Nothing_From_Restore =>
                        Copy_Test_Failed := True;
                        Init.Calls.Send_String
                          (Console_Stream_Cap,
                           "init: exec copy test: FAIL: nothing from"
                           & " restore" & NL);
                     when others =>
                        Copy_Test_Failed := True;
                        Init.Calls.Send_String
                          (Console_Stream_Cap,
                           "init: exec copy test: FAIL: update "
                           & Character'Val
                               (Character'Pos ('0') + Natural (Step mod 10))
                           & " failed" & NL);
                  end case;

                  if Step = 5 and then not Copy_Test_Failed then
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: exec copy test: PASS" & NL);
                  end if;
               end;
            elsif Params.Data (1) = Copy_Action then

               --  A file for the library (ADR 0050). Restore gets no caps
               --  back. The kinds, which the install list saves before
               --  any library file, are started first, so that every
               --  library directory has the kind table (#2162).

               if not Kinds_Tried then
                  Kinds_Tried := True;
                  Init.Users.Start_Kinds
                    (Find_Cap        => Find_Cap,
                     Create_Endpoint => Create_Endpoint_Cap,
                     Cap_Sets        => Cap_Sets_Cap,
                     Table           => Kinds_Cap);
                  Init.Library.Set_Kinds (Kinds_Cap);
               end if;

               if not Init.Library.Copy_File
                 (Find_Cap        => Find_Cap,
                  Create_Endpoint => Create_Endpoint_Cap,
                  Cap_Sets        => Cap_Sets_Cap,
                  Console         => Console_Stream_Cap,
                  Message         => Params,
                  Zip_Archive     =>
                    (Params.Data (2) / Zip_Archive_Flag) mod 2 = 1)
               then
                  Rose.System_Calls.Send_Error
                    (Reply, Rose.Invocation.Request_Error);
               end if;
            elsif Params.Data (1) = Install_Package_Action then

               --  A package's archive (ADR 0077, section 8; #2079), which
               --  the packages server installs for the system's layer.
               --  Restore gets no caps back.

               Install_Package_Step
                 (Find_Cap, Cap_Sets_Cap, Commands_Cap, Kinds_Tried,
                  Kinds_Cap);
            elsif Params.Data (1) = 96 then

               --  The screen driver is running, and cap 0 is its surface.

               Screen_Cap := Params.Caps (0);
            elsif Params.Data (1) = 92 then

               --  net is running. Cap 0 is its Remote_Hosts interface,
               --  cap 1 its Status (#297), and cap 2, if there is one,
               --  its Local_Ports (#1441).

               Network_Hosts_Cap := Params.Caps (0);
               Network_Status_Cap := Params.Caps (1);
               if Rose.Invocation.Sent_Cap_Count (Params) > 2 then
                  Network_Ports_Cap := Params.Caps (2);
               end if;
            elsif Params.Data (1) = 91 then

               --  dns is running. Cap 0 is its Resolver (#300).

               Network_Resolver_Cap := Params.Caps (0);
            elsif Params.Data (1) = 97 then

               --  The clock is running. Its Clock_Admin interface is cap
               --  0, its Clock interface cap 1, and its Clock_Sync, if
               --  there is one, cap 2 (#1884).

               Clock_Admin_Cap := Params.Caps (0);
               Clock_Cap := Params.Caps (1);
               if Rose.Invocation.Sent_Cap_Count (Params) > 2 then
                  Clock_Sync_Cap := Params.Caps (2);
               end if;

               --  Every directory init launches from now on, and auth's
               --  home directories, have the clock for their times (ADR
               --  0053, section 4).

               Init.Library.Set_Clock (Clock_Cap);
            elsif Params.Data (1) = 101 then

               --  random is running, and cap 0 is its Entropy.Random
               --  (ADR 0016; #1874), and cap 1 its Entropy.Sink
               --  (#1875).

               Random_Cap := Params.Caps (0);
               Sink_Cap := Params.Caps (1);
            elsif Params.Data (1) = 95 then

               --  The userland cap set server is running, and cap 0 is
               --  its Constructor interface (#825).

               Cap_Sets_Cap := Params.Caps (0);
            elsif Params.Data (1) = 98 then

               --  The persistent console is running.  The boot console
               --  sends what it is given on to it, and it is the
               --  standard output of everything installed from now on.

               Console_Interface_Cap := Params.Caps (0);

               declare
                  Caps : Init.Calls.Array_Of_Capabilities (1 .. 1);

                  procedure Send_Console (To : Rose.Capabilities.Capability);

                  ------------------
                  -- Send_Console --
                  ------------------

                  procedure Send_Console
                    (To : Rose.Capabilities.Capability)
                  is
                     Call_Params : aliased Rose.Invocation.Invocation_Record;
                  begin
                     Rose.System_Calls.Initialize_Send (Call_Params, To);
                     Rose.System_Calls.Send_Cap
                       (Call_Params, Console_Interface_Cap);
                     Rose.System_Calls.Invoke_Capability (Call_Params);
                  end Send_Console;

               begin
                  --  The console's cap is its Writer interface.

                  Init.Calls.Open_Interface
                    (Console_Interface_Cap, Writer_Ids, Caps);
                  Console_Stream_Cap := Caps (1);
                  Init.Calls.Set_Console (Console_Stream_Cap);
                  Send_Console (Console_Redirect_Cap);
                  Send_Console (Set_Output_Cap);
               end;
            elsif (Params.Data (2) / Requires_Framebuffer_Flag) mod 2 = 1
              and then not Init.Grants.Has_Framebuffer
            then

               --  The screen driver, and there is no framebuffer. It isn't
               --  installed, and restore gets no caps (#582).

               null;
            elsif (Params.Data (2) / Requires_No_Framebuffer_Flag) mod 2 = 1
              and then Init.Grants.Has_Framebuffer
            then

               --  The console on the VGA page, and the console is on the
               --  screen's surface instead (#653).

               null;
            else

               declare
                  --  What the program requires, after its own caps: none,
                  --  or one, or two for net (the card and the console,
                  --  #296). A null cap before the last keeps its slot, so
                  --  that the program finds the last where it expects it.

                  Sent       : constant Natural :=
                    Rose.Invocation.Sent_Cap_Count (Params);
                  Extra_Caps : constant
                    Init.Calls.Array_Of_Capabilities (1 .. 2)
                    := (1 => (if Sent > 2 then Params.Caps (2)
                              else Null_Capability),
                        2 => (if Sent > 3 then Params.Caps (3)
                              else Null_Capability));
                  Last_Cap   : constant Natural
                    := (if Extra_Caps (2) /= Null_Capability then 2
                        elsif Extra_Caps (1) /= Null_Capability then 1
                        else 0);
                  Name       : String (1 .. 64);
                  Name_Last  : Natural := 0;
                  Launch     : Capability;
                  Buffer     : System.Storage_Elements.Storage_Array
                    (1 .. 4096);
                  pragma Import (Ada, Buffer);
                  for Buffer'Address use Params.Buffer_Address;
               begin

                  for I in 1 .. Params.Buffer_Length loop
                     Name_Last := Name_Last + 1;
                     Name (Name_Last) :=
                       Character'Val (Buffer (I));
                  end loop;

                  Launch :=
                    Init.Installer.Install_Executable
                      (Install_Cap   => Install_Cap,
                       Cap_Stream    => Params.Caps (0),
                       Binary_Stream => Params.Caps (1),
                       Binary_Length => Params.Data (0),
                       Name          => Name (1 .. Name_Last),
                       Is_Driver     =>
                         (Params.Data (2) / Is_Driver_Flag) mod 2 = 1,
                       Extra_Caps    => Extra_Caps (1 .. Last_Cap));

                  Wait (1000);

                  --  Launch is the program's Launch interface. Restore
                  --  launches drivers itself, through the interface's
                  --  Launch cap, and saves commands with the interface.
                  --  It is null if exec could not install the program,
                  --  and then restore gets an error.

                  if Launch = Null_Capability then
                     Init.Calls.Send_String
                       (Console_Stream_Cap,
                        "init: cannot install " & Name (1 .. Name_Last)
                        & NL);
                     Rose.System_Calls.Send_Error
                       (Reply, Rose.Invocation.Request_Error);
                  elsif Params.Data (1) = 0 then

                     --  The interface's Launch cap, and the interface,
                     --  whose Launch_Command launches a command that the
                     --  install launches (#1094).

                     declare
                        Launch_Caps : Init.Calls.Array_Of_Capabilities
                          (1 .. 1);
                     begin
                        Init.Calls.Open_Interface
                          (Launch, Launch_Ids, Launch_Caps);
                        Rose.System_Calls.Send_Cap (Reply, Launch_Caps (1));
                        Rose.System_Calls.Send_Cap (Reply, Launch);
                     end;
                  elsif Params.Data (1) = 1 then
                     Rose.System_Calls.Send_Cap (Reply, Add_Cap);
                     Rose.System_Calls.Send_Cap (Reply, Launch);
                     if Name (1 .. Name_Last) = "replaceable_test" then
                        Forward_Launch_Cap := Launch;
                     end if;
                  else
                     Init.Calls.Send_String
                       (Console_Stream_Cap, "init: bad action");
                  end if;
               end;
            end if;

            Rose.System_Calls.Invoke_Capability (Reply);
         end loop;
      end;

      --  The restore init doesn't install.  If there was no checkpoint to
      --  restore, the system stays as it is, with this message on the
      --  screen (#373). If there was one, and it couldn't be restored,
      --  the system is still on the disk: the install media would only
      --  refuse it too, and installing over it needs the entry that
      --  erases hd0 (#1924).

      if not Install and then not Restored then
         if Restore_Failed then
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: the system on this disk can't be restored, and is "
               & "unchanged; restore said why above" & NL);
         else
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: no system on this disk; boot the install media" & NL);
         end if;
         Init.Boot_Steps.End_Boot_Cap_Sets;
         Init.Calls.Send (Exit_Cap);
         return;
      end if;

      Init.Boot.Launch_Checkpoint;

      --  After a restore, the programs that would be launched below are
      --  running already, as they were at the checkpoint.

      if Restored then

         --  The checkpoint server was the last boot module (#826).

         Init.Boot_Steps.End_Boot_Cap_Sets;

         Init.Calls.Send_String
           (Console_Stream_Cap,
            "init: restored from a checkpoint; exiting" & NL);

         --  The restored console redraws the screen as it was at the
         --  checkpoint, so the boot console stops writing to it.

         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Console_Redirect_Cap);
            Rose.System_Calls.Invoke_Capability (Params);
         end;

         --  The restore server lets the restored processes run when
         --  this reply arrives, now that the boot modules are started.

         declare
            Reply : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Reply (Reply, Restore_Reply_Cap);
            Rose.System_Calls.Invoke_Capability (Reply);
         end;

         --  After an update, restart from hd0 once a checkpoint is in
         --  the log, as an install does, so that the machine boots the
         --  new set from hd0 (#828).

         if Updated then

            --  restore-install installs the commands again in the
            --  restored exec once the processes run, and then sends its
            --  second message (#829). The checkpoint waits for it.

            declare
               Params : aliased Rose.Invocation.Invocation_Record;
               Reply  : aliased Rose.Invocation.Invocation_Record;
            begin
               Rose.System_Calls.Initialize_Receive
                 (Params, Install_Receiver);
               Rose.System_Calls.Receive_Words (Params, 1);
               Rose.System_Calls.Invoke_Capability (Params);
               Rose.System_Calls.Initialize_Reply (Reply, Params.Reply_Cap);
               Rose.System_Calls.Invoke_Capability (Reply);
            end;

            Init.Calls.Send_String
              (Console_Stream_Cap, "update complete; restarting from hd0"
               & NL);
            if Take_Checkpoint then
               Wait (3000);
               Init.Calls.Send (Restart_Cap);
            end if;
         end if;

         Init.Calls.Send (Exit_Cap);
         return;
      end if;

      Init.Calls.Send_String
        (Console_Stream_Cap,
         "completed initial install" & NL);

      if Find_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to find 'find'" & NL);
      end if;

      if Cap_Sets_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: no cap set server" & NL);
      end if;

      if Clock_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: no clock" & NL);
      end if;

      --  The http scheme's process (ADR 0057, section 3), before the
      --  self tests, which test it.

      Init.Users.Start_Http
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Cap_Sets        => Cap_Sets_Cap,
         Random          => Random_Cap,
         Clock           => Clock_Cap,
         Http            => Http_Cap);
      if Http_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start http" & NL);
      end if;

      --  The time zones (ADR 0079, section 4), before the self tests,
      --  which test them. zones reads the library, which the install has
      --  copied, and writes the system's zone in its rose/core/settings
      --  (section 8).

      Init.Users.Start_Zones
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Cap_Sets        => Cap_Sets_Cap,
         Settings        =>
           Init.Library.Writable_Package_Directory
             (Find_Cap        => Find_Cap,
              Create_Endpoint => Create_Endpoint_Cap,
              Cap_Sets        => Cap_Sets_Cap,
              Path            => "rose/core/settings"),
         Zones           => Zones_Cap,
         Admin           => Zones_Admin_Cap);
      if Zones_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start zones" & NL);
      end if;

      --  The USB sticks' file systems (ADR 0078), after zones, which
      --  gives it the system's zone, in which it reads the sticks' times
      --  (ADR 0079, section 7; #2160).

      Init.Users.Start_Media
        (Find_Cap => Find_Cap,
         Clock    => Clock_Cap,
         Zones    => Zones_Cap,
         Root     => Media_Cap);
      if Media_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start media" & NL);
      end if;

      --  The NTP client (ADR 0072, #1884), which keeps the clock set from
      --  the network. It alone gets the clock's Clock_Sync, and init
      --  keeps no copy (section 3). It keeps the administrator's list of
      --  servers in the library's rose/core/settings, as zones keeps the
      --  system's zone (#1885).

      Init.Users.Start_NTP
        (Find_Cap   => Find_Cap,
         Cap_Sets   => Cap_Sets_Cap,
         Random     => Random_Cap,
         Hosts      => Network_Hosts_Cap,
         Status     => Network_Status_Cap,
         Resolver   => Network_Resolver_Cap,
         Clock_Sync => Clock_Sync_Cap,
         Settings   =>
           Init.Library.Writable_Package_Directory
             (Find_Cap        => Find_Cap,
              Create_Endpoint => Create_Endpoint_Cap,
              Cap_Sets        => Cap_Sets_Cap,
              Path            => "rose/core/settings"),
         Admin      => Servers_Admin_Cap);
      if Clock_Sync_Cap /= Null_Capability then
         Rose.System_Calls.Delete_Cap (Clock_Sync_Cap);
         Clock_Sync_Cap := Null_Capability;
      end if;
      if Servers_Admin_Cap = Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start ntp" & NL);
      end if;

      --  The table of the kinds of file, which the packages server's
      --  archives, the system directory and every home directory are
      --  given, so that they can create record files (ADR 0047, #1157)
      --  and archives (#2193). An install that copied a library file
      --  started it already, before the first (#2162).

      if not Kinds_Tried then
         Kinds_Tried := True;
         Init.Users.Start_Kinds
           (Find_Cap        => Find_Cap,
            Create_Endpoint => Create_Endpoint_Cap,
            Cap_Sets        => Cap_Sets_Cap,
            Table           => Kinds_Cap);
         Init.Library.Set_Kinds (Kinds_Cap);
      end if;
      if Kinds_Cap = Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start kinds" & NL);
      end if;

      --  The packages server (ADR 0077, section 2), before the self
      --  tests, which test it, and the rights broker, which holds its
      --  Packages.Maintenance, with the library's Linking_Directory.

      Start_Packages_Step
        (Find_Cap, Create_Endpoint_Cap, Cap_Sets_Cap, Console_Stream_Cap,
         Commands_Cap, Kinds_Cap);

      --  The observe server (ADR 0054, section 6), which alone gets the
      --  kernel's Process_Readings and Process_Caps caps and the observer
      --  interfaces of mem, the store and the log server, before the self
      --  tests, which test it.

      Init.Users.Start_Observe
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Cap_Sets        => Cap_Sets_Cap,
         Mem_Observer    => Init.Boot.Mem_Observer_Cap,
         Store_Observer  => Init.Boot.Store_Observer_Cap,
         Log_Observer    => Init.Boot.Log_Observer_Cap,
         Statistics      => Statistics_Cap,
         Observing       => Observing_Cap);
      if Statistics_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start observe" & NL);
      end if;

      --  A test install, with self-tests on the kernel's command line,
      --  runs the tests and starts the persistent holders that the boot
      --  tests check after a restore. Any other install leaves them out,
      --  and restore-install hasn't installed their programs (#1009).

      if Test_Install then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: a test install" & NL);
         Run_Install_Tests;
      end if;

      --  The auth server, which keeps the users and their passwords
      --  (#455), and gives each home directory the table of kinds.

      Init.Users.Start_Auth
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Commands        => Commands_Cap,
         Cap_Sets        => Cap_Sets_Cap,
         Clock           => Clock_Cap,
         Kinds           => Kinds_Cap,
         Auth            => Auth_Cap,
         Admin           => Auth_Admin_Cap,
         Control         => Auth_Control);
      if Auth_Cap = Null_Capability
        or else Auth_Admin_Cap = Null_Capability
      then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start auth" & NL);
      end if;

      --  The rights broker, which holds the clock's Clock_Admin
      --  interface, an observer of every process, net's Local_Ports, the
      --  system's packages, zones's Zones_Admin and ntp's
      --  Time_Servers_Admin, and decides who may have them (ADR 0021, ADR
      --  0054, #1441, ADR 0077, ADR 0079, ADR 0072).
      --  Init hands them over, and keeps no copy, but for Zones_Admin,
      --  which it keeps until it has asked for the system's zone.

      Init.Users.Start_Rights
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Console         => Console_Stream_Cap,
         Clock_Admin     => Clock_Admin_Cap,
         Storage         => Storage_Cap,
         Observing       => Observing_Cap,
         Local_Ports     => Network_Ports_Cap,
         Packages        => Packages_Cap,
         Zones_Admin     => Zones_Admin_Cap,
         Servers_Admin   => Servers_Admin_Cap,
         Rights          => Rights_Cap,
         Admin           => Rights_Admin_Cap);
      if Rights_Cap = Null_Capability
        or else Rights_Admin_Cap = Null_Capability
      then
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: unable to start rights" & NL);
      end if;
      Rose.System_Calls.Delete_Cap (Clock_Admin_Cap);
      Clock_Admin_Cap := Null_Capability;
      if Servers_Admin_Cap /= Null_Capability then
         Rose.System_Calls.Delete_Cap (Servers_Admin_Cap);
         Servers_Admin_Cap := Null_Capability;
      end if;
      if Network_Ports_Cap /= Null_Capability then
         Rose.System_Calls.Delete_Cap (Network_Ports_Cap);
         Network_Ports_Cap := Null_Capability;
      end if;
      if Packages_Cap /= Null_Capability then

         --  The user packages test, later, installs from the test
         --  install's package, whose library only the system's layer
         --  gives (#2336).

         if Test_Install then
            User_Tests_Cap :=
              Init.Packages.Library
                (Packages_Cap, Tests_Package, Tests_Major);
         end if;
         Rose.System_Calls.Delete_Cap (Packages_Cap);
         Packages_Cap := Null_Capability;
      end if;

      --  The system directory, with the null stream in it as null (ADR
      --  0035), and the library, with the files that restore gave init,
      --  or empty if there were none (ADR 0050). The supervisor gives it
      --  to petal, as a Fixed_Directory (ADR 0036).

      Init.Users.Create_System_Directory
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Cap_Sets        => Cap_Sets_Cap,
         Clock           => Clock_Cap,
         Kinds           => Kinds_Cap,
         Library         =>
           Init.Library.Library_Directory
             (Find_Cap        => Find_Cap,
              Create_Endpoint => Create_Endpoint_Cap,
              Cap_Sets        => Cap_Sets_Cap,
              Console         => Console_Stream_Cap),
         Media           => Media_Cap,
         Packages        => Archives_Cap,
         System          => System_Directory_Cap);
      if Archives_Cap /= Null_Capability then
         Rose.System_Calls.Delete_Cap (Archives_Cap);
         Archives_Cap := Null_Capability;
      end if;
      if System_Directory_Cap = Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap,
            "init: unable to create the system directory" & NL);
      end if;

      --  The commands go to the console on a surface, which finds the
      --  display server there by name at each Ctrl+Alt+D (#2080): the
      --  packages server's Commands.Lookup, which finds installed
      --  packages' commands as well as the registry's (#2078), or the
      --  registry if packages didn't start. A text-only install has none.

      Init.Library.Give_Commands
        (Surface_Console => Session_Console_Cap,
         Commands        => Init.Users.Find_Commands (Commands_Cap),
         Console         => Console_Stream_Cap);

      --  The display's default settings, which the library now has, go to
      --  the console on a surface, which gives them to trellis at each
      --  Ctrl+Alt+D (ADR 0051, section 4).

      Init.Library.Give_Display_Settings
        (Surface_Console => Session_Console_Cap,
         Console         => Console_Stream_Cap);

      --  The system directory goes to the console too, which binds
      --  trellis's library role from its library entry at each
      --  Ctrl+Alt+D, whether or not anyone is signed in (ADR 0062, #1523).
      --  With the registry, the settings and the system directory, the
      --  console moves onto the display server, if there is one, so that
      --  the sign-in
      --  after the install is on the display (ADR 0067, section 1): before
      --  the lock process and the supervisor are launched below.

      Init.Library.Give_System_Directory
        (Surface_Console => Session_Console_Cap,
         System          => System_Directory_Cap);

      --  The first user, with a home directory (ADR 0003), whose name and
      --  password the person installing types (#456). Init runs only on
      --  a fresh boot, so it is created once.

      Init.Users.Ask_First_User
        (Console       => Console_Terminal_Cap,
         Output        => Console_Stream_Cap,
         Name          => First_User,
         Name_Last     => First_Last,
         Password      => First_Password,
         Password_Last => Password_Last);

      Init.Calls.Send_String
        (Console_Stream_Cap,
         "creating user " & First_User (1 .. First_Last) & NL);
      Init.Users.Create_First_User
        (Name     => First_User (1 .. First_Last),
         Password => First_Password (1 .. Password_Last),
         Admin    => Auth_Admin_Cap,
         User     => User_Cap,
         Home     => Home_Cap);
      if User_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console_Stream_Cap,
            "init: unable to create user " & First_User (1 .. First_Last)
            & NL);
      elsif Init.Users.Check_Login
          (Auth_Cap, First_User (1 .. First_Last),
           First_Password (1 .. Password_Last))
        and then not Init.Users.Check_Login
          (Auth_Cap, First_User (1 .. First_Last),
           First_Password (1 .. Password_Last) & "x")
      then
         Init.Calls.Send_String
           (Console_Stream_Cap, "auth: login checked" & NL);
      else
         Init.Calls.Send_String
           (Console_Stream_Cap, "init: login check failed" & NL);
      end if;

      --  The system's zone, which the person installing names, as they
      --  named the first user (ADR 0079, section 8; #2161).

      Init.Users.Ask_Zone
        (Console => Console_Terminal_Cap,
         Output  => Console_Stream_Cap,
         Zones   => Zones_Cap,
         Admin   => Zones_Admin_Cap);
      Zones_Admin_Cap := Null_Capability;

      --  Replace auth with a new version, as an update does (ADR 0031,
      --  #831). The new version has the first user, and the caps that
      --  init and login hold reach it, so the login is checked again
      --  through the same Auth cap, and the restored system's login,
      --  which the boot test makes, checks it after a restore.

      if Test_Install and then User_Cap /= Null_Capability then
         if Init.Self_Tests.Replace_Auth
             (Find_Cap        => Find_Cap,
              Replace_Process => Init.Boot.Mem_Replace_Process_Cap,
              Control         => Auth_Control)
           and then Init.Users.Check_Login
             (Auth_Cap, First_User (1 .. First_Last),
              First_Password (1 .. Password_Last))
           and then not Init.Users.Check_Login
             (Auth_Cap, First_User (1 .. First_Last),
              First_Password (1 .. Password_Last) & "x")
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: auth replace test: PASS" & NL);
         else
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: auth replace test: FAIL" & NL);
         end if;
      end if;
      if Auth_Control /= Null_Capability then
         Rose.System_Calls.Delete_Cap (Auth_Control);
         Auth_Control := Null_Capability;
      end if;

      --  The first user's own packages (ADR 0077, section 3; #2083).

      if Test_Install and then User_Cap /= Null_Capability then
         Run_User_Packages_Test (Console_Stream_Cap, User_Cap);
      end if;

      --  The first user may have every category of authority, under sudo
      --  (ADR 0021). Every later user starts with none. Check that the
      --  broker has it: it refuses an ordinary request for the clock's
      --  admin role, or for the system's packages (ADR 0077, section 2),
      --  and grants each under sudo. Init needs the broker's
      --  Rights_Admin interface no more after that.

      if User_Cap /= Null_Capability then
         if not Init.Users.Allow
           (Rights_Admin_Cap, First_User (1 .. First_Last), "*",
            Init.Users.Mode_Elevate)
         then
            Init.Calls.Send_String
              (Console_Stream_Cap,
               "init: unable to set the policy of "
               & First_User (1 .. First_Last) & NL);
         elsif Init.Users.Check_Rights
           (Rights_Cap, User_Cap, "Clock_Admin_Service")
           and then Init.Users.Check_Rights
             (Rights_Cap, User_Cap, "System_Packages_Service")
         then
            Init.Calls.Send_String
              (Console_Stream_Cap, "rights: policy checked" & NL);
         else
            Init.Calls.Send_String
              (Console_Stream_Cap, "init: rights check failed" & NL);
         end if;
      end if;
      Rose.System_Calls.Delete_Cap (Rights_Admin_Cap);
      Rights_Admin_Cap := Null_Capability;

      --  The person installing has seen the install finish. The restart
      --  waits for them, and comes before login runs, which would read
      --  the console too (#456).

      Init.Users.Wait_For_Enter
        (Console => Console_Terminal_Cap,
         Output  => Console_Stream_Cap,
         Message => NL & "The system is installed. Press enter to reboot."
                    & NL);

      --  The console supervisor runs login, which asks for a user name
      --  and password, and then the user's session (#457, #526). It
      --  launches nothing until it is restored, so nothing reads the
      --  console before the restart (#512).

      --  The lock process holds the console's lock, and asks for the
      --  session's user's password at each restore (ADR 0018, #507). Once
      --  it has the lock, the console locks itself at every restore, so it
      --  is launched before the supervisor, which tells it about each
      --  session.

      Start_Console_Lock
        (Find_Cap, Create_Endpoint_Cap, Commands_Cap, Auth_Cap,
         System_Directory_Cap);

      Init.Calls.Send_String
        (Console_Stream_Cap, "launching the console supervisor" & NL);
      if not Init.Users.Start_Supervisor
        (Find_Cap        => Find_Cap,
         Console         => Console_Terminal_Cap,
         Create_Endpoint => Create_Endpoint_Cap,
         Rescind_Cap     => Rescind_Cap,
         Commands        => Commands_Cap,
         Timer           => Init.Boot.Timer_Interface_Cap,
         Clock           => Clock_Cap,
         Rights          => Rights_Cap,
         System          => System_Directory_Cap,
         Hosts           => Network_Hosts_Cap,
         Status          => Network_Status_Cap,
         Resolver        => Network_Resolver_Cap,
         Http            => Http_Cap,
         Statistics      => Statistics_Cap,
         Observing       => Observing_Cap,
         Zones           => Zones_Cap,
         Random          => Random_Cap,
         Sink            => Sink_Cap,
         Auth            => Auth_Cap,
         Sessions        => Session_Console_Cap,
         Lock            => Lock_Control,
         Control         => Supervisor_Control)
      then
         Init.Calls.Send_String
           (Console_Stream_Cap,
            "init: unable to launch the console supervisor" & NL);
      end if;

      --  The supervisor is the last launch. Init's derived capabilities
      --  are with hold_derived (#691), and hold_cap_set's set is with the
      --  userland cap set server (#825, #1310), which are persistent, so
      --  the first checkpoint has them.

      Init.Boot_Steps.End_Boot_Cap_Sets;

      --  The new system is complete.  Once its first checkpoint is in
      --  the log, restart, so that the machine boots it from hd0 (#413).
      --  The install media's GRUB menu boots hd0 when it has Rose.

      Init.Calls.Send_String
        (Console_Stream_Cap, "install complete; restarting from hd0" & NL);
      if Take_Checkpoint then
         Wait (3000);
         Init.Calls.Send (Restart_Cap);
      end if;

      --  Without a checkpoint there is no restart, and no restore to
      --  start the supervisor, so init starts it (#526).

      if Supervisor_Control /= Null_Capability then
         Init.Users.Start_Console (Supervisor_Control);
      end if;

      Init.Calls.Send_String
        (Console_Stream_Cap, "init: exiting" & NL);
      Init.Calls.Send (Exit_Cap);

   end Run_Init;

   ------------------------
   -- Run_Packages_Tests --
   ------------------------

   procedure Run_Packages_Tests
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Tests   : constant Rose.Capabilities.Capability :=
        Init.Packages.Library
          (Packages_Cap, Tests_Package, Tests_Major);
      Library : constant Rose.Capabilities.Capability :=
        Init.Library.Package_Directory ("");

      --  make-sources writes the settings of the boot tests' source
      --  fixture only for an ordinary build, which lists it alone: a
      --  nightly or release build lists no test source (#2448).

      Fixture : constant Rose.Capabilities.Capability :=
        Init.Library.Package_Directory
          ("rose/core/florist/settings/sources/fixture");
      Has_Fixture : constant Boolean :=
        Fixture /= Rose.Capabilities.Null_Capability;
   begin
      if Has_Fixture then
         Rose.System_Calls.Delete_Cap (Fixture);
      end if;

      if not Init.Self_Tests.Packages_Test
        (Standard_Output => Console,
         Packages        => Packages_Cap,
         Commands        => Commands,
         Tests           => Tests,
         Observer        =>
           Init.Users.Root_Observer (Init.Boot.Storage_Cap, Observing_Cap),
         Has_Fixture     => Has_Fixture)
      then
         Init.Calls.Send_String (Console, "init: packages test failed" & NL);
      end if;

      --  A persistent holder of the test package, which checks it after
      --  a restore, and then removes it.

      if not Init.Self_Tests.Start_Package_Holder
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint,
         Standard_Output => Console,
         Packages        => Packages_Cap,
         Archives        => Archives_Cap,
         Library         => Library)
      then
         Init.Calls.Send_String
           (Console, "init: hold_packages did not start" & NL);
      end if;

      for Cap of Rose.Capabilities.Capability_Array'(Tests, Library) loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;
   end Run_Packages_Tests;

   ----------------------------
   -- Run_User_Packages_Test --
   ----------------------------

   procedure Run_User_Packages_Test
     (Console : Rose.Capabilities.Capability;
      User    : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Tests : constant Rose.Capabilities.Capability := User_Tests_Cap;
   begin
      User_Tests_Cap := Rose.Capabilities.Null_Capability;
      if not Init.Self_Tests.User_Packages_Test
        (Standard_Output => Console,
         User_Layers     => Init.Users.Package_Layers,
         User            => User,
         Tests           => Tests)
      then
         Init.Calls.Send_String
           (Console, "init: user packages test failed" & NL);
      end if;
      if Tests /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Tests);
      end if;
   end Run_User_Packages_Test;

   ------------------------
   -- Start_Console_Lock --
   ------------------------

   procedure Start_Console_Lock
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Console_Lock_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Init.Calls.Send_String
        (Init.Boot.Console_Stream_Cap, "launching the console lock" & NL);
      if not Init.Users.Start_Lock
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint,
         Commands        => Commands,
         Timer           => Init.Boot.Timer_Interface_Cap,
         Console_Lock    => Console_Lock_Cap,
         Auth            => Auth,
         System          => System,
         Control         => Lock_Control)
      then
         Init.Calls.Send_String
           (Init.Boot.Console_Stream_Cap,
            "init: unable to launch the console lock" & NL);
      end if;
   end Start_Console_Lock;

   -------------------------
   -- Start_Packages_Step --
   -------------------------

   procedure Start_Packages_Step
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      Library : Rose.Capabilities.Capability;
      Admin   : Rose.Capabilities.Capability;
   begin
      if Packages_Cap /= Rose.Capabilities.Null_Capability then
         return;
      end if;

      Library :=
        Init.Library.Library_Linking
          (Find_Cap, Create_Endpoint, Cap_Sets, Console);
      Init.Users.Start_Packages
        (Find_Cap        => Find_Cap,
         Create_Endpoint => Create_Endpoint,
         Cap_Sets        => Cap_Sets,
         Exec            => Exec_Interface_Cap,
         Commands        => Commands,
         Kinds           => Kinds,
         Library         => Library,
         Archives        => Archives_Cap,
         Packages        => Packages_Cap,
         Library_Admin   => Admin);
      if Library /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Library);
      end if;

      --  The library's folders that init made, for the packages server to
      --  link packages' libraries into (#2397). Init needs Library_Admin
      --  for nothing else.

      if Admin /= Rose.Capabilities.Null_Capability then
         Init.Library.Give_Folders (Admin, Console);
         Rose.System_Calls.Delete_Cap (Admin);
      end if;
      if Packages_Cap = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console, "init: unable to start packages" & NL);
      end if;
   end Start_Packages_Step;

end Init.Run;
