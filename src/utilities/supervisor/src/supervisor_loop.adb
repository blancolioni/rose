with Ada.Streams;

with Rose.Libraries;
with Rose.Server;
with Rose.System_Calls.Own_Bank;
with Rose.Timer_Waits;
with Rose.Words;

with Rose.Core.Login_Client;
with Rose.Core.Petal_Client;
with Rose.Core.Prompt_Client;
with Rose.Interfaces.Caps.Cap.Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Fixed_Directory.Client;
with Rose.Interfaces.Files.Viewing_Kind_Table.Client;
with Rose.Interfaces.Network.Http.Client;
with Rose.Interfaces.Processes.Observing.Client;
with Rose.Interfaces.Processes.System_Statistics.Client;
with Rose.Interfaces.Network.Remote_Hosts.Client;
with Rose.Interfaces.Network.Resolver.Client;
with Rose.Interfaces.Network.Status.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Session_Console.Client;
with Rose.Interfaces.Screens.Session_Lock.Client;
with Rose.Interfaces.Screens.Supervisor.Server;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Time.Zones.Client;
with Rose.Interfaces.Entropy.Random.Client;
with Rose.Interfaces.Packages.Installed.Client;
with Rose.Interfaces.Packages.Maintenance;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Packages.User_Layers.Client;
with Rose.Interfaces.Entropy.Sink.Client;
with Rose.Interfaces.Screens.Window_Opener;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Time.Clock.Client;
with Rose.Interfaces.Time.Timer.Client;
with Rose.Interfaces.Users.Rights.Client;
with Rose.Interfaces.Users.User.Client;

package body Supervisor_Loop is

   use type Rose.Capabilities.Capability;

   LF : constant Character := Character'Val (10);

   Retry_Delay : constant Rose.Words.Word := 1_000;
   --  Milliseconds to wait before launching login again, after a launch
   --  or a call that failed, as the call to a login does after a
   --  restore.

   Refused_Delay : constant Rose.Words.Word := 3_000;
   --  Milliseconds that a refused login's message stays on the screen.

   Context : Rose.Server.Server_Context;

   Started : Boolean := False;
   --  Restored or Start has come: login runs from now on.

   Console  : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
   Commands : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   Timer    : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Timer_Interface_Cap  : Rose.Capabilities.Capability := 0;
   Clock_Interface_Cap  : Rose.Capabilities.Capability := 0;
   Rights_Interface_Cap : Rose.Capabilities.Capability := 0;
   System_Interface_Cap : Rose.Capabilities.Capability := 0;
   Hosts_Interface_Cap  : Rose.Capabilities.Capability := 0;
   Status_Interface_Cap : Rose.Capabilities.Capability := 0;
   Resolver_Interface_Cap : Rose.Capabilities.Capability := 0;
   Http_Interface_Cap   : Rose.Capabilities.Capability := 0;
   Stats_Interface_Cap  : Rose.Capabilities.Capability := 0;
   Observe_Interface_Cap : Rose.Capabilities.Capability := 0;
   Viewing_Interface_Cap : Rose.Capabilities.Capability := 0;
   Zones_Interface_Cap  : Rose.Capabilities.Capability := 0;
   Random_Interface_Cap : Rose.Capabilities.Capability := 0;
   Packages_Interface_Cap : Rose.Capabilities.Capability := 0;
   Sink_Interface_Cap   : Rose.Capabilities.Capability := 0;
   Accounting_Cap       : Rose.Capabilities.Capability := 0;
   Auth_Interface_Cap   : Rose.Capabilities.Capability := 0;
   --  Passed on to login and the sessions.

   Sessions_Cap         : Rose.Capabilities.Capability := 0;
   --  The console's Session_Console, or null (#586).

   Lock_Cap             : Rose.Capabilities.Capability := 0;
   --  The lock process's Session_Lock (#507), or null.

   Opener_Cap           : Rose.Capabilities.Capability := 0;
   --  The console's Window_Opener for the session, which petal is given
   --  for the Window_Service role (#1270), or null.

   Layers      : Rose.Interfaces.Packages.User_Layers.Client
     .User_Layers_Client;
   Layers_Open : Boolean := False;
   --  Packages' User_Layers, which gives each user's own layer (ADR 0077,
   --  section 2; #2083), as one client, so that it binds For_User once.
   --  Not open if the supervisor was given none.

   Layer_Cap        : Rose.Capabilities.Capability := 0;
   Layer_Lookup_Cap : Rose.Capabilities.Capability := 0;
   --  The session's user's layer, its Packages.Maintenance, and its
   --  Commands.Lookup view, or null if there is no layer. Only the layer
   --  itself installs: the session's petal gives it to the commands with
   --  the Packages.User_Packages role, and binds library roles from it,
   --  and gives the view to those with Commands.Find_Command, which only
   --  look. Packages.Installed_Service stays the system's layer, as its
   --  role says.

   function Session_Commands return Rose.Capabilities.Capability
   is (if Layer_Lookup_Cap /= Rose.Capabilities.Null_Capability
       then Layer_Lookup_Cap
       else Rose.Interfaces.Commands.Lookup.Client.Get_Interface_Cap
              (Commands));
   --  What the session looks commands up with: the user's layer, which
   --  looks in the registry and the system's packages first, or the
   --  system's.

   procedure Drop_Layer;
   --  Delete the session's layer's caps, and make them null.

   procedure Find_Layer (User_Cap : Rose.Capabilities.Capability);
   --  Ask packages for the layer of the user whose User interface is
   --  User_Cap, and keep it and its view. Without User_Layers, or if
   --  packages refuses, the session gets the system's packages.

   type Restorable_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Restorable_Object);

   type Supervisor_Object is
     limited new Rose.Interfaces.Screens.Supervisor.Server
       .Supervisor_Interface
   with null record;

   overriding function Supervisor_Cap
     (Item : in out Supervisor_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Screens.Supervisor.Server.Cap_Of (Context, Item));

   overriding procedure Start (Item : in out Supervisor_Object);

   The_Restorable : aliased Restorable_Object;
   The_Supervisor : aliased Supervisor_Object;

   procedure Put (Text : String);
   --  Write Text to the console.

   function Run_Login return Rose.Capabilities.Capability;
   --  Launch login, and wait for it to give a user. The user's User
   --  interface, or null if the launch failed, or the call did, as it
   --  does when a restore has ended the transient login.

   procedure Run_Prompt
     (Session     : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Interpreter : Rose.Capabilities.Capability);
   --  Launch prompt, the terminal front end (#1554), in Session, the
   --  session's bank, with the console and Interpreter, and wait in its
   --  call until it completes, when the user logs out. Nothing if
   --  Interpreter is null.

   procedure Run_Session (User_Cap : Rose.Capabilities.Capability);
   --  Run the session of the user whose User interface is User_Cap,
   --  and return when it ends.

   procedure Wait (Milliseconds : Rose.Words.Word);

   procedure Give_Session
     (Session  : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      User_Cap : Rose.Capabilities.Capability);
   --  Give the console the session's caps, so that it can open windows
   --  for it, in a bank below Session (#586). A console that can't take
   --  them, as a VGA console can't, is left alone.

   procedure Take_Session;
   --  Tell the console that the session has ended, if it was given it.

   procedure Tell_Lock (Name : String);
   --  Tell the lock process the user of the session at the console, or
   --  that there is none, if Name is empty (#507). A lock that can't be
   --  told is left alone: the console then stays locked after a restore
   --  during the session, or unlocks at once.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Console  : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Http     : Rose.Capabilities.Capability;
      Stats    : Rose.Capabilities.Capability;
      Observe  : Rose.Capabilities.Capability;
      Viewing  : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Random   : Rose.Capabilities.Capability;
      Packages : Rose.Capabilities.Capability;
      Sink     : Rose.Capabilities.Capability;
      Accounting : Rose.Capabilities.Capability;
      Auth     : Rose.Capabilities.Capability;
      Sessions : Rose.Capabilities.Capability;
      Lock     : Rose.Capabilities.Capability;
      Layers   : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability)
   is
   begin
      Sessions_Cap := Sessions;
      Lock_Cap := Lock;
      Rose.Interfaces.Screens.Terminal.Client.Open
        (Supervisor_Loop.Console, Console);
      Rose.Interfaces.Commands.Lookup.Client.Open
        (Supervisor_Loop.Commands, Commands);
      Rose.Interfaces.Time.Timer.Client.Open (Supervisor_Loop.Timer, Timer);
      Timer_Interface_Cap := Timer;
      Clock_Interface_Cap := Clock;
      Rights_Interface_Cap := Rights;
      System_Interface_Cap := System;
      Hosts_Interface_Cap := Hosts;
      Status_Interface_Cap := Status;
      Resolver_Interface_Cap := Resolver;
      Http_Interface_Cap := Http;
      Stats_Interface_Cap := Stats;
      Observe_Interface_Cap := Observe;
      Viewing_Interface_Cap := Viewing;
      Zones_Interface_Cap := Zones;
      Random_Interface_Cap := Random;
      Packages_Interface_Cap := Packages;
      Sink_Interface_Cap := Sink;
      Accounting_Cap := Accounting;
      Auth_Interface_Cap := Auth;

      if Layers /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Packages.User_Layers.Client.Open
           (Supervisor_Loop.Layers, Layers);
         Layers_Open := True;
      end if;

      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);
      Rose.Interfaces.Screens.Supervisor.Server.Attach
        (Context, The_Supervisor'Access);
      Control :=
        Rose.Interfaces.Screens.Supervisor.Server.Cap_Of
          (Context, The_Supervisor);
   end Create_Server;

   ----------------
   -- Drop_Layer --
   ----------------

   procedure Drop_Layer is

      procedure Drop (Cap : in out Rose.Capabilities.Capability);

      ----------
      -- Drop --
      ----------

      procedure Drop (Cap : in out Rose.Capabilities.Capability) is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
            Cap := Rose.Capabilities.Null_Capability;
         end if;
      end Drop;

   begin
      Drop (Layer_Lookup_Cap);
      Drop (Layer_Cap);
   end Drop_Layer;

   ----------------
   -- Find_Layer --
   ----------------

   procedure Find_Layer (User_Cap : Rose.Capabilities.Capability) is
      package Maintenance renames Rose.Interfaces.Packages.Maintenance;
   begin
      Drop_Layer;

      if not Layers_Open then
         return;
      end if;

      declare
         User  : Rose.Interfaces.Users.User.Client.User_Client :=
                   Rose.Interfaces.Users.User.Client.From_Cap (User_Cap);
         Layer : Maintenance.Maintenance_Object'Class :=
                   Layers.For_User (User);
      begin
         Layer_Cap := Layer.Maintenance_Cap;
      end;

      --  The view comes from the layer, as a generated client's
      --  conversion gets it (#2206): its holder can't get the layer back
      --  from it.

      Layer_Lookup_Cap :=
        Rose.System_Calls.Ancestor_Cap
          (Layer_Cap, Maintenance.Lookup_Interface);

      if Layer_Lookup_Cap = Rose.Capabilities.Null_Capability then
         Drop_Layer;
      end if;

   exception
      when others =>
         Drop_Layer;
         Put ("Your own packages are not available" & LF);
   end Find_Layer;

   ------------------
   -- Give_Session --
   ------------------

   procedure Give_Session
     (Session  : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      User_Cap : Rose.Capabilities.Capability)
   is
   begin
      Opener_Cap := Rose.Capabilities.Null_Capability;

      if Sessions_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         Console : Rose.Interfaces.Screens.Session_Console.Client
           .Session_Console_Client :=
             Rose.Interfaces.Screens.Session_Console.Client.From_Cap
               (Sessions_Cap);
         Windows : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Session.Create_Sub_Bank (0, 0);
         User    : Rose.Interfaces.Users.User.Client.User_Client :=
                     Rose.Interfaces.Users.User.Client.From_Cap (User_Cap);
         Rescind : Rose.Interfaces.Caps.Cap.Client.Cap_Client :=
                     Rose.Interfaces.Caps.Cap.Client.From_Cap
                       (Rose.System_Calls.Rescind_Cap_Capability);
         Clock   : Rose.Interfaces.Time.Clock.Client.Clock_Client :=
                     Rose.Interfaces.Time.Clock.Client.From_Cap
                       (Clock_Interface_Cap);
         Timer   : Rose.Interfaces.Time.Timer.Client.Timer_Client :=
                     Rose.Interfaces.Time.Timer.Client.From_Cap
                       (Timer_Interface_Cap);
         Rights  : Rose.Interfaces.Users.Rights.Client.Rights_Client :=
                     Rose.Interfaces.Users.Rights.Client.From_Cap
                       (Rights_Interface_Cap);
         System  : Rose.Interfaces.Files.Fixed_Directory.Client
           .Fixed_Directory_Client :=
             Rose.Interfaces.Files.Fixed_Directory.Client.From_Cap
               (System_Interface_Cap);
         Hosts   : Rose.Interfaces.Network.Remote_Hosts.Client
           .Remote_Hosts_Client :=
             Rose.Interfaces.Network.Remote_Hosts.Client.From_Cap
               (Hosts_Interface_Cap);
         Status  : Rose.Interfaces.Network.Status.Client.Status_Client :=
                     Rose.Interfaces.Network.Status.Client.From_Cap
                       (Status_Interface_Cap);
         Names   : Rose.Interfaces.Network.Resolver.Client.Resolver_Client :=
                     Rose.Interfaces.Network.Resolver.Client.From_Cap
                       (Resolver_Interface_Cap);
         Web     : Rose.Interfaces.Network.Http.Client.Http_Client :=
                     Rose.Interfaces.Network.Http.Client.From_Cap
                       (Http_Interface_Cap);
         Totals  : Rose.Interfaces.Processes.System_Statistics.Client
           .System_Statistics_Client :=
             Rose.Interfaces.Processes.System_Statistics.Client.From_Cap
               (Stats_Interface_Cap);
         Observing : Rose.Interfaces.Processes.Observing.Client
           .Observing_Client :=
             Rose.Interfaces.Processes.Observing.Client.From_Cap
               (Observe_Interface_Cap);
         Lookup  : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client :=
                     Rose.Interfaces.Commands.Lookup.Client.From_Cap
                       (Session_Commands);
      begin
         Console.Set_Session (User, Lookup, Windows, Rescind);
         Console.Set_Services (Clock, Timer, Rights, System);
         Console.Set_Network (Hosts, Status);
         Console.Set_Resolver (Names);
         Console.Set_Http (Web);
         Console.Set_Statistics (Totals);
         Console.Set_Observing (Observing);

         --  A console from before Set_Viewing doesn't answer it, and is
         --  left alone: its windows' petals have no views.

         declare
            Viewing : Rose.Interfaces.Files.Viewing_Kind_Table.Client
              .Viewing_Kind_Table_Client :=
                Rose.Interfaces.Files.Viewing_Kind_Table.Client.From_Cap
                  (Viewing_Interface_Cap);
         begin
            Console.Set_Viewing (Viewing);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  So does a console from before Set_Zones: its windows' petals
         --  give their commands no zone, which is UTC (#2158).

         declare
            Zones : Rose.Interfaces.Time.Zones.Client.Zones_Client :=
                      Rose.Interfaces.Time.Zones.Client.From_Cap
                        (Zones_Interface_Cap);
         begin
            Console.Set_Zones (Zones);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  And a console from before Set_Random: its windows' petals
         --  give their commands no random bytes (#1874).

         declare
            Random : Rose.Interfaces.Entropy.Random.Client.Random_Client :=
                       Rose.Interfaces.Entropy.Random.Client.From_Cap
                         (Random_Interface_Cap);
         begin
            Console.Set_Random (Random);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  And a console from before Set_Packages: its windows' petals
         --  bind every command as the base system's (#2078).

         declare
            Packages : Rose.Interfaces.Packages.Installed.Client
              .Installed_Client :=
                Rose.Interfaces.Packages.Installed.Client.From_Cap
                  (Packages_Interface_Cap);
         begin
            Console.Set_Packages (Packages);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  And one from before Set_Sink: its windows' petals give
         --  their commands no sink (#1875).

         declare
            Sink : Rose.Interfaces.Entropy.Sink.Client.Sink_Client :=
                     Rose.Interfaces.Entropy.Sink.Client.From_Cap
                       (Sink_Interface_Cap);
         begin
            Console.Set_Sink (Sink);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  And one from before Set_User_Packages: its windows' petals
         --  find the user's commands, but give florist no layer to
         --  install into (#2083).

         declare
            Layer : Rose.Interfaces.Packages.Maintenance.Client
              .Maintenance_Client :=
                Rose.Interfaces.Packages.Maintenance.Client.From_Cap
                  (Layer_Cap);
         begin
            Console.Set_User_Packages (Layer);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         declare
            Opener : constant Rose.Interfaces.Screens.Window_Opener
              .Window_Opener_Object'Class := Console.Window_Opener;
         begin
            Opener_Cap := Opener.Window_Opener_Cap;
         end;

         --  The console has the whole session now, and runs the user's
         --  display start script if it is on the display server (#1327).

         Console.Start_Session;
      end;

   exception
      when others =>
         null;
   end Give_Session;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
      use Ada.Streams;
      Buffer : Stream_Element_Array (1 .. Text'Length);
      for Buffer'Address use Text'Address;
      pragma Import (Ada, Buffer);
   begin
      Console.Write (Buffer);
   end Put;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin
      Started := True;
   end Restored;

   ---------------
   -- Run_Login --
   ---------------

   function Run_Login return Rose.Capabilities.Capability is
      Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                   Commands.Find ("login");
      Endpoint : constant Rose.Capabilities.Capability :=
                   Launcher.Launch_Command (Rose.System_Calls.Own_Bank.Cap);
      User     : Rose.Capabilities.Capability;

      Html_Library    : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
      Package_Library : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
      Sign_In         : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
      --  Login's library roles, bound as petal would (ADR 0062, section
      --  3), and the console's sign-in surface, or null in console mode
      --  or without a Session_Console (ADR 0067, section 3). Each is the
      --  supervisor's to delete once login has its own.

      procedure Delete (Cap : in out Rose.Capabilities.Capability);
      --  Delete Cap, unless it is null.

      ------------
      -- Delete --
      ------------

      procedure Delete (Cap : in out Rose.Capabilities.Capability) is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
            Cap := Rose.Capabilities.Null_Capability;
         end if;
      end Delete;

   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  The sign-in surface is asked for at each launch: the console may
      --  have moved onto the display server, or off it, since the last.
      --  Asking for it with no session locks the display, so that the
      --  sign-in surface is shown alone.

      Html_Library :=
        Rose.Libraries.Library_Directory (System_Interface_Cap, "UI.Html");
      Package_Library :=
        Rose.Libraries.Library_Directory
          (System_Interface_Cap, "Rose.Core");
      if Sessions_Cap /= Rose.Capabilities.Null_Capability then
         declare
            Sessions : Rose.Interfaces.Screens.Session_Console.Client
              .Session_Console_Client :=
                Rose.Interfaces.Screens.Session_Console.Client.From_Cap
                  (Sessions_Cap);
            Surface  : constant Rose.Interfaces.Screens.Surface
              .Surface_Object'Class := Sessions.Sign_In_Surface;
         begin
            Sign_In := Surface.Surface_Cap;
         end;
      end if;

      --  Login is launched against this process's own bank, so it ends
      --  with the supervisor. The call completes with the User interface
      --  of the user who logged in, and fails at a restore, when the
      --  supervisor launches login again.

      Rose.Core.Login_Client.Call
        (Endpoint        => Endpoint,
         Console         => Console.Terminal_Cap,
         Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
         Create_Signal   => Rose.System_Calls.Create_Signal_Capability,
         Handle_Signal   => Rose.System_Calls.Handle_Signal_Capability,
         Timer_Service   => Timer_Interface_Cap,
         Html_Library    => Html_Library,
         Package_Library => Package_Library,
         Auth            => Auth_Interface_Cap,
         Sign_In         => Sign_In,
         User            => User);
      Rose.System_Calls.Delete_Cap (Endpoint);
      Delete (Html_Library);
      Delete (Package_Library);
      Delete (Sign_In);
      return User;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Rose.System_Calls.Delete_Cap (Endpoint);
         Delete (Html_Library);
         Delete (Package_Library);
         Delete (Sign_In);
         return Rose.Capabilities.Null_Capability;
   end Run_Login;

   ----------------
   -- Run_Prompt --
   ----------------

   procedure Run_Prompt
     (Session     : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Interpreter : Rose.Capabilities.Capability)
   is
   begin
      if Interpreter = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                      Commands.Find ("prompt");
         Endpoint : constant Rose.Capabilities.Capability :=
                      Launcher.Launch_Command (Session.Bank_Cap);
      begin
         if Endpoint = Rose.Capabilities.Null_Capability then
            Put ("Cannot start the prompt" & LF);
            return;
         end if;

         Rose.Core.Prompt_Client.Call
           (Endpoint      => Endpoint,
            Console       => Console.Terminal_Cap,
            Handle_Signal => Rose.System_Calls.Handle_Signal_Capability,
            Interpreter   => Interpreter);
         Rose.System_Calls.Delete_Cap (Endpoint);

      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Rose.System_Calls.Delete_Cap (Endpoint);
            raise;
      end;
   end Run_Prompt;

   -----------------
   -- Run_Session --
   -----------------

   procedure Run_Session (User_Cap : Rose.Capabilities.Capability) is
      User : Rose.Interfaces.Users.User.Client.User_Client;
   begin
      Rose.Interfaces.Users.User.Client.Open (User, User_Cap);

      declare

         --  The program the user starts with (#525). A user server that
         --  took over from a version without one has none, and the login
         --  is refused.

         First : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                   User.First_Process;

         --  The session's bank (ADR 0014, section 2; #450), a sub-bank of
         --  the user's. The session is launched against it, and so its
         --  jobs are in it too.

         Session  : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                      User.New_Session;
         Endpoint : constant Rose.Capabilities.Capability :=
                      First.Launch_Command (Session.Bank_Cap);

         Interpreter : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
         --  Petal's interpreter, which prompt sends the user's lines.
      begin
         if Endpoint = Rose.Capabilities.Null_Capability then
            Session.Destroy;
            Put ("Cannot start the session" & LF);
            Wait (Refused_Delay);
            Rose.System_Calls.Delete_Cap (User_Cap);
            return;
         end if;

         --  Petal's roles' caps and its User argument: petal is every
         --  user's first program for now, and another will need its own.
         --  A standard stream is the cap of its Read or Write, which the
         --  run-time system invokes directly (Rose.Standard_Streams).
         --  Petal passes its Create_Signal cap and the timer on to its
         --  commands (#1280), and binds network words and roles with the
         --  network's Remote_Hosts and Status (#1188), looks names up
         --  with dns's Resolver (#300), makes its http scheme with
         --  http's Network.HTTP (#1382), and gives the console's
         --  Window_Opener, which is null without a display
         --  server, to the terminal command (#1270). The client names
         --  each cap, so petal can gain a role or an argument with a
         --  default without the supervisor changing (ADR 0052).
         --  Petal runs the user's .petalrc, and its call returns with the
         --  interpreter it serves (ADR 0063, #1576). The supervisor then
         --  launches prompt, the terminal front end, in the session's bank,
         --  with the console and that interpreter, and waits in its call.
         --  That call returns when the user logs out (#458), and waits
         --  through a restore (#519). The session ends however the calls
         --  end.

         --  The user's own layer of packages, which the session's
         --  commands are found in, after the registry and the system's
         --  packages (ADR 0077, section 2; #2083).

         Find_Layer (User_Cap);
         Give_Session (Session, User_Cap);
         Tell_Lock (User.Name);

         begin
            Rose.Core.Petal_Client.Call
              (Endpoint             => Endpoint,
               Standard_Input       => Console.Get_Read_Cap,
               Standard_Output      => Console.Get_Write_Cap,
               Standard_Error       => Console.Get_Write_Cap,
               Create_Endpoint      =>
                 Rose.System_Calls.Create_Endpoint_Capability,
               Rescind_Cap          =>
                 Rose.System_Calls.Rescind_Cap_Capability,
               Create_Signal        =>
                 Rose.System_Calls.Create_Signal_Capability,
               Handle_Signal        =>
                 Rose.System_Calls.Handle_Signal_Capability,
               Find_Command         => Session_Commands,
               Console              => Console.Terminal_Cap,
               Clock_Service        => Clock_Interface_Cap,
               Timer_Service        => Timer_Interface_Cap,
               Rights_Service       => Rights_Interface_Cap,
               System_Directory     => System_Interface_Cap,
               Remote_Hosts_Service => Hosts_Interface_Cap,
               Status_Service       => Status_Interface_Cap,
               Resolver_Service     => Resolver_Interface_Cap,
               Http_Service         => Http_Interface_Cap,
               System_Statistics_Service => Stats_Interface_Cap,
               Observing_Service => Observe_Interface_Cap,
               Viewing_Kinds        => Viewing_Interface_Cap,
               Zones_Service        => Zones_Interface_Cap,
               Random_Service       => Random_Interface_Cap,
               Installed_Service    => Packages_Interface_Cap,
               User_Packages        => Layer_Cap,
               Sink_Service         => Sink_Interface_Cap,
               Window_Service       => Opener_Cap,
               Accounting_Service   => Accounting_Cap,
               User                 => User_Cap,
               Interpreter          => Interpreter);
            Run_Prompt (Session, Interpreter);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         if Interpreter /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Interpreter);
         end if;

         Rose.System_Calls.Delete_Cap (Endpoint);
         Tell_Lock ("");

         --  Ending the session destroys its bank: whatever the session
         --  left running ends, its windows among them (#586), and what
         --  it reserved is released.

         Take_Session;
         Session.Destroy;
         Drop_Layer;

         if Opener_Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Opener_Cap);
            Opener_Cap := Rose.Capabilities.Null_Capability;
         end if;
      end;

      Rose.System_Calls.Delete_Cap (User_Cap);

      --  Whatever the session left, login starts with line editing and
      --  echo on, and plain text (#734).

      Console.Enable_Line_Editing;
      Console.Enable_Echo;
      Console.Set_Attributes (False, False);

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Drop_Layer;
         Rose.System_Calls.Delete_Cap (User_Cap);
         Console.Enable_Line_Editing;
         Console.Enable_Echo;
         Put ("Login refused: the user has no program to start" & LF);
         Wait (Refused_Delay);
   end Run_Session;

   -----------
   -- Start --
   -----------

   overriding procedure Start (Item : in out Supervisor_Object) is
      pragma Unreferenced (Item);
   begin
      Started := True;
   end Start;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin

      --  Nothing is launched before the restart at the end of an
      --  install, which would read the console too (#456, #512). The
      --  restored supervisor is told Restored; one that is never
      --  restored is told Start.

      while not Started loop
         Rose.Server.Receive_Message (Context);
      end loop;

      --  From now on, the supervisor is always in a call: to login, or
      --  to the session. It never receives again.

      loop
         declare
            User_Cap : constant Rose.Capabilities.Capability := Run_Login;
         begin
            if User_Cap = Rose.Capabilities.Null_Capability then
               Wait (Retry_Delay);
            else
               Run_Session (User_Cap);
            end if;
         end;
      end loop;
   end Start_Server;

   ------------------
   -- Take_Session --
   ------------------

   procedure Take_Session is
   begin
      if Sessions_Cap /= Rose.Capabilities.Null_Capability then
         declare
            Console : Rose.Interfaces.Screens.Session_Console.Client
              .Session_Console_Client :=
                Rose.Interfaces.Screens.Session_Console.Client.From_Cap
                  (Sessions_Cap);
         begin
            Console.End_Session;
         end;
      end if;

   exception
      when others =>
         null;
   end Take_Session;

   ---------------
   -- Tell_Lock --
   ---------------

   procedure Tell_Lock (Name : String) is
   begin
      if Lock_Cap /= Rose.Capabilities.Null_Capability then
         declare
            Lock : Rose.Interfaces.Screens.Session_Lock.Client
              .Session_Lock_Client :=
                Rose.Interfaces.Screens.Session_Lock.Client.From_Cap
                  (Lock_Cap);
         begin
            if Name = "" then
               Lock.Clear_User;
            else
               Lock.Set_User (Name);
            end if;
         end;
      end if;

   exception
      when others =>
         null;
   end Tell_Lock;

   ----------
   -- Wait --
   ----------

   procedure Wait (Milliseconds : Rose.Words.Word) is
   begin
      Rose.Timer_Waits.Wait (Timer, Milliseconds);
   end Wait;

end Supervisor_Loop;
