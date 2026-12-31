with Ada.Text_IO;

with Rose.Capabilities;
with Rose.System_Calls;

with Petal.Command_Launch;
with Petal_Interpreter;
with Petal.Session;
with Petal.Version;
with Petal.Zones;

procedure Rose.Core.Petal
  (Create_Signal  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Find_Command   : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Console        : in out Rose.Interfaces.Screens.Terminal
     .Terminal_Object'Class;
   Clock_Service  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service  : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Rights_Service : in out Rose.Interfaces.Users.Rights.Rights_Object'Class;
   System_Directory : in out Rose.Interfaces.Files.Fixed_Directory
     .Fixed_Directory_Object'Class;
   Remote_Hosts_Service : in out Rose.Interfaces.Network.Remote_Hosts
     .Remote_Hosts_Object'Class;
   Status_Service : in out Rose.Interfaces.Network.Status
     .Status_Object'Class;
   Resolver_Service : in out Rose.Interfaces.Network.Resolver
     .Resolver_Object'Class;
   Http_Service   : in out Rose.Interfaces.Network.Http
     .Http_Object'Class;
   System_Statistics_Service : in out
     Rose.Interfaces.Processes.System_Statistics
     .System_Statistics_Object'Class;
   Observing_Service : in out
     Rose.Interfaces.Processes.Observing.Observing_Object'Class;
   Viewing_Kinds    : in out
     Rose.Interfaces.Files.Viewing_Kind_Table.Viewing_Kind_Table_Object'Class;
   Zones_Service  : in out Rose.Interfaces.Time.Zones.Zones_Object'Class;
   Random_Service : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Installed_Service : in out
     Rose.Interfaces.Packages.Installed.Installed_Object'Class;
   User_Packages  : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   Sink_Service   : in out Rose.Interfaces.Entropy.Sink.Sink_Object'Class;
   Window_Service : in out Rose.Interfaces.Screens.Window_Opener
     .Window_Opener_Object'Class;
   Accounting_Service : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   User           : in out Rose.Interfaces.Users.User.User_Object'Class;
   Startup        : String := ".petalrc";
   Interactive    : Boolean := True;
   Interpreter    : out Rose.Capabilities.Capability)
is
begin
   --  Petal gives its Create_Signal cap and the timer to the commands
   --  that have the Create_Signal and Timer_Service roles, so that they
   --  can wait (#1280). It binds network words and roles with the
   --  network's Remote_Hosts and Status (#1188), and looks names up with
   --  dns's Resolver (#300). It makes its http scheme with http's
   --  Network.HTTP (#1382). It gives observe's System_Statistics to
   --  the commands with the System_Statistics_Service role (#198), gets
   --  an observer of its own bank from observe's Observing for each
   --  command with the Session_Observer_Service role, and gives the
   --  console's
   --  Window_Opener to the commands with the Window_Service role, such as
   --  terminal (#1270); it is null if the console has no display server.
   --  It launches a kind's viewer from kinds's Viewing_Kind_Table for a
   --  path segment name;KIND (ADR 0074, section 9); the table is null on
   --  a system whose supervisor came before it, which has no views.
   --  It gives the zone of the user's time zone setting to the commands
   --  with the Time.Zone_Service role, and zones's Time.Zones to those
   --  with the Time.Zones_Service role (ADR 0079, section 5; #2158).
   --  It gives the random driver's Entropy.Random to the commands
   --  with the Entropy.Random_Service role (ADR 0016; #1874), and its
   --  Entropy.Sink to those with the Entropy.Sink_Service role (#1875).
   --  It binds a package command's Package_Library and Package_State
   --  roles, and a library role with a major, from the packages
   --  server's Packages.Installed, and gives it to the commands with
   --  the Packages.Installed_Service role (ADR 0077, section 2; #2078).
   --  It gives the user's own layer to the commands with the
   --  Packages.User_Packages role, such as florist, and binds library
   --  roles from the layer's Packages.Installed view in place of the
   --  system's, since the layer answers from the user's packages, then
   --  the system's (#2083). Both are null without packages.

   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);
   Standard.Petal.Command_Launch.Set_Registry
     (Commands => Find_Command.Lookup_Cap,
      Terminal => Console.Terminal_Cap,
      Clock    => Clock_Service.Clock_Cap,
      Timer    => Timer_Service.Timer_Cap,
      Hosts    => Remote_Hosts_Service.Remote_Hosts_Cap,
      Status   => Status_Service.Status_Cap,
      Resolver => Resolver_Service.Resolver_Cap,
      Http     => Http_Service.Http_Cap,
      Stats    => System_Statistics_Service.System_Statistics_Cap,
      Observe  => Observing_Service.Observing_Cap,
      Windows  => Window_Service.Window_Opener_Cap,
      Rights   => Rights_Service.Rights_Cap);

   if Interactive then
      Ada.Text_IO.Put_Line
        ("Rose petal, version "
         & Standard.Petal.Version.Version_Name);
   end if;

   Standard.Petal.Session.Start (User);
   Standard.Petal.Session.Set_System
     (System_Directory.Fixed_Directory_Cap);
   Standard.Petal.Command_Launch.Add_Secure_Scheme;
   Standard.Petal.Session.Set_Viewing
     (Viewing_Kinds.Viewing_Kind_Table_Cap);
   Standard.Petal.Zones.Set_Zones (Zones_Service.Zones_Cap);
   Standard.Petal.Command_Launch.Set_Random (Random_Service.Random_Cap);
   Standard.Petal.Session.Set_Packages (Installed_Service.Installed_Cap);
   Standard.Petal.Command_Launch.Set_User_Packages
     (User_Packages.Maintenance_Cap);
   Standard.Petal.Session.Set_Layer (User_Packages.Maintenance_Cap);
   Standard.Petal.Command_Launch.Set_Sink (Sink_Service.Sink_Cap);
   Standard.Petal.Command_Launch.Set_Accounting
     (Accounting_Service.Cap_Cap);
   Standard.Petal.Session.Run_Startup_File (Startup);

   --  Not interactive, petal runs only the startup file, such as the
   --  display start script (#1327). Its jobs belong to the session and
   --  end with it, so petal waits for them first: a script's dial &clock
   --  keeps its window until the clock ends. If a job was given petal's
   --  interpreter, such as a toolbar button, petal answers its lines
   --  while it waits (ADR 0063, section 8; #1716, #1720).

   --  Interactive, petal completes its launch with the interpreter it
   --  serves, and the generated main serves it (ADR 0063, #1576): a front
   --  end such as prompt sends it the lines.

   if Interactive then
      Interpreter := Petal_Interpreter.Create_Server;
   else
      Petal_Interpreter.Serve_While_Jobs;
      Standard.Petal.Command_Launch.Wait_For_Jobs ("");
      Standard.Petal.Command_Launch.Collect_Jobs;
      Interpreter := Rose.Capabilities.Null_Capability;
   end if;
end Rose.Core.Petal;
