with Rose.System_Calls;

with Supervisor_Loop;

procedure Rose.Core.Supervisor
  (Console          : in out Rose.Interfaces.Screens.Terminal
    .Terminal_Object'Class;
   Create_Signal    : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Find_Command     : in out
     Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Timer_Service    : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Clock_Service    : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Rights_Service   : in out
     Rose.Interfaces.Users.Rights.Rights_Object'Class;
   System_Directory : in out Rose.Interfaces.Files.Fixed_Directory
     .Fixed_Directory_Object'Class;
   Remote_Hosts_Service : in out Rose.Interfaces.Network.Remote_Hosts
     .Remote_Hosts_Object'Class;
   Status_Service   : in out Rose.Interfaces.Network.Status
     .Status_Object'Class;
   Resolver_Service : in out Rose.Interfaces.Network.Resolver
     .Resolver_Object'Class;
   Http_Service     : in out Rose.Interfaces.Network.Http
     .Http_Object'Class;
   System_Statistics_Service : in out
     Rose.Interfaces.Processes.System_Statistics
     .System_Statistics_Object'Class;
   Observing_Service : in out
     Rose.Interfaces.Processes.Observing.Observing_Object'Class;
   Viewing_Kinds    : in out Rose.Interfaces.Files.Viewing_Kind_Table
     .Viewing_Kind_Table_Object'Class;
   Zones_Service    : in out Rose.Interfaces.Time.Zones.Zones_Object'Class;
   Random_Service   : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Installed_Service : in out
     Rose.Interfaces.Packages.Installed.Installed_Object'Class;
   Sink_Service     : in out Rose.Interfaces.Entropy.Sink.Sink_Object'Class;
   Accounting_Service : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Auth             : in out Rose.Interfaces.Users.Auth.Auth_Object'Class;
   Sessions         : in out Rose.Interfaces.Screens.Session_Console
     .Session_Console_Object'Class;
   Lock             : in out Rose.Interfaces.Screens.Session_Lock
     .Session_Lock_Object'Class;
   User_Layers      : in out Rose.Interfaces.Packages.User_Layers
     .User_Layers_Object'Class;
   Control          : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes, and then the generated main runs
   --  Supervisor_Loop.Start_Server, which never returns. The timer that
   --  it waits on signals it, and it passes the Create_Signal cap on to
   --  login (#1073).

   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);
   Supervisor_Loop.Create_Server
     (Console  => Console.Terminal_Cap,
      Commands => Find_Command.Lookup_Cap,
      Timer    => Timer_Service.Timer_Cap,
      Clock    => Clock_Service.Clock_Cap,
      Rights   => Rights_Service.Rights_Cap,
      System   => System_Directory.Fixed_Directory_Cap,
      Hosts    => Remote_Hosts_Service.Remote_Hosts_Cap,
      Status   => Status_Service.Status_Cap,
      Resolver => Resolver_Service.Resolver_Cap,
      Http     => Http_Service.Http_Cap,
      Stats    => System_Statistics_Service.System_Statistics_Cap,
      Observe  => Observing_Service.Observing_Cap,
      Viewing  => Viewing_Kinds.Viewing_Kind_Table_Cap,
      Zones    => Zones_Service.Zones_Cap,
      Random   => Random_Service.Random_Cap,
      Packages => Installed_Service.Installed_Cap,
      Sink     => Sink_Service.Sink_Cap,
      Accounting => Accounting_Service.Cap_Cap,
      Auth     => Auth.Auth_Cap,
      Sessions => Sessions.Session_Console_Cap,
      Lock     => Lock.Session_Lock_Cap,
      Layers   => User_Layers.User_Layers_Cap,
      Control  => Control);
end Rose.Core.Supervisor;
