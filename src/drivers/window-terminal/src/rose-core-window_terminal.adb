with Rose.System_Calls;

with Terminal_Server;

procedure Rose.Core.Window_Terminal
  (Create_Signal    : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Cap_Set_Service  : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Find_Command     : in out
     Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Clock_Service    : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service    : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Rights_Service   : in out Rose.Interfaces.Users.Rights.Rights_Object'Class;
   System_Directory : in out
     Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class;
   Remote_Hosts_Service : in out
     Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   Status_Service   : in out
     Rose.Interfaces.Network.Status.Status_Object'Class;
   Resolver_Service : in out
     Rose.Interfaces.Network.Resolver.Resolver_Object'Class;
   Http_Service     : in out
     Rose.Interfaces.Network.Http.Http_Object'Class;
   System_Statistics_Service : in out
     Rose.Interfaces.Processes.System_Statistics
     .System_Statistics_Object'Class;
   Observing_Service : in out
     Rose.Interfaces.Processes.Observing.Observing_Object'Class;
   Viewing_Kinds    : in out
     Rose.Interfaces.Files.Viewing_Kind_Table.Viewing_Kind_Table_Object'Class;
   Zones_Service    : in out Rose.Interfaces.Time.Zones.Zones_Object'Class;
   Random_Service   : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Installed_Service : in out
     Rose.Interfaces.Packages.Installed.Installed_Object'Class;
   User_Packages    : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   Sink_Service     : in out Rose.Interfaces.Entropy.Sink.Sink_Object'Class;
   Window_Service   : in out
     Rose.Interfaces.Screens.Window_Opener.Window_Opener_Object'Class;
   Surface          : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   User             : in out Rose.Interfaces.Users.User.User_Object'Class;
   Control          : out Rose.Capabilities.Capability)
is
begin
   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);
   Terminal_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Surface  => Surface.Surface_Cap,
      User     => User.User_Cap,
      Commands => Find_Command.Lookup_Cap,
      Clock    => Clock_Service.Clock_Cap,
      Timer    => Timer_Service.Timer_Cap,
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
      Layer    => User_Packages.Maintenance_Cap,
      Sink     => Sink_Service.Sink_Cap,
      Windows  => Window_Service.Window_Opener_Cap,
      Control  => Control);
end Rose.Core.Window_Terminal;
