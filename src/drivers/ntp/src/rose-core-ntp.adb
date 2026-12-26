with NTP_Server;
with Rose.Random_Service;

procedure Rose.Core.NTP
  (Cap_Set_Service      : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Random_Service       : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Remote_Hosts_Service : in out
     Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   Status_Service       : in out
     Rose.Interfaces.Network.Status.Status_Object'Class;
   Resolver_Service     : in out
     Rose.Interfaces.Network.Resolver.Resolver_Object'Class;
   Clock_Sync_Service   : in out
     Rose.Interfaces.Time.Clock_Sync.Clock_Sync_Object'Class;
   Library              : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Settings             : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Admin                : out Rose.Capabilities.Capability;
   Control              : out Rose.Capabilities.Capability)
is
begin
   --  The generated main opens the random role from the launch call, but
   --  a new version that takes over has it from the old one (#901), so
   --  open it here too: Rose.Random reads it for the requests' nonces.

   Rose.Random_Service.Open (Random_Service.Random_Cap);

   --  The launch call completes with the Replaceable cap, and then the
   --  generated main runs NTP_Server.Start_Server, which never returns.

   NTP_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Hosts_Cap       => Remote_Hosts_Service.Remote_Hosts_Cap,
      Status_Cap      => Status_Service.Status_Cap,
      Resolver_Cap    => Resolver_Service.Resolver_Cap,
      Clock_Sync_Cap  => Clock_Sync_Service.Clock_Sync_Cap,
      Library_Cap     => Library.Directory_Cap,
      Settings_Cap    => Settings.Writable_Directory_Cap,
      Admin           => Admin,
      Control         => Control);
end Rose.Core.NTP;
