with Zones_Server;

procedure Rose.Core.Zones
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Library         : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Settings        : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Zones           : out Rose.Capabilities.Capability;
   Admin           : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Time.Zones, Time.Zones_Admin
   --  and Replaceable caps, and then the generated main runs
   --  Zones_Server.Start_Server, which never returns.

   Zones_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Library         => Library.Directory_Cap,
      Settings        => Settings.Writable_Directory_Cap,
      Zones           => Zones,
      Admin           => Admin,
      Control         => Control);
end Rose.Core.Zones;
