with Rights_Server;

procedure Rose.Core.Rights
  (Clock_Admin_Service     : in out
     Rose.Interfaces.Time.Clock_Admin.Clock_Admin_Object'Class;
   System_Observer_Service : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   System_Tracer_Service   : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
   Local_Ports_Service     : in out
     Rose.Interfaces.Network.Local_Ports.Local_Ports_Object'Class;
   System_Packages_Service : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   Zones_Admin_Service     : in out
     Rose.Interfaces.Time.Zones_Admin.Zones_Admin_Object'Class;
   Time_Servers_Admin_Service : in out
     Rose.Interfaces.Time.Time_Servers_Admin.Time_Servers_Admin_Object'Class;
   Rights                  : out Rose.Capabilities.Capability;
   Admin                   : out Rose.Capabilities.Capability)
is
begin
   Rights_Server.Create_Server
     (Clock_Admin => Clock_Admin_Service.Clock_Admin_Cap,
      Observer    => System_Observer_Service.Observer_Cap,
      Tracer      => System_Tracer_Service.Tracer_Cap,
      Local_Ports => Local_Ports_Service.Local_Ports_Cap,
      Packages    => System_Packages_Service.Maintenance_Cap,
      Zones       => Zones_Admin_Service.Zones_Admin_Cap,
      Ntp         =>
        Time_Servers_Admin_Service.Time_Servers_Admin_Cap);
   Rights := Rights_Server.Rights_Cap;
   Admin := Rights_Server.Admin_Cap;
end Rose.Core.Rights;
