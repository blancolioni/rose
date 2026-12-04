with Records_Server;

procedure Rose.Core.Records
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Served          : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   Records_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Clock           => Clock_Service.Clock_Cap,
      Served          => Served,
      Control         => Control);
end Rose.Core.Records;
