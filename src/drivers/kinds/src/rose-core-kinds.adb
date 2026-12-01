with Kinds_Server;

procedure Rose.Core.Kinds
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Registry        : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   Kinds_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Registry        => Registry,
      Control         => Control);
end Rose.Core.Kinds;
