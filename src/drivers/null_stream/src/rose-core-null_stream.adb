with Null_Stream_Server;

procedure Rose.Core.Null_Stream
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Served          : out Rose.Capabilities.Capability;
   Null_Directory  : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   Null_Stream_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Clock           => Clock_Service.Clock_Cap,
      Served          => Served,
      Null_Directory  => Null_Directory,
      Control         => Control);
end Rose.Core.Null_Stream;
