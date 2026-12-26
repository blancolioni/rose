with Clock_Server;

procedure Rose.Core.Clock
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Admin           : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability;
   Sync            : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Clock_Admin, Replaceable and
   --  Clock_Sync caps, and then the generated main runs
   --  Clock_Server.Start_Server, which never returns.

   Clock_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Admin           => Admin,
      Control         => Control,
      Sync            => Sync);
end Rose.Core.Clock;
