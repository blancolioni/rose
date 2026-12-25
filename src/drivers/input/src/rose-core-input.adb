with Input_Server;

procedure Rose.Core.Input
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Source_Service  : in out
     Rose.Interfaces.Entropy.Source.Source_Object'Class;
   Controller      : out Rose.Capabilities.Capability;
   Sources         : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Input_Controller, Input_Sources
   --  and Replaceable caps, and then the generated main runs
   --  Input_Server.Start_Server, which never returns.

   Input_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Source_Service  => Source_Service.Source_Cap,
      Controller      => Controller,
      Sources         => Sources,
      Control         => Control);
end Rose.Core.Input;
