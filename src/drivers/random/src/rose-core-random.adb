with Random_Server;

procedure Rose.Core.Random
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Random          : out Rose.Capabilities.Capability;
   Sink            : out Rose.Capabilities.Capability;
   Sources         : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the caps of Entropy.Random,
   --  Entropy.Sink, the sources' Constructor and Replaceable, and then
   --  the generated main runs Random_Server.Start_Server, which never
   --  returns.

   Random_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Clock           => Clock_Service.Clock_Cap,
      Random          => Random,
      Sink            => Sink,
      Sources         => Sources,
      Control         => Control);
end Rose.Core.Random;
