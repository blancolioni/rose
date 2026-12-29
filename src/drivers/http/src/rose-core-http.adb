with Http_Server;

procedure Rose.Core.Http
  (Create_Signal   : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Random_Service  : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Reader_Launch   : in out Rose.Interfaces.Processes.Launch
     .Launch_Object'Class;
   Writer_Launch   : in out Rose.Interfaces.Processes.Launch
     .Launch_Object'Class;
   Service         : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Network.HTTP and Replaceable
   --  caps, and then the generated main runs Http_Server.Start_Server,
   --  which never returns.

   Http_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Create_Signal   => Create_Signal.Cap_Cap,
      Random          => Random_Service.Random_Cap,
      Clock           => Clock_Service.Clock_Cap,
      Reader_Launch   => Reader_Launch.Launch_Cap,
      Writer_Launch   => Writer_Launch.Launch_Cap,
      Service         => Service,
      Control         => Control);
end Rose.Core.Http;
