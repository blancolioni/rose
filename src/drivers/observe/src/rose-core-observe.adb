with Observe_Server;

procedure Rose.Core.Observe
  (Cap_Set_Service         : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Process_Readings        : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Process_Caps            : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Process_Trace           : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Memory_Observer_Service : in out
     Rose.Interfaces.Processes.Memory_Observer.Memory_Observer_Object'Class;
   Store_Observer_Service  : in out
     Rose.Interfaces.Storage.Store_Observer.Store_Observer_Object'Class;
   Log_Observer_Service    : in out
     Rose.Interfaces.Checkpoints.Log_Observer.Log_Observer_Object'Class;
   Statistics              : out Rose.Capabilities.Capability;
   Observing               : out Rose.Capabilities.Capability;
   Control                 : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the System_Statistics, Observing and
   --  Replaceable caps, and then the generated main runs
   --  Observe_Server.Start_Server, which never returns.

   Observe_Server.Create_Server
     (Cap_Set_Service  => Cap_Set_Service.Bank_Constructor_Cap,
      Process_Readings => Process_Readings.Cap_Cap,
      Process_Caps     => Process_Caps.Cap_Cap,
      Process_Trace    => Process_Trace.Cap_Cap,
      Memory_Observer  => Memory_Observer_Service.Memory_Observer_Cap,
      Store_Observer   => Store_Observer_Service.Store_Observer_Cap,
      Log_Observer     => Log_Observer_Service.Log_Observer_Cap,
      Statistics       => Statistics,
      Observing        => Observing,
      Control          => Control);
end Rose.Core.Observe;
