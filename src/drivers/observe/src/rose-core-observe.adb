with Observe_Server;

procedure Rose.Core.Observe
  (Process_Readings        : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Process_Caps            : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Memory_Observer_Service : in out
     Rose.Interfaces.Processes.Memory_Observer.Memory_Observer_Object'Class;
   Store_Observer_Service  : in out
     Rose.Interfaces.Storage.Store_Observer.Store_Observer_Object'Class;
   Statistics              : out Rose.Capabilities.Capability;
   Observing               : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the System_Statistics and Observing
   --  caps, and then the generated main runs Observe_Server.Start_Server,
   --  which never returns.

   Observe_Server.Create_Server
     (Process_Readings => Process_Readings.Cap_Cap,
      Process_Caps     => Process_Caps.Cap_Cap,
      Memory_Observer  => Memory_Observer_Service.Memory_Observer_Cap,
      Store_Observer   => Store_Observer_Service.Store_Observer_Cap,
      Statistics       => Statistics,
      Observing        => Observing);
end Rose.Core.Observe;
