with Virtio_Net_Server;

procedure Rose.Core.Virtio_Net
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Source_Service  : in out
     Rose.Interfaces.Entropy.Source.Source_Object'Class;
   Device          : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Network_Device and Replaceable
   --  caps, and then the generated main runs
   --  Virtio_Net_Server.Start_Server, which never returns.

   Virtio_Net_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Source_Service  => Source_Service.Source_Cap,
      Device          => Device,
      Control         => Control);
end Rose.Core.Virtio_Net;
