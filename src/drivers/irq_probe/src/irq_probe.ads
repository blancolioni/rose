with Rose.Capabilities;

package Irq_Probe is

   --  A test driver for shared interrupt lines (#1965). It asks for the
   --  first PIIX3 UHCI controller, which QEMU puts on the network card's
   --  line, and for its interrupt, which it shares with virtio_net. It
   --  acknowledges every interrupt that it is sent, without touching the
   --  controller, and says on the console how many it has had, at 1, 10
   --  and every hundred. If the kernel kept the line masked for one of
   --  them, the network would stop or the probe would see nothing.

   pragma Pure (Irq_Probe);

   --  The caps of irq_probe.driver, in its order, after its own first.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   PCI_Device_Cap      : constant Rose.Capabilities.Capability := 3;
   Interrupt_Cap       : constant Rose.Capabilities.Capability := 4;

   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 5;
   --  The persistent console, which the installer gives after the
   --  driver's own caps (Requires_Console). A request that init refuses
   --  leaves its slot empty: without a controller, slots 3 and 4 are.

end Irq_Probe;
