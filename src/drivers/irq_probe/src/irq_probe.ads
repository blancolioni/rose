with Rose.Capabilities;

package Irq_Probe is

   --  A test driver for shared interrupt lines (#1965). It asks for the
   --  first PIIX3 UHCI controller, which QEMU puts on the network card's
   --  line, and for its interrupt, which it shares with virtio_net. It
   --  acknowledges every interrupt that it is sent, without touching the
   --  controller, and says on the console how many it has had, at 1, 10
   --  and every hundred. If the kernel kept the line masked for one of
   --  them, the network would stop or the probe would see nothing.
   --
   --  It also checks that a refused request keeps its slot (#1983): its
   --  second request is one that init always refuses.

   pragma Pure (Irq_Probe);

   --  The caps of irq_probe.driver, in its order, after its own first.
   --  A request that init refuses keeps its slot, which holds nothing, so
   --  these numbers hold whichever requests are refused (#1983).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 2;
   Refused_Cap         : constant Rose.Capabilities.Capability := 3;
   --  The slot of a request that init always refuses
   PCI_Device_Cap      : constant Rose.Capabilities.Capability := 4;
   Interrupt_Cap       : constant Rose.Capabilities.Capability := 5;
   --  Caps 6 to 26 are 21 create-signal caps, which the probe doesn't use:
   --  they make its list longer than init and exec kept before #1778.

   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 27;
   --  The persistent console, which the installer gives after the
   --  driver's own caps (Requires_Console). It answers only if all 25 of
   --  the probe's install caps were kept.

end Irq_Probe;
