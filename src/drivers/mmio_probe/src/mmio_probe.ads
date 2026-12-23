with Rose.Capabilities;

package Mmio_Probe is

   --  A test driver for PCI memory BARs (#1776). It asks for the first
   --  OHCI USB controller and its memory BAR 0, which init grants as a
   --  range of the device's pages, mapped uncached. It maps the range,
   --  switches on the controller's memory space, and reads HcRevision,
   --  the controller's first register, whose low byte is 16#10# on every
   --  OHCI 1.0 controller. It doesn't touch the controller otherwise, and
   --  ends once it has said what it read.

   pragma Pure (Mmio_Probe);

   --  The caps of mmio_probe.driver, in its order, after its own first.
   --  A request that init refuses keeps its slot, which holds nothing, so
   --  these numbers hold whichever requests are refused (#1983).

   PCI_Device_Cap     : constant Rose.Capabilities.Capability := 2;
   Memory_Cap         : constant Rose.Capabilities.Capability := 3;

   Console_Writer_Cap : constant Rose.Capabilities.Capability := 4;
   --  The persistent console, which the installer gives after the
   --  driver's own caps (Requires_Console).

end Mmio_Probe;
