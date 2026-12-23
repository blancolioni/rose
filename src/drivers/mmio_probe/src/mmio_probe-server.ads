package Mmio_Probe.Server is

   procedure Start;
   --  Open the console, map the controller's registers, read its revision
   --  and say what it was. Return at once if there is nothing to write
   --  to.

end Mmio_Probe.Server;
