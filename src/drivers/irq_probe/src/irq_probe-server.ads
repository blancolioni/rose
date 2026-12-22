package Irq_Probe.Server is

   procedure Start;
   --  Open the console, register the interrupt, and serve it for good.
   --  Return at once if there is no controller, or nothing to write to.

end Irq_Probe.Server;
