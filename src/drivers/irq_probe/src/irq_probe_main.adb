with Irq_Probe.Server;

--  The main of irq_probe, the test driver for shared interrupt lines
--  (#1965).

procedure Irq_Probe_Main is
begin
   Irq_Probe.Server.Start;
end Irq_Probe_Main;
