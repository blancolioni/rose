with Mmio_Probe.Server;

--  The main of mmio_probe, the test driver for PCI memory BARs (#1776).

procedure Mmio_Probe_Main is
begin
   Mmio_Probe.Server.Start;
end Mmio_Probe_Main;
