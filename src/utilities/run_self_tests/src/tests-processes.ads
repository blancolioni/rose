package Tests.Processes is

   function End_Process_Test return Boolean;

   function Process_Limit_Test return Boolean;
   --  Launch more probes than the old limit of 96 processes allowed, and
   --  check that none is refused (#1468), then end them all, and check
   --  that a launch works again. Until #1468 the probes went on until a
   --  launch failed, and scripts/test-boot still checks that no probe is
   --  left starting at the next checkpoint, as a failed launch left one
   --  before #915.

   function Bank_End_Test return Boolean;
   --  A destroyed bank ends its processes (ADR 0015, #750): launch a file
   --  server against a sub-bank of this process's own bank, destroy the
   --  sub-bank, and check that the server's caps then fail. A process
   --  that exec launched always has a bank of its own, so it fails
   --  without one.
   --  Launch a probe, and end its process through the Process_Control
   --  cap that Launch returned (#424). Check that the cap answers only
   --  Process_Control's operations, and not the probe's own Process
   --  ones (#99), that the probe's caps fail once it has ended (#320),
   --  and that the ended process's cap doesn't reach a process launched
   --  after it.

   function Signal_Test return Boolean;
   --  Named signals (ADR 0006, section 2; #1075). Launch a probe, get its
   --  Terminate cap from its Process_Control, and send it: the probe
   --  doesn't handle Terminate, so it is ended, and its caps fail. Then a
   --  probe that handles it (Probe_Server): its handler runs, it answers
   --  once more, and then it exits by itself. A launcher gets no cap for
   --  Restored, which only the kernel sends, or for Stop, until #1622.

end Tests.Processes;
