package Tests.Suspension is

   function Suspend_Test return Boolean;
   --  Suspend and Continue on a process's launcher cap (ADR 0006,
   --  section 3; #1074). A probe (Probe_Server) maps a region that this
   --  process maps too, calls this process's endpoint, and counts in
   --  the region's first word once the call returns. This process reads
   --  the count through its own mapping, never calling the probe:
   --
   --  * The probe is suspended while it waits for its reply. The reply
   --    succeeds, but the probe doesn't take it: the count stays at 0.
   --
   --  * Continued, the probe takes its reply, and counts.
   --
   --  * Suspended again, the count stops; continued, it goes on from
   --    where it stopped.
   --
   --  That a suspended process stays suspended across a checkpoint and a
   --  restore is hold_suspended's test, in test-boot. Skipped without the
   --  Create_Endpoint cap or a bank, as when petal runs it.

   function Stop_Test return Boolean;
   --  The Stop signal, from the probe's launcher cap (ADR 0006, section
   --  3; #1622). Each probe writes to a region that this process reads:
   --
   --  * A counting probe that doesn't handle Stop is suspended by it: the
   --    count stops, and goes on after Continue.
   --
   --  * A probe that handles Stop runs its handler, which writes 1 and
   --    suspends the probe itself (Rose.System_Calls.Suspend_Self). The
   --    word stays 1 until Continue, and then the handler writes 2.
   --
   --  * A counting probe that ignores Stop goes on counting.
   --
   --  Skipped as Suspend_Test is.

end Tests.Suspension;
