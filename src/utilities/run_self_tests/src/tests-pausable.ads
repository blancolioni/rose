package Tests.Pausable is

   function Pausable_Test return Boolean;
   --  Pausable calls (ADR 0006, section 5, as amended by #2482). A probe
   --  (Probe_Server) handles Stop by counting in the second word of a
   --  region that this process maps too, and calls this process's
   --  endpoint through Rose.Threads.Pausable_Call, writing the reply's
   --  first data word into the region's first word when the call
   --  returns. This process sends Stop from the probe's launcher cap:
   --
   --  * Once this process has taken the call, Stop pauses it: the
   --    handler runs, and the call hasn't returned. The reply, sent
   --    after, is the call's result.
   --
   --  * Before this process has taken the call, Stop withdraws it: the
   --    handler runs, and the call is made again. This process receives
   --    it once, and its reply is the call's result.
   --
   --  That a process in a pausable call hears of a restore is
   --  hold_paused's test, in test-boot. Skipped without the
   --  Create_Endpoint cap or a bank, as when petal runs it.

end Tests.Pausable;
