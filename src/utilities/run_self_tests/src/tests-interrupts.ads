package Tests.Interrupts is

   function Interrupt_Test return Boolean;
   --  Interrupt cuts short a call (ADR 0006, section 4; #1076). This
   --  process serves an endpoint, and probes (Probe_Server) call it with
   --  a writable buffer, which it receives and keeps waiting:
   --
   --  * A probe that doesn't handle Interrupt is ended by it. The late
   --    reply, after a write to the buffer, succeeds, and does no harm.
   --
   --  * A probe that handles it has its call cancelled: the call returns
   --    Interrupted, and the probe's handler runs. Its next call gets a
   --    buffer slot of its own, since the cancelled call's slot is held.
   --    A late write into the cancelled call's buffer, and its reply,
   --    reach neither the probe's buffer nor its next call, which gets
   --    its own reply.
   --
   --  * Interrupt sent to that probe while it waits to receive reaches
   --    its handler, and leaves its next call alone.
   --
   --  Skipped without the Create_Endpoint cap, as when petal runs it.

end Tests.Interrupts;
