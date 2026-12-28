with Rose.Capabilities;
with Rose.Words;

package Rose.Clock is

   --  The system's clock (ADR 0020), through a cap to the Clock
   --  interface. A program gets the cap from its Clock_Service role
   --  (interfaces/clock_service.idl), and opens it once. Rose.Clock.
   --  Calendar converts a reading of real time to and from a date.

   procedure Open (Clock : Rose.Capabilities.Capability);
   --  Use Clock, a cap for the Clock interface, for the readings below.

   function Is_Open return Boolean;

   function Monotonic return Rose.Words.Word_64
     with Pre => Is_Open;
   --  Nanoseconds since the system was first started, not counting the
   --  time that it was off. It never goes backwards, including across a
   --  restore. It is good to about a microsecond, except in the first
   --  half-second after a boot, when it is quantised to a tick, 10 ms.

   function Realtime return Rose.Words.Word_64
     with Pre => Is_Open;
   --  Nanoseconds since 1970-01-01 00:00:00 UTC, without leap seconds.

   function Realtime_Is_Trusted return Boolean
     with Pre => Is_Open;
   --  False if Realtime is known to be a guess, because the machine's
   --  clock was never set, or the system was restored onto an earlier
   --  one.

   function Cycles_To_Nanoseconds
     (Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64
     with Pre => Is_Open;
   --  Cycles of the processor's time-stamp counter, such as an account's
   --  (ADR 0081), in nanoseconds, or 0 in the first half-second after a
   --  boot, before the clock has found the counter's rate.

   --  These raise Program_Error if the clock can't be reached.

end Rose.Clock;
