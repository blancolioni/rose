with Rose.Words;

package Rose.Clock_Source is
   pragma Preelaborate;

   --  Where the run-time system gets the time, and waits for it (#497,
   --  #363). It can't reach the clock or the timer itself: a program has
   --  caps for them from its Time.Clock_Service and Time.Timer_Service
   --  roles. Rose.Clock.Open registers the clock's readers here, and
   --  Rose.Timer.Open a way to wait.

   type Reader is access function return Rose.Words.Word_64;

   procedure Set (Source : Reader);
   --  Use Source for Realtime.

   function Has_Source return Boolean;
   --  True if a source has been set, so that Realtime can be called.

   function Realtime return Rose.Words.Word_64;
   --  Nanoseconds since 1970-01-01 00:00:00 UTC, from the source. It
   --  raises Program_Error if there is none.

   procedure Set_Monotonic (Source : Reader);
   --  Use Source for Monotonic.

   function Has_Monotonic return Boolean;

   function Monotonic return Rose.Words.Word_64;
   --  Nanoseconds that never go backwards, including across a restore
   --  (ADR 0020). It raises Program_Error if there is no source.

   type Waiter is access procedure (Deadline : Rose.Words.Word_64);
   --  Wait until Monotonic is at least Deadline.

   procedure Set_Waiter (Wait : Waiter);

   function Can_Wait return Boolean;
   --  True if a waiter and a monotonic source have been set, so that
   --  Wait_Until can be called.

   procedure Wait_Until (Deadline : Rose.Words.Word_64);
   --  Wait until Monotonic is at least Deadline. It raises Program_Error
   --  if the program has no clock or no timer.

end Rose.Clock_Source;
