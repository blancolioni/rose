--  Rose's System.OS_Primitives: what Ada.Calendar needs.
--
--  GCC's is a binding to the POSIX clock and to nanosleep. Rose has
--  neither. Clock reads the real time from the source that Rose.Clock
--  registers (Rose.Clock_Source), and a delay waits through the waiter
--  that Rose.Timer registers there, which is Rose.Threads.Delay_Until
--  (#497, #363).

package System.OS_Primitives is
   pragma Preelaborate;

   Max_Sensible_Delay : constant Duration :=
                          Duration'Min (183 * 24 * 60 * 60.0,
                                        Duration'Last);

   Max_System_Delay : constant Duration := Max_Sensible_Delay;

   procedure Initialize;
   --  Does nothing. Ada.Calendar calls it when it is elaborated.

   function Clock return Duration;
   --  The real time, as seconds since 1970-01-01 00:00:00 UTC. It raises
   --  Program_Error if no program has opened the clock (Rose.Clock.Open).

   Relative          : constant := 0;
   Absolute_Calendar : constant := 1;
   Absolute_RT       : constant := 2;

   procedure Timed_Delay (Time : Duration; Mode : Integer);
   --  Wait for Time: a Relative interval, an Absolute_Calendar time, or a
   --  time of the monotonic clock, Absolute_RT. A calendar time is turned
   --  into a monotonic one when the delay starts. It raises Program_Error
   --  if the program has no clock or no timer: Ada.Calendar.Delays needs
   --  the Time.Clock_Service and Time.Timer_Service roles.

end System.OS_Primitives;
