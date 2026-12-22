with Rose.Capabilities;

package Rose.Timer is

   --  The timer service, for delays (ADR 0043, section 4; #363). A program
   --  gets the cap from its Time.Timer_Service role, which the generated
   --  main opens, and then a delay waits on the timer through Rose.Threads:
   --  `delay`, and Rose.Threads.Delay_Until and Delay_For. A delay also
   --  needs the clock, from the Time.Clock_Service role, and the
   --  Caps.Create_Signal and Caps.Create_Endpoint roles, for the signal
   --  that the timer sends and the receive that waits for it.

   procedure Open (Timer : Rose.Capabilities.Capability);
   --  Use Timer, a cap for the Timer interface, for delays.

   function Is_Open return Boolean;

end Rose.Timer;
