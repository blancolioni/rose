--  Rose: System.Relative_Delays, which the compiler calls for a delay
--  statement in a program without tasking. GNAT has it in its tasking
--  run-time library, which the userland run-time system doesn't have
--  (ADR 0043). Delay_For goes through System.OS_Primitives.Timed_Delay,
--  which raises Program_Error until Rose has delays (#363). HAC (#1332)
--  needs it to be built: its interpreter delays for a program's delay
--  statements.

package System.Relative_Delays is

   procedure Delay_For (D : Duration);
   --  Delay the program for D.

end System.Relative_Delays;
