package Rose.Signals
  with Pure
is

   --  The signal bits of a process (ADR 0006). Bits 0 to 7 are the named
   --  signals, which the system defines, and bits 8 to 31 are the
   --  process's own, which it gives their meaning. This package is where
   --  each named signal's bit is defined (ADR 0006, section 2; #1075).

   Interrupt_Signal : constant := 0;
   --  Ctrl-C: stop what you are doing. If the process doesn't handle it,
   --  it is ended.

   Terminate_Signal : constant := 1;
   --  Please exit. If the process doesn't handle it, it is ended.

   Stop_Signal      : constant := 2;
   --  Ctrl-Z. If the process doesn't handle it, it is suspended until it
   --  is continued (#1622). One that handles it suspends itself, when it
   --  is ready, with Rose.System_Calls.Suspend_Self.

   Restored_Signal  : constant := 3;
   --  The process has been restored. Only the kernel sends it (#1077).

   --  Bits 4 to 7 are reserved.

   Last_Named_Signal : constant := 7;
   First_Own_Signal  : constant := 8;
   Last_Signal       : constant := 31;

   subtype Signal_Bit is Natural range 0 .. Last_Signal;
   subtype Named_Signal is Signal_Bit range 0 .. Last_Named_Signal;
   subtype Own_Signal is Signal_Bit range First_Own_Signal .. Last_Signal;

end Rose.Signals;
