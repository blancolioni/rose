--  How long the processes that take interrupts wait during a checkpoint,
--  and why, for the serial log (#2113).
--
--  A process that takes interrupts has to read its device before the
--  device's buffer fills: QEMU's keyboard queue holds 16 bytes, and keys
--  after that are lost. ADR 0030 lets processes run through a checkpoint,
--  but keys are still lost in some long ones. This says, at the end of
--  each checkpoint, which process was held up, for how long, and in which
--  state, so that the run that loses keys also says why.
--
--  From Start to Stop, a process is watched once it is sent an interrupt,
--  or is called by a watched process, so the chain of calls that a
--  driver makes (ps2 to input to the console) is watched too. At each
--  clock tick, each watched process's state is counted:
--
--  * running;
--  * ready, but not chosen, since a process of higher priority ran;
--  * waiting for mem to serve a fault, which is Interrupted in the
--    process table, either before mem has taken the fault (Fault_Pending)
--    or after mem has taken it and holds it (ADR 0030, section 7);
--  * waiting for the reserve of copies or the list of written pages
--    (Checkpoint_Page_Fault, ADR 0030, section 6);
--  * waiting for the reply to a call.
--
--  A process that waits to receive is idle, and isn't counted. An
--  interrupt that arrives while its process can't take it is noted, and
--  the longest wait until the process takes one is kept.
--
--  Stop reports each watched process whose interrupt waited, or which
--  itself waited, for at least Report_Ticks. A checkpoint that holds no
--  one up reports nothing.

package Rose.Kernel.Processes.Checkpoint_Waits is

   Report_Ticks : constant := 10;
   --  100 ms: a key every 0.15 s fills QEMU's queue in about a second, so
   --  this is well below a wait that loses keys, and well above the
   --  usual wait of a tick or two.

   procedure Start;
   --  A checkpoint begins: forget what the last one watched, and watch
   --  from now.

   procedure Stop;
   --  The checkpoint ends: report the processes that were held up, and
   --  stop watching.

   procedure Interrupt_Arrived
     (Pid   : Process_Id;
      Taken : Boolean);
   --  An interrupt arrived for Pid. Taken is True if Pid takes it now,
   --  or False if it waits until Pid next receives.

   procedure Interrupt_Taken (Pid : Process_Id);
   --  Pid is sent an interrupt.

   procedure Called (Caller, Server : Process_Id);
   --  Caller calls Server.

   procedure Tick;
   --  A clock tick.

end Rose.Kernel.Processes.Checkpoint_Waits;
