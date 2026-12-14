with Rose.Capabilities;

package Text_Console.Interrupts is

   --  The signal cap that Ctrl-C invokes (#1076): Terminal.Set_Interrupt
   --  sets it, and the line discipline sends it when Ctrl-C is typed
   --  with line editing on. The cap is in memory that checkpoints save,
   --  so that it still names the cap in the console's table after a
   --  restore.

   procedure Set (Signal : Rose.Capabilities.Capability);
   --  Send Signal from now on, and delete the cap set before. The null
   --  cap sets none.

   procedure Drop (Signal : Rose.Capabilities.Capability);
   --  Delete Signal, unless it is the null cap: a cap that the console
   --  was given but doesn't keep, such as one for its lock screen.

   procedure Hold (Held : Boolean);
   --  While Held, Send does nothing: the console is locked, and Ctrl-C is
   --  typed at the lock screen, not to the session.

   procedure Send;
   --  Invoke the cap, unless there is none, or it is held. Invoking a
   --  signal cap never waits.

end Text_Console.Interrupts;
