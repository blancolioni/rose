with Rose.Capabilities;
with Rose.Objects;

package Text_Console.Interrupts is

   --  The signal cap that Ctrl-C invokes (#1076): Terminal.Set_Interrupt
   --  sets it, and the line discipline sends it when Ctrl-C is typed,
   --  with line editing on or off (#1579). The cap is in memory that
   --  checkpoints save, so that it still names the cap in the console's
   --  table after a restore.

   procedure Set (Signal : Rose.Capabilities.Capability);
   --  Send Signal from now on, and delete the cap set before. The null
   --  cap sets none.

   function Current return Rose.Capabilities.Capability;
   --  The cap that Set set, or null: the console hands it over to a new
   --  version of itself (#1094).

   procedure Drop (Signal : Rose.Capabilities.Capability);
   --  Delete Signal, unless it is the null cap: a cap that the console
   --  was given but doesn't keep, such as one for its lock screen.

   procedure Hold (Held : Boolean);
   --  While Held, Send does nothing: the console is locked, and Ctrl-C is
   --  typed at the lock screen, not to the session.

   procedure Set_Reader (Identifier : Rose.Objects.Capability_Identifier);
   --  The session's terminal is the object Identifier of the console's
   --  server.

   function Send return Boolean;
   --  Invoke the cap, unless there is none, or it is held. Invoking a
   --  signal cap never waits. Then, unless the kernel says that the
   --  cap's process ignores Interrupt (#1663), fail the reads that the
   --  session's terminal holds with Closed: they are the foreground
   --  job's, which Interrupt has ended or cut short, so none waits for
   --  them, and a read held for an ended job would take the next line
   --  typed (#1076). True if the reads were failed: Ctrl-C reached a
   --  process that doesn't ignore it. False if there was no cap, it was
   --  held, or its process ignores Interrupt, so that Ctrl-C reached
   --  nothing, and is a key for Read_Key (#1579).

end Text_Console.Interrupts;
