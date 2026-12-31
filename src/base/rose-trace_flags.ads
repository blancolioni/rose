--  A process's trace flags (ADR 0083, section 1; #2426): what the kernel
--  logs for it while the system runs. Each is a bit of the word that the
--  kernel cap Process_Trace sets and reads. A command-line flag means the
--  bit for every process: log-invocation is Calls, log-reply Replies,
--  log-page-faults Page_Faults, log-port-io Port_IO and trace-launch
--  Events. trace-object-id=N gives the process with object id N
--  All_But_Children from its start. The flags aren't saved in a
--  checkpoint: at a restore every process starts with none.

package Rose.Trace_Flags is

   Calls       : constant := 1;
   --  Each call and send that the process makes, and each message
   --  delivered to it.

   Replies     : constant := 2;
   --  Each reply that the process sends or receives.

   Page_Faults : constant := 4;
   --  Each page fault of the process, and its resolution.

   Port_IO     : constant := 8;
   --  Each architecture call that the process makes.

   Events      : constant := 16;
   --  The kernel's launch events for the process, and the events that it
   --  sends with Rose.Trace.

   Children    : constant := 32;
   --  Nothing itself: a process that this process creates starts with
   --  the same flags, and so does one created by a server while it serves
   --  this process's call.

   All_Flags        : constant := 63;
   All_But_Children : constant := 31;

end Rose.Trace_Flags;
