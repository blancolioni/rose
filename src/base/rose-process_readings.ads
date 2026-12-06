with Rose.Limits;
with Rose.Words;

--  What the kernel says about each process in its table, for observing
--  the system (ADR 0054, sections 3 and 4). Init's Process_Readings cap
--  fills a page of these. The kernel only counts: rates are two readings
--  apart, worked out by whoever reads them.

package Rose.Process_Readings is

   Reading_Bytes : constant := 64;

   type Process_Reading is
      record
         Oid         : Rose.Words.Word_64;
         Name        : String (1 .. 16);
         State       : Rose.Words.Word_8;
         Priority    : Rose.Words.Word_8;
         Flags       : Rose.Words.Word_16;
         Faults      : Rose.Words.Word_32;
         CPU_Ticks   : Rose.Words.Word_64;
         Invocations : Rose.Words.Word_64;
         Received    : Rose.Words.Word_64;
         Age_Ticks   : Rose.Words.Word_64;
      end record
     with Pack, Size => Reading_Bytes * 8;
   --  Oid is the process's object id, and Name its name, padded with
   --  spaces. State is one of the states below, and Flags a set of the
   --  flags below. Faults is the page faults it has taken, the low 32
   --  bits of the count. CPU_Ticks is the clock ticks charged to the process
   --  while it ran: the idle process, object id 1, has the ticks when no
   --  process ran. Invocations is the caps it has invoked, and Received
   --  the messages delivered to it: calls, sends, interrupts, timeouts
   --  and signals, but not replies. Age_Ticks is the
   --  ticks since it was created. All four count over the process's
   --  whole life, across restores, and the ticks while the machine was
   --  off are not counted.

   Readings_Per_Page : constant := Rose.Limits.Page_Size / Reading_Bytes;

   type Process_Reading_Array is
     array (1 .. Readings_Per_Page) of Process_Reading
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  States: the kernel's own, by position.

   Starting    : constant := 1;
   Ready       : constant := 2;
   Running     : constant := 3;
   Blocked     : constant := 4;
   Interrupted : constant := 5;
   Faulted     : constant := 6;
   Killed      : constant := 7;

   --  Flags.

   Persistent_Flag    : constant := 1;
   --  The process is saved in a checkpoint. A boot module, or a
   --  transient process (#524), isn't.

   Boot_Module_Flag   : constant := 2;
   Receiving_Flag     : constant := 4;
   --  The process waits to receive a message.

   Waiting_Reply_Flag : constant := 8;
   --  The process waits for the reply to a call.

   Waiting_Page_Flag  : constant := 16;
   --  The process waits for mem to give it a page.

end Rose.Process_Readings;
