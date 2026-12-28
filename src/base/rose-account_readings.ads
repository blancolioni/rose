with Rose.Words;

--  An account's caps, and what reading one gives (ADR 0081, section 5;
--  #2365).
--
--  The kernel cap Processes.Accounting_Service makes an account, and
--  replies with four caps to it, in this order: Read, Release, Charge
--  and Stop. Each is an account cap whose endpoint is the one below.
--
--  A word sent to Processes.Accounting_Service asks for a trace of that
--  many pages, at most Max_Trace_Pages (ADR 0081, section 7; #2413). One
--  account at a time has a trace: while another has one, making an
--  account with a trace fails with Request_Would_Block.

package Rose.Account_Readings is

   Read_Endpoint    : constant := 1;
   --  Fill the writable buffer sent, of at least Reading_Bytes, with an
   --  Account_Reading.
   --
   --  With a word, read the trace instead: fill the buffer with as many
   --  Trace_Records as it holds, from the record whose number, from zero,
   --  is the word. The reply has three words: the records copied, the
   --  records that the trace holds, and the records that it dropped. All
   --  three are zero for an account without a trace.

   Release_Endpoint : constant := 2;
   --  Free the account. Each of its caps fails after this, with
   --  Invalid_Object, as it does after a restore: accounts aren't saved
   --  in a checkpoint.

   Charge_Endpoint  : constant := 3;
   --  Charge the caller to the account, until it invokes Stop, for a
   --  span of its own work: petal while it launches a stage (ADR 0081,
   --  section 2). Meanwhile a call it makes carries the account, and a
   --  process it creates is charged to the account for good.

   Stop_Endpoint    : constant := 4;
   --  Charge the caller again to what it was charged to before Charge.
   --  Nothing happens if it isn't charged by Charge.

   Max_Served : constant := 16;

   type Served_Time is
      record
         Endpoint : Rose.Words.Word_64;
         Cycles   : Rose.Words.Word_64;
      end record
     with Pack, Size => 128;
   --  Cycles that other processes spent serving the account's calls to
   --  Endpoint, an endpoint id that Rose.Endpoint_Names can name.

   type Served_Array is array (1 .. Max_Served) of Served_Time
     with Pack, Size => Max_Served * 128;

   Reading_Bytes : constant := 64 + Max_Served * 16;

   type Account_Reading is
      record
         Cycles         : Rose.Words.Word_64;
         Calls          : Rose.Words.Word_64;
         Read_Faults    : Rose.Words.Word_64;
         Write_Faults   : Rose.Words.Word_64;
         Execute_Faults : Rose.Words.Word_64;
         Other_Served   : Rose.Words.Word_64;
         Served_Count   : Rose.Words.Word_64;
         Reserved       : Rose.Words.Word_64;
         Served         : Served_Array;
      end record
     with Pack, Size => Reading_Bytes * 8;
   --  Cycles of the time-stamp counter while a process charged to the
   --  account ran, the calls those processes made, and their page faults
   --  by access. Served (1 .. Served_Count) is the time other processes
   --  spent serving them, for the endpoints served longest, largest
   --  first; Other_Served is the time for all other endpoints. The
   --  kernel keeps more endpoints than it reports, and when those are all
   --  in use, it moves the smallest to the rest, so an endpoint's entry
   --  never includes another's time, but one that was moved and served
   --  again has lost what went to the rest. Reserved is zero.

   Max_Trace_Pages    : constant := 64;
   --  The largest trace, in pages of 4 KiB.

   Trace_Record_Bytes : constant := 24;

   Trace_Created : constant := 1;
   --  Process, charged to the account, was made by Other.

   Trace_Serve   : constant := 2;
   --  Process starts to serve the account's call to endpoint Value from
   --  Other.

   Trace_Fault   : constant := 3;
   --  Process starts to serve Other's page fault, as mem does; Value is
   --  the endpoint, Processes.Memory.Page_Fault.

   Trace_End     : constant := 4;
   --  Process ends the serving that it started last: it replied, or
   --  received again.

   Trace_Run     : constant := 5;
   --  Process, charged to the account or serving it, ran for Value cycles
   --  up to Counter.

   type Trace_Record is
      record
         Counter  : Rose.Words.Word_64;
         Value    : Rose.Words.Word_64;
         Kind     : Rose.Words.Word_16;
         Process  : Rose.Words.Word_16;
         Other    : Rose.Words.Word_16;
         Reserved : Rose.Words.Word_16;
      end record
     with Pack, Size => Trace_Record_Bytes * 8;
   --  A trace record: the time-stamp counter's value when it was written,
   --  and what happened (Trace_Created ...). Process and Other are
   --  processes by their number in the trace, from 1, in the order that
   --  the trace first met them, or zero for none: a trace names no pids,
   --  and shows a server only by the interfaces it serves (ADR 0081,
   --  section 3). A process made into the account always has a new
   --  number. Reserved is zero.

   type Trace_Record_Array is
     array (Positive range <>) of Trace_Record
     with Component_Size => Trace_Record_Bytes * 8;

end Rose.Account_Readings;
