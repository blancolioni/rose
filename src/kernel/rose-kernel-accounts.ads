with System;

with Rose.Account_Readings;
with Rose.Objects;
with Rose.Words;

--  Accounts collect what a command causes (ADR 0081): the cycles of the
--  processes charged to an account, the calls they make, their page faults
--  by access, and the cycles that other processes spend serving them, by
--  the endpoint of the call served.
--
--  One account at a time can also have a trace (ADR 0081, section 7;
--  #2413): a record of each process created into it, each serving of its
--  calls and faults and the end of each, and each run of a process
--  charged to it or serving it. The records are kept in kernel heap pages,
--  taken as the trace fills, and nothing is printed.
--
--  The table is the kernel's own, outside the process entries, so a
--  checkpoint never saves it: after a restore, every account is gone.

package Rose.Kernel.Accounts is

   Max_Accounts : constant := 64;
   --  Accounts at once (ADR 0081, section 5).

   Max_Served   : constant := 16;
   --  Served-time entries that reading an account gives, besides the one
   --  for the rest (ADR 0081, section 3): the largest.

   Max_Tracked  : constant := 2 * Max_Served;
   --  Served-time entries that an account keeps. When they are all in use
   --  and another endpoint is served, the smallest goes to the rest, so
   --  that the largest stay, and no endpoint's time is counted as
   --  another's (#2365).

   type Account_Reference is private;
   --  An account and its generation, so that a reference to an account
   --  that has been released, and perhaps made again, refers to nothing.

   No_Account : constant Account_Reference;

   function Is_Valid (Account : Account_Reference) return Boolean;
   --  True if Account refers to an account in use.

   function To_Object_Id
     (Account : Account_Reference)
      return Rose.Objects.Object_Id;
   --  The payload of a cap to Account.

   function From_Object_Id
     (Id : Rose.Objects.Object_Id)
      return Account_Reference;
   --  The account that a cap's payload refers to, which may not be valid.

   procedure Read
     (Account : Account_Reference;
      Reading : out Rose.Account_Readings.Account_Reading);
   --  Account's counts, or zeros if it isn't valid. Its served time is
   --  the Max_Served largest entries, largest first, and the rest.

   function Can_Trace return Boolean;
   --  True if no account has a trace, so that Allocate can make one with
   --  a trace.

   function Allocate (Trace_Pages : Natural := 0) return Account_Reference;
   --  A new account, with every count zero, or No_Account if all are in
   --  use. If Trace_Pages isn't zero, the account has a trace of up to
   --  that many pages, at most Rose.Account_Readings.Max_Trace_Pages, and
   --  Allocate gives No_Account unless Can_Trace.

   procedure Release (Account : Account_Reference);
   --  Account is no longer in use, and every reference to it refers to
   --  nothing. Its trace's pages go back to the heap. Nothing happens if
   --  it already doesn't.

   procedure Charge_Cycles
     (Charged  : Account_Reference;
      Served   : Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
      Process  : Rose.Words.Word;
      Cycles   : Rose.Words.Word_64);
   --  Process, charged to Charged, and serving Served's call to Endpoint,
   --  ran for Cycles. They count as Charged's cycles, and as Served's
   --  served time for Endpoint, unless Served is Charged: a process's time
   --  is served time only for an account that it isn't charged to. If
   --  either has the trace, the run is traced.

   procedure Count_Call (Account : Account_Reference);
   --  A process charged to Account made a call.

   procedure Count_Fault
     (Account : Account_Reference;
      Write   : Boolean;
      Execute : Boolean);
   --  A process charged to Account took a page fault, to write, to
   --  execute, or else to read.

   procedure Trace_Created
     (Account : Account_Reference;
      Child   : Rose.Words.Word;
      Creator : Rose.Words.Word);
   --  Creator made Child, which is charged to Account. Child is new to
   --  the trace, even if its pid was another process's before.

   procedure Trace_Serve
     (Account  : Account_Reference;
      Server   : Rose.Words.Word;
      Caller   : Rose.Words.Word;
      Endpoint : Rose.Objects.Endpoint_Id;
      Fault    : Boolean);
   --  Server starts to serve Account's call to Endpoint from Caller, or
   --  Caller's page fault if Fault.

   procedure Trace_End
     (Account : Account_Reference;
      Server  : Rose.Words.Word);
   --  Server no longer serves Account's call.

   procedure Read_Trace
     (Account : Account_Reference;
      First   : Natural;
      Into    : System.Address;
      Room    : Natural;
      Copied  : out Natural;
      Written : out Natural;
      Dropped : out Natural);
   --  Copy Account's trace records from record First, counting from zero,
   --  to Into, as many as there are, up to Room. Written is how many the
   --  trace holds, and Dropped how many didn't fit; all three are zero if
   --  Account has no trace.

private

   type Account_Reference is new Rose.Words.Word_32;
   --  The account's index in the low eight bits, from 1, and its
   --  generation in the rest; zero for none.

   No_Account : constant Account_Reference := 0;

end Rose.Kernel.Accounts;
