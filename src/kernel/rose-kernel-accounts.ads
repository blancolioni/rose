with Rose.Account_Readings;
with Rose.Objects;
with Rose.Words;

--  Accounts collect what a command causes (ADR 0081): the cycles of the
--  processes charged to an account, the calls they make, their page faults
--  by access, and the cycles that other processes spend serving them, by
--  the endpoint of the call served.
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
   --  True if Account refers to an account in use.

   function Allocate return Account_Reference;
   --  A new account, with every count zero, or No_Account if all are in
   --  use.

   procedure Release (Account : Account_Reference);
   --  Account is no longer in use, and every reference to it refers to
   --  nothing. Nothing happens if it already doesn't.

   procedure Charge_Cycles
     (Charged  : Account_Reference;
      Served   : Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
      Cycles   : Rose.Words.Word_64);
   --  A process charged to Charged, and serving Served's call to Endpoint,
   --  ran for Cycles. They count as Charged's cycles, and as Served's
   --  served time for Endpoint, unless Served is Charged: a process's time
   --  is served time only for an account that it isn't charged to.

   procedure Count_Call (Account : Account_Reference);
   --  A process charged to Account made a call.

   procedure Count_Fault
     (Account : Account_Reference;
      Write   : Boolean;
      Execute : Boolean);
   --  A process charged to Account took a page fault, to write, to
   --  execute, or else to read.

private

   type Account_Reference is new Rose.Words.Word_32;
   --  The account's index in the low eight bits, from 1, and its
   --  generation in the rest; zero for none.

   No_Account : constant Account_Reference := 0;

end Rose.Kernel.Accounts;
