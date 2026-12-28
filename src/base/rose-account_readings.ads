with Rose.Words;

--  An account's caps, and what reading one gives (ADR 0081, section 5;
--  #2365).
--
--  The kernel cap Processes.Accounting_Service makes an account, and
--  replies with four caps to it, in this order: Read, Release, Charge
--  and Stop. Each is an account cap whose endpoint is the one below.

package Rose.Account_Readings is

   Read_Endpoint    : constant := 1;
   --  Fill the writable buffer sent, of at least Reading_Bytes, with an
   --  Account_Reading.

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

end Rose.Account_Readings;
