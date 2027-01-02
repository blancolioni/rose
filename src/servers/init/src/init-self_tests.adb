with Interfaces;
with System;
with System.Storage_Elements;

with Rose.Account_Readings;
with Rose.Cap_Readings;
with Rose.Invocation;
with Rose.Launch_Calls;
with Rose.Launch_Manifests;
with Rose.System_Calls;

with Rose.Init_Capabilities;
with Rose.Interfaces.Processes.Memory;
with Rose.Interfaces.Processes.Memory_Observer.Client;
with Rose.Interfaces.Processes.Record_Swapper.Client;
with Rose.Interfaces.Storage.Store_Observer.Client;
with Rose.Interfaces.Checkpoints.Log_Observer.Client;
with Rose.Interfaces.Processes.System_Statistics.Client;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Time.Zone.Client;
with Rose.Interfaces.Time.Zones.Client;
with Rose.Interfaces.Time.Zones_Admin.Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Packages.User_Layers.Client;
with Rose.Interfaces.Users.User.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Processes.Observer.Client;
with Rose.Interfaces.Processes.Tracer.Client;
with Rose.Interfaces.Processes.Observing.Client;
with Rose.Interfaces.Storage.Store.Client;
with Rose.Limits;
with Rose.Process_Readings;
with Rose.Interfaces.Devices.Pci_Bus.Client;
with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Caps.Constructor.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Common.Named.Client;
with Rose.Interfaces.Storage.Process_Banks.Client;
with Rose.Interfaces.Caps.Releasable_Cap_Set.Client;
with Rose.Interfaces.Processes.Replacement.Client;
with Rose.Interfaces.Processes.Replacer.Client;
with Rose.Objects;
with Rose.Trace_Flags;

with Init.Boot_Steps;
with Init.Calls;
with Init.Grants;
with Init.Installer;

package body Init.Self_Tests is

   use all type Rose.Launch_Manifests.Entry_Kind;
   use type Rose.Capabilities.Capability;

   Completed : constant Rose.Words.Word := 0;
   --  The first word of a command's reply when it completes
   --  (Rose.Command_Line.Launch).

   Max_Depth : constant := 8;
   --  How far down a capability can be derived.

   NL : constant Character := Character'Val (10);

   Account_Buffer : Rose.Account_Readings.Account_Reading
     with Alignment => 4096;
   --  An account's reading (#2365), at library level too.

   Trace_Buffer_Bytes : constant :=
     4096 / Rose.Account_Readings.Trace_Record_Bytes
       * Rose.Account_Readings.Trace_Record_Bytes;

   Trace_Buffer : Rose.Account_Readings.Trace_Record_Array
     (1 .. Trace_Buffer_Bytes / Rose.Account_Readings.Trace_Record_Bytes)
     with Alignment => 4096;
   --  A page of an account's trace (#2413).

   Readings_Buffer : Rose.Process_Readings.Process_Reading_Array
     with Alignment => Rose.Limits.Page_Size;
   --  At library level, since init's stack is small.

   Caps_Buffer : Rose.Cap_Readings.Cap_Reading_Array
     with Alignment => Rose.Limits.Page_Size;
   --  The same, for Process_Caps_Test.

   subtype Chain_Index is Natural range 0 .. Max_Depth + 1;
   type Chain_Array is
     array (Chain_Index) of Rose.Capabilities.Capability;

   procedure Call_On
     (Cap    : Rose.Capabilities.Capability;
      Target : Rose.Capabilities.Capability);
   --  Invoke Cap with Target as its one capability, and ignore the reply.

   function Derive
     (Derive_Cap : Rose.Capabilities.Capability;
      Cap        : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  A derived copy of Cap, or the null capability if there is none.

   procedure Kernel_Call
     (Kernel_Cap : Rose.Capabilities.Capability;
      First      : Rose.Capabilities.Capability;
      Second     : Rose.Capabilities.Capability;
      Success    : out Boolean;
      Result     : out Rose.Words.Word);
   --  Invoke one of init's handover caps (ADR 0032) with the processes
   --  that First and Second, unless it is null, name. Success is False if
   --  the kernel refused, and Result is the reply's data word, or 0.

   function Launch_Open_Hold_Server
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Name            : String;
      Bank            : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Launch the command Name, found through Find_Cap, hold_open_server or
   --  hold_open_lost (#1068), with Create_Endpoint for its role, in Bank,
   --  or in init's own bank if it is null, and return its Open_Hold
   --  interface, or null if it didn't start.

   function Launch_Probe
     (Launch_Cap      : Rose.Capabilities.Capability;
      Bank            : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Number          : Natural;
      Target          : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Launch swap_probe through Launch_Cap, against Bank, with Number and
   --  Target, and return its Named interface, or the null cap if it did
   --  not start.

   Probe_Page_Limit   : constant := 2048;
   Probe_Region_Limit : constant := 128;
   --  The swap test's bank, which holds three probes.

   Page_Probe_Page_Limit : constant :=
                             Rose.Limits.Min_Memory_MB * 640 + 4_096;
   --  The page test's bank: each of its two probes has one and a
   --  quarter times Rose.Limits.Min_Memory_MB of bss, whose storage
   --  the store reserves when it is launched (#973), and 16 MiB more
   --  for their code and data.

   Hold_Pages_Page_Limit : constant :=
                             Rose.Limits.Min_Memory_MB * 384 + 1_024;
   --  Hold_pages' bank: its bss, one and a half times
   --  Rose.Limits.Min_Memory_MB, and 4 MiB for its code and data.

   Test_Page_Limit   : constant := 16;
   Test_Region_Limit : constant := 8;
   --  The test bank's limits: the shared segment test reserves one
   --  region of two pages (ADR 0025), and the region reuse test two
   --  regions of a page (#967).

   function Replace
     (Replace_Process : Rose.Capabilities.Capability;
      Control         : Rose.Capabilities.Capability;
      Program         : Rose.Capabilities.Capability;
      Results         : Natural)
      return Boolean;
   --  Replace the process whose Replaceable interface is Control, as an
   --  updater does (ADR 0032, section 1), through Replace_Process, mem's
   --  Replacer. The new version is the command whose Launch interface is
   --  Program, launched against the replacement's bank. Its launch call
   --  sends Control as its Previous, by name, and nothing else, which it
   --  takes from the old version (#901, ADR 0052), and expects Results
   --  caps back. True if it committed.

   procedure Report_Check
     (Output : Rose.Capabilities.Capability;
      Test   : String;
      Name   : String;
      Ok     : Boolean);
   --  Write "Test test: Name: ok", or ": FAIL", to Output in one
   --  call, so that another process's output can't land inside the line,
   --  where the boot tests' patterns would miss it.

   function Run_Echo
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean;
   --  Launch echo -n, found through Find_Cap, with no words, so that it
   --  writes nothing to Standard_Output; True if it completed.

   function Test_Bank return Rose.Capabilities.Capability;
   --  A new sub-bank of the system bank, or the null cap if there is no
   --  system bank.

   function Works
     (Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  A call through Cap, a copy of the registry's capability, is
   --  answered.

   ---------------------
   -- Accounting_Test --
   ---------------------

   function Accounting_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      use type Rose.Words.Word_16;
      use type Rose.Words.Word_64;

      type Account_Caps is array (1 .. 4) of Rose.Capabilities.Capability;
      --  An account's Read, Release, Charge and Stop caps.

      Trace_Pages : constant := 32;
      --  Room for about 5,400 records, more than launching echo makes.

      Passed  : Boolean := True;
      Account : Account_Caps :=
                  (others => Rose.Capabilities.Null_Capability);
      Second  : Account_Caps :=
                  (others => Rose.Capabilities.Null_Capability);
      Read_Cap    : Rose.Capabilities.Capability renames Account (1);
      Release_Cap : Rose.Capabilities.Capability renames Account (2);
      Charge_Cap  : Rose.Capabilities.Capability renames Account (3);
      Stop_Cap    : Rose.Capabilities.Capability renames Account (4);
      R           : Rose.Account_Readings.Account_Reading
        renames Account_Buffer;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Invoke (Cap : Rose.Capabilities.Capability) return Boolean;
      --  Invoke Cap with nothing; True if it didn't fail.

      function Make
        (Pages : Rose.Words.Word;
         Into  : out Account_Caps)
         return Boolean;
      --  Make an account, with a trace of Pages pages if Pages isn't zero,
      --  and put its caps in Into; True if it was made.

      function Read return Boolean;
      --  Read the account into Account_Buffer; True if it didn't fail.

      procedure Read_Trace (Cap : Rose.Capabilities.Capability);
      --  Read the trace of the account whose Read cap is Cap, and check it
      --  as it comes.

      procedure Release (Caps : in out Account_Caps);
      --  Release the account that Caps are to, and delete them.

      --  What Read_Trace found.

      Written    : Natural := 0;
      Dropped    : Natural := 0;
      Records    : Natural := 0;
      Created    : Natural := 0;
      Serves     : Natural := 0;
      Faults     : Natural := 0;
      Ends       : Natural := 0;
      Runs       : Natural := 0;
      Run_Cycles : Rose.Words.Word_64 := 0;
      In_Order   : Boolean := True;
      Paired     : Boolean := True;
      Named      : Boolean := True;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "accounting", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ------------
      -- Invoke --
      ------------

      function Invoke (Cap : Rose.Capabilities.Capability) return Boolean is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Cap);
         Rose.System_Calls.Invoke_Capability (Params);
         return not Params.Control.Flags (Rose.Invocation.Error);
      end Invoke;

      ----------
      -- Make --
      ----------

      function Make
        (Pages : Rose.Words.Word;
         Into  : out Account_Caps)
         return Boolean
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Into := (others => Rose.Capabilities.Null_Capability);
         Rose.System_Calls.Initialize_Send
           (Params, Rose.Init_Capabilities.Account_Service_Cap);
         if Pages /= 0 then
            Rose.System_Calls.Send_Word (Params, Pages);
         end if;
         Rose.System_Calls.Receive_Caps (Params, 4);
         Rose.System_Calls.Invoke_Capability (Params);
         if Params.Control.Flags (Rose.Invocation.Error)
           or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
         then
            return False;
         end if;
         for I in Into'Range loop
            Into (I) :=
              Params.Caps (Rose.Invocation.Capability_Index (I - 1));
         end loop;
         return (for all Cap of Into =>
                   Cap /= Rose.Capabilities.Null_Capability);
      end Make;

      ----------
      -- Read --
      ----------

      function Read return Boolean is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Read_Cap);
         Rose.System_Calls.Send_Buffer
           (Params, Rose.Account_Readings.Reading_Bytes,
            Account_Buffer'Address, Writable => True);
         Rose.System_Calls.Invoke_Capability (Params);
         return not Params.Control.Flags (Rose.Invocation.Error);
      end Read;

      ----------------
      -- Read_Trace --
      ----------------

      procedure Read_Trace (Cap : Rose.Capabilities.Capability) is
         Last_Counter : Rose.Words.Word_64 := 0;
         Serving      : array (Rose.Words.Word_16 range 0 .. 255)
                          of Boolean := (others => False);
         --  Whether each process of the trace serves, by its number,
         --  which is at most 255: a serving starts only when none is open,
         --  and an end ends one.
      begin
         Written := 0;
         Dropped := 0;
         Records := 0;
         Created := 0;
         Serves := 0;
         Faults := 0;
         Ends := 0;
         Runs := 0;
         Run_Cycles := 0;
         In_Order := True;
         Paired := True;
         Named := True;

         loop
            declare
               Params : aliased Rose.Invocation.Invocation_Record;
               Copied : Natural;
            begin
               Rose.System_Calls.Initialize_Send (Params, Cap);
               Rose.System_Calls.Send_Word
                 (Params, Rose.Words.Word (Records));
               Rose.System_Calls.Send_Buffer
                 (Params, Trace_Buffer_Bytes,
                  Trace_Buffer'Address, Writable => True);
               Rose.System_Calls.Receive_Words (Params, 3);
               Rose.System_Calls.Invoke_Capability (Params);
               exit when Params.Control.Flags (Rose.Invocation.Error)
                 or else not Params.Control.Flags
                   (Rose.Invocation.Send_Words);

               Copied := Natural (Params.Data (0));
               Written := Natural (Params.Data (1));
               Dropped := Natural (Params.Data (2));
               exit when Copied = 0 or else Copied > Trace_Buffer'Length;

               for Item of Trace_Buffer (1 .. Copied) loop
                  In_Order := In_Order and then Item.Counter >= Last_Counter;
                  Last_Counter := Item.Counter;
                  Named := Named and then Item.Process in 1 .. 255;

                  case Item.Kind is
                     when Rose.Account_Readings.Trace_Created =>
                        Created := Created + 1;
                        Serving (Item.Process mod 256) := False;
                     when Rose.Account_Readings.Trace_Serve
                        | Rose.Account_Readings.Trace_Fault =>
                        if Item.Kind = Rose.Account_Readings.Trace_Fault then
                           Faults := Faults + 1;
                           Paired := Paired
                             and then Item.Value
                               = Rose.Words.Word_64
                                   (Rose.Interfaces.Processes.Memory
                                      .Page_Fault_Endpoint);
                        else
                           Serves := Serves + 1;
                        end if;
                        Paired := Paired
                          and then not Serving (Item.Process mod 256);
                        Serving (Item.Process mod 256) := True;
                     when Rose.Account_Readings.Trace_End =>
                        Ends := Ends + 1;
                        Paired := Paired
                          and then Serving (Item.Process mod 256);
                        Serving (Item.Process mod 256) := False;
                     when Rose.Account_Readings.Trace_Run =>
                        Runs := Runs + 1;
                        Run_Cycles := Run_Cycles + Item.Value;
                     when others =>
                        Paired := False;
                  end case;
               end loop;

               Records := Records + Copied;
               exit when Records >= Written;
            end;
         end loop;
      end Read_Trace;

      -------------
      -- Release --
      -------------

      procedure Release (Caps : in out Account_Caps) is
      begin

         --  It may have been released already, and then this fails.

         if Caps (2) /= Rose.Capabilities.Null_Capability then
            declare
               Params : aliased Rose.Invocation.Invocation_Record;
            begin
               Rose.System_Calls.Initialize_Send (Params, Caps (2));
               Rose.System_Calls.Invoke_Capability (Params);
            end;
         end if;

         for Cap of Caps loop
            if Cap /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Cap);
               Cap := Rose.Capabilities.Null_Capability;
            end if;
         end loop;
      end Release;

   begin
      Check ("an account is made", Make (0, Account));
      if not Passed then
         return False;
      end if;

      Check ("a new account reads", Read);
      Check ("a new account is zero",
             R.Cycles = 0 and then R.Calls = 0
             and then R.Read_Faults = 0 and then R.Write_Faults = 0
             and then R.Served_Count = 0);

      Check ("init is charged", Invoke (Charge_Cap));
      Check ("echo runs charged",
             Run_Echo (Find_Cap, Standard_Output));
      Check ("init stops being charged", Invoke (Stop_Cap));

      Check ("the account reads", Read);
      Check ("cycles are charged", R.Cycles > 0);
      Check ("calls are charged", R.Calls > 0);
      Check ("faults are charged", R.Read_Faults + R.Write_Faults > 0);
      --  Init calls only exec's Launch: echo, which serves its command
      --  endpoint, is charged to the account, and its time is its own. So
      --  a second endpoint in the served time is one that a server called
      --  while it served the account: exec's elf, or mem's store, or the
      --  store's ata.

      Check ("a chain of calls is served time",
             R.Served_Count in 2 .. Rose.Account_Readings.Max_Served);
      Check ("served time has cycles",
             (for all I in 1 .. Natural (R.Served_Count) =>
                 R.Served (I).Cycles > 0));
      Check ("served time is largest first",
             (for all I in 2 .. Natural (R.Served_Count) =>
                 R.Served (I).Cycles <= R.Served (I - 1).Cycles));

      --  mem serves echo's faults in many short spans, but their total
      --  is among the largest (#2365).

      Check ("mem's page faults are among the largest",
             (for some I in 1 .. Natural (R.Served_Count) =>
                 R.Served (I).Endpoint
                   = Rose.Words.Word_64
                       (Rose.Interfaces.Processes.Memory
                          .Page_Fault_Endpoint)));

      Check ("the account is released", Invoke (Release_Cap));
      Check ("a released account can't be read", not Read);
      Check ("a released account can't be charged",
             not Invoke (Charge_Cap));
      Release (Account);

      --  A trace (ADR 0081, section 7; #2413): what launching echo
      --  caused, record by record.

      Check ("an account is made with a trace", Make (Trace_Pages, Account));
      if not Passed then
         Release (Account);
         return False;
      end if;

      Check ("a second trace is refused", not Make (1, Second));
      Release (Second);
      Check ("an account without a trace is made meanwhile",
             Make (0, Second));
      Read_Trace (Second (1));
      Check ("an account without a trace has no records",
             Written = 0 and then Dropped = 0);
      Release (Second);

      Check ("init is charged to the traced account", Invoke (Charge_Cap));
      Check ("echo runs traced",
             Run_Echo (Find_Cap, Standard_Output));
      Check ("init stops being charged to it", Invoke (Stop_Cap));

      Read_Trace (Read_Cap);
      Check ("the trace has records", Written > 0);
      Check ("the trace reads whole", Records = Written);
      Check ("echo is made into the trace", Created > 0);
      Check ("mem serves faults in the trace", Faults > 0);
      Check ("calls are served in the trace", Serves > 0);
      Check ("servings end", Ends > 0);
      Check ("runs have cycles", Runs > 0 and then Run_Cycles > 0);
      Check ("the counter never goes back", In_Order);
      Check ("each serving ends before the next", Paired);
      Check ("every record names a process", Named);
      Check ("nothing is dropped", Dropped = 0);

      Release (Account);
      Check ("a trace can be made after release", Make (1, Account));
      Release (Account);

      return Passed;
   end Accounting_Test;

   ---------------
   -- Bind_Test --
   ---------------

   function Bind_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Invocation.Invocation_Error;
      subtype Endpoint_Id is Rose.Objects.Endpoint_Id;
      subtype Ids is Rose.System_Calls.Endpoint_Id_Array;

      Interface_Id    : constant Endpoint_Id := 16#2021_B14D_0000_0001#;
      Member_Id       : constant Endpoint_Id := 16#2021_B14D_0000_0002#;
      Outsider_Id     : constant Endpoint_Id := 16#2021_B14D_0000_0003#;
      Undeclared_Id   : constant Endpoint_Id := 16#2021_B14D_0000_0004#;
      Unregistered_Id : constant Endpoint_Id := 16#2021_B14D_0000_0005#;
      --  Init registers the first four, and never the last. Member is in
      --  Interface's set, Outsider is registered and in no set, and
      --  Undeclared is an interface with no members declared.

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Endpoint
        (Id : Endpoint_Id)
         return Rose.Capabilities.Capability;
      --  Register Id in init, and return its endpoint cap.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "bind", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      --------------
      -- Endpoint --
      --------------

      function Endpoint
        (Id : Endpoint_Id)
         return Rose.Capabilities.Capability
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Create_Endpoint);
         Rose.System_Calls.Send_Endpoint (Params, Id);
         Rose.System_Calls.Receive_Caps (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         return Rose.Invocation.Sent_Cap (Params, 0);
      end Endpoint;

      Interface_Cap  : constant Rose.Capabilities.Capability :=
                         Endpoint (Interface_Id);
      Member_Cap     : constant Rose.Capabilities.Capability :=
                         Endpoint (Member_Id);
      Outsider_Cap   : constant Rose.Capabilities.Capability :=
                         Endpoint (Outsider_Id);
      Undeclared_Cap : constant Rose.Capabilities.Capability :=
                         Endpoint (Undeclared_Id);
      Error          : Rose.Invocation.Invocation_Error;
      One            : Rose.Capabilities.Capability_Array (1 .. 1);
      Three          : Rose.Capabilities.Capability_Array (1 .. 3);

   begin
      Check ("registered four endpoints",
             Interface_Cap /= Rose.Capabilities.Null_Capability
             and then Member_Cap /= Rose.Capabilities.Null_Capability
             and then Outsider_Cap /= Rose.Capabilities.Null_Capability
             and then Undeclared_Cap /= Rose.Capabilities.Null_Capability);

      --  An id that init hasn't registered: nothing is declared.

      Rose.System_Calls.Declare_Members
        (Interface_Id, Ids'(Member_Id, Unregistered_Id), Error);
      Check ("declaring an unregistered member fails",
             Error = Rose.Invocation.Invalid_Endpoint);

      Rose.System_Calls.Bind (Interface_Cap, Ids'(1 => Member_Id), One, Error);
      Check ("a failed declaration declares nothing",
             Error = Rose.Invocation.Invalid_Operation
             and then One (1) = Rose.Capabilities.Null_Capability);

      Rose.System_Calls.Declare_Members
        (Unregistered_Id, Ids'(1 => Member_Id), Error);
      Check ("declaring into an unregistered interface fails",
             Error = Rose.Invocation.Invalid_Endpoint);

      --  Interface with Member.

      Rose.System_Calls.Declare_Members
        (Interface_Id, Ids'(1 => Member_Id), Error);
      Check ("declaring members", Error = Rose.Invocation.OK);

      Rose.System_Calls.Bind
        (Interface_Cap, Ids'(Member_Id, Outsider_Id, Unregistered_Id),
         Three, Error);
      Check ("binding a declared interface",
             Error = Rose.Invocation.OK
             and then Three (1) /= Rose.Capabilities.Null_Capability);
      Check ("ids outside its set bind the null cap",
             Three (2) = Rose.Capabilities.Null_Capability
             and then Three (3) = Rose.Capabilities.Null_Capability);
      Rose.System_Calls.Delete_Cap (Three (1));

      Rose.System_Calls.Bind
        (Undeclared_Cap, Ids'(1 => Member_Id), One, Error);
      Check ("an interface with no members declared refuses",
             Error = Rose.Invocation.Invalid_Operation);

      Rose.System_Calls.Bind (Member_Cap, Ids'(1 => Member_Id), One, Error);
      Check ("a member that is no interface refuses",
             Error = Rose.Invocation.Invalid_Operation);

      --  Revocation: Granted is derived from Grant, and Bound from
      --  Granted, with Granted's derivation record. Rescinding Grant
      --  revokes what was derived from it, so Bound too, and a revoked
      --  cap binds nothing.

      declare
         Grant   : constant Rose.Capabilities.Capability :=
                     Derive (Derive_Cap, Interface_Cap);
         Granted : constant Rose.Capabilities.Capability :=
                     Derive (Derive_Cap, Grant);
         Bound   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
      begin
         if Grant /= Rose.Capabilities.Null_Capability
           and then Granted /= Rose.Capabilities.Null_Capability
         then
            Rose.System_Calls.Bind
              (Granted, Ids'(1 => Member_Id), One, Error);
            Bound := One (1);
         end if;

         Check ("binding through a granted interface cap",
                Bound /= Rose.Capabilities.Null_Capability);

         --  A bound cap of Member is valid until then: Member has no set,
         --  so it refuses to bind as a valid cap does.

         Rose.System_Calls.Bind (Bound, Ids'(1 => Member_Id), One, Error);
         Check ("the bound cap is valid",
                Error = Rose.Invocation.Invalid_Operation);

         Rose.System_Calls.Rescind_Cap (Grant);

         Rose.System_Calls.Bind (Bound, Ids'(1 => Member_Id), One, Error);
         Check ("rescinding the grant revokes the bound cap",
                Error = Rose.Invocation.Invalid_Capability);

         Rose.System_Calls.Bind
           (Granted, Ids'(1 => Member_Id), One, Error);
         Check ("and the interface cap binds nothing",
                Error = Rose.Invocation.Invalid_Capability
                and then One (1) = Rose.Capabilities.Null_Capability);

         Rose.System_Calls.Delete_Cap (Bound);
         Rose.System_Calls.Delete_Cap (Granted);
         Rose.System_Calls.Delete_Cap (Grant);
      end;

      Rose.System_Calls.Bind
        (Interface_Cap, Ids'(1 => Member_Id), One, Error);
      Check ("the interface cap itself still binds",
             Error = Rose.Invocation.OK
             and then One (1) /= Rose.Capabilities.Null_Capability);
      Rose.System_Calls.Delete_Cap (One (1));

      return Passed;
   end Bind_Test;

   -------------
   -- Call_On --
   -------------

   procedure Call_On
     (Cap    : Rose.Capabilities.Capability;
      Target : Rose.Capabilities.Capability)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Send_Cap (Params, Target);
      Rose.System_Calls.Invoke_Capability (Params);
   end Call_On;

   ------------
   -- Derive --
   ------------

   function Derive
     (Derive_Cap : Rose.Capabilities.Capability;
      Cap        : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Derive_Cap);
      Rose.System_Calls.Send_Cap (Params, Cap);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Params.Caps (0);
   end Derive;

   -----------------
   -- Derive_Test --
   -----------------

   function Derive_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability;
      Delete_Cap      : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability)
      return Boolean
   is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      procedure Derive_Chain (Chain : out Chain_Array; Length : out Natural);
      --  Derive from Find_Cap, then from that, as far as it goes.

      procedure Delete_Chain (Chain : Chain_Array; Length : Natural);
      --  Delete what Derive_Chain made.

      function Deleted (Cap : Rose.Capabilities.Capability) return Boolean;
      --  Invoke Cap with the Delete flag (#1022), which needs no cap to
      --  delete with. True if the kernel deleted it; False if it failed,
      --  as it does with Invalid_Capability, and a "bad cap" line on the
      --  kernel's console, when the number is not in use.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "derive", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ------------------
      -- Delete_Chain --
      ------------------

      procedure Delete_Chain (Chain : Chain_Array; Length : Natural) is
      begin
         for I in 1 .. Length loop
            Rose.System_Calls.Delete_Cap (Chain (I));
         end loop;
      end Delete_Chain;

      -------------
      -- Deleted --
      -------------

      function Deleted (Cap : Rose.Capabilities.Capability) return Boolean
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Cap);
         Params.Control.Flags (Rose.Invocation.Delete) := True;
         Rose.System_Calls.Invoke_Capability (Params);
         return not Params.Control.Flags (Rose.Invocation.Error);
      end Deleted;

      ------------------
      -- Derive_Chain --
      ------------------

      procedure Derive_Chain (Chain : out Chain_Array; Length : out Natural)
      is
      begin
         Chain := (0 => Find_Cap, others => Rose.Capabilities.Null_Capability);
         Length := 0;

         for I in 1 .. Chain_Index'Last loop
            Chain (I) := Derive (Derive_Cap, Chain (I - 1));
            exit when Chain (I) = Rose.Capabilities.Null_Capability;
            Length := I;
         end loop;
      end Derive_Chain;

      First   : Rose.Capabilities.Capability;
      Child   : Rose.Capabilities.Capability;
      Sibling : Rose.Capabilities.Capability;
      Chain   : Chain_Array;
      Length  : Natural;
   begin
      First   := Derive (Derive_Cap, Find_Cap);
      Child   := Derive (Derive_Cap, First);
      Sibling := Derive (Derive_Cap, Find_Cap);

      Check ("capabilities are derived",
             First /= Rose.Capabilities.Null_Capability
             and then Child /= Rose.Capabilities.Null_Capability
             and then Sibling /= Rose.Capabilities.Null_Capability);
      Check ("they work",
             Works (First) and then Works (Child) and then Works (Sibling));

      Call_On (Rescind_Cap, First);

      Check ("the rescinded capability goes on working", Works (First));
      Check ("what was derived from it does not", not Works (Child));
      Check ("its sibling and its parent go on working",
             Works (Sibling) and then Works (Find_Cap));

      Rose.System_Calls.Delete_Cap (First);

      --  Any process can give up a cap with the Delete flag, valid or not
      --  (#1022): Child is revoked, and Sibling isn't. Deleting each again
      --  fails, since the number is no longer in use.

      Check ("a revoked capability is deleted with the Delete flag",
             Deleted (Child));
      Check ("so is a valid one", Deleted (Sibling));
      Check ("and their numbers are free",
             not Deleted (Child) and then not Deleted (Sibling));

      --  The kernel's Delete_Cap cap is retired, not removed (#1023):
      --  only init has it, and it still deletes the cap it is sent.

      First := Derive (Derive_Cap, Find_Cap);
      Call_On (Delete_Cap, First);
      Check ("the retired Delete_Cap cap still deletes",
             First /= Rose.Capabilities.Null_Capability
             and then not Deleted (First));

      --  The records that those used are free again, so there is room to
      --  derive to the depth that is allowed, twice, and not further.

      for Round in 1 .. 2 loop
         Derive_Chain (Chain, Length);
         Check ("derived to a depth of eight, and no more",
                Length = Max_Depth);
         Check ("the deepest one works",
                Length = Max_Depth and then Works (Chain (Max_Depth)));
         Delete_Chain (Chain, Length);
      end loop;

      --  Deleting a parent, as ending its holder does, doesn't revoke
      --  what was derived from it: only rescinding does (ADR 0032, #864).

      First := Derive (Derive_Cap, Find_Cap);
      Child := Derive (Derive_Cap, First);
      Rose.System_Calls.Delete_Cap (First);
      Check ("deleting a parent leaves its child working", Works (Child));
      Rose.System_Calls.Delete_Cap (Child);

      --  A parent that goes through a cap set, as a handover's caps do,
      --  keeps its power to revoke: the copy taken from the set is the
      --  parent, with the same derivation record.

      if Cap_Sets /= Rose.Capabilities.Null_Capability then
         declare
            package Sets renames Rose.Interfaces.Caps.Releasable_Cap_Set
              .Client;
            Service : Rose.Interfaces.Caps.Constructor.Client
              .Constructor_Client;
            Set     : Sets.Releasable_Cap_Set_Client;
            Taken   : Rose.Capabilities.Capability;
         begin
            Rose.Interfaces.Caps.Constructor.Client.Open (Service, Cap_Sets);
            Sets.Open
              (Set, Rose.Interfaces.Caps.Constructor.Client.Create (Service));

            First := Derive (Derive_Cap, Find_Cap);
            Child := Derive (Derive_Cap, First);
            Sets.Append (Set, First);
            Rose.System_Calls.Delete_Cap (First);

            Check ("a parent in a cap set leaves its child working",
                   not Sets.Has_Error and then Works (Child));

            Taken := Sets.Get_Cap (Set, 1);
            Check ("the parent taken from the set works",
                   Taken /= Rose.Capabilities.Null_Capability
                   and then Works (Taken));

            Call_On (Rescind_Cap, Taken);
            Check ("rescinding it revokes the child",
                   Works (Taken) and then not Works (Child));

            Rose.System_Calls.Delete_Cap (Taken);
            Rose.System_Calls.Delete_Cap (Child);
            Sets.Release (Set);
         end;
      end if;

      return Passed;
   end Derive_Test;

   --------------
   -- DMA_Test --
   --------------

   function DMA_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Words;

      First      : constant := 16#9C#;
      Count      : constant := 2;
      Page_Words : constant := 1024;

      Owner : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;
      Other : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "dma", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      Pages_Cap : constant Rose.Capabilities.Capability :=
                    Init.Grants.Device_Pages (Owner, First, Count);

   begin
      Check ("pages granted",
             Pages_Cap /= Rose.Capabilities.Null_Capability);

      if Pages_Cap /= Rose.Capabilities.Null_Capability then
         Init.Calls.Send (Pages_Cap);

         declare
            Memory : array (0 .. Count * Page_Words - 1)
              of Rose.Words.Word_32
              with Import, Volatile,
                   Address => System'To_Address (First * 4096);
            Same   : Boolean := True;
         begin
            for I in Memory'Range loop
               Memory (I) := Rose.Words.Word_32 (I) xor 16#A5A5_5A5A#;
            end loop;
            for I in Memory'Range loop
               if Memory (I) /= (Rose.Words.Word_32 (I) xor 16#A5A5_5A5A#)
               then
                  Same := False;
               end if;
            end loop;
            Check ("mapped pages hold what was written", Same);
         end;
      end if;

      Check ("overlapping grant refused",
             Init.Grants.Device_Pages (Other, First + 1, 2)
             = Rose.Capabilities.Null_Capability);

      Check ("range past the first megabyte refused",
             Init.Calls.Call
               (Rose.Init_Capabilities.Device_Identity_Ranges_Cap,
                (16#F0#, 16#20#))
             = Rose.Capabilities.Null_Capability);

      Check ("RAM refused",
             Init.Calls.Call
               (Rose.Init_Capabilities.Device_Identity_Ranges_Cap,
                (0, 1))
             = Rose.Capabilities.Null_Capability);

      return Passed;
   end DMA_Test;

   --------------------
   -- Exec_Bank_Test --
   --------------------

   function Exec_Bank_Test
     (Update_In_Bank_Cap : Rose.Capabilities.Capability;
      Binary_Stream      : Rose.Capabilities.Capability;
      Binary_Length      : Rose.Words.Word;
      Step               : Rose.Words.Word;
      Standard_Output    : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      use type Rose.Words.Word_64;
      use Rose.Interfaces.Storage.Bank.Client;
      Name           : String renames Bank_Test_Name;
      Image_Pages    : constant Rose.Words.Word_64 :=
        Rose.Words.Word_64
          ((Binary_Length + Rose.Limits.Page_Size - 1)
           / Rose.Limits.Page_Size);
      Packages       : Bank_Client;
      Packages_Cap   : Rose.Capabilities.Capability;
      Process_Bank   : Bank_Client;
      Process_Cap    : Rose.Capabilities.Capability;
      Launch         : Rose.Capabilities.Capability;
      Launcher       : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint       : Rose.Capabilities.Capability;
      Before_Pages   : Rose.Words.Word_64;
      Pages          : Rose.Words.Word_64;
      Before_Regions : Rose.Words.Word;
      Regions        : Rose.Words.Word;
      Page_Limit     : Rose.Words.Word_64;
      Region_Limit   : Rose.Words.Word;
      Passed         : Boolean := True;

      procedure Fail (Message : String);
      --  Report that the check Message failed.

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         Init.Calls.Send_String
           (Standard_Output,
            "init: exec bank test: FAIL: " & Message & NL);
         Passed := False;
      end Fail;

   begin
      if Update_In_Bank_Cap = Rose.Capabilities.Null_Capability then
         Fail ("no Update_In_Bank cap");
         return False;
      elsif Binary_Stream = Rose.Capabilities.Null_Capability then
         Fail ("nothing from restore");
         return False;
      end if;

      --  A bank that won't give the pages gets no program.

      if Step = 1 then
         Packages_Cap := Init.Grants.Bank (Pages => 1, Regions => 16);
         if Packages_Cap = Rose.Capabilities.Null_Capability then
            Fail ("no small test bank");
            return False;
         end if;
         Open (Packages, Packages_Cap);
         Launch :=
           Init.Installer.Update_Executable_In_Bank
             (Update_In_Bank_Cap, Binary_Stream, Name, Packages_Cap);
         if Launch /= Rose.Capabilities.Null_Capability then
            Fail ("a bank of one page took the program");
         end if;
         Destroy (Packages);
         return Passed;
      end if;

      Packages_Cap := Init.Grants.Bank (Pages => 4096, Regions => 16);
      Process_Cap := Init.Grants.Bank (Pages => 4096, Regions => 64);
      if Packages_Cap = Rose.Capabilities.Null_Capability
        or else Process_Cap = Rose.Capabilities.Null_Capability
      then
         Fail ("no test bank");
         return False;
      end if;
      Open (Packages, Packages_Cap);
      Open (Process_Bank, Process_Cap);

      Get_Usage
        (Packages, Before_Pages, Before_Regions, Page_Limit, Region_Limit);

      Launch :=
        Init.Installer.Update_Executable_In_Bank
          (Update_In_Bank_Cap, Binary_Stream, Name, Packages_Cap);
      if Launch = Rose.Capabilities.Null_Capability then
         Fail ("the install failed");
         Destroy (Packages);
         Destroy (Process_Bank);
         return False;
      end if;

      Get_Usage (Packages, Pages, Regions, Page_Limit, Region_Limit);
      --  The store charges a bank for each page that holds data, and a
      --  page of zeroes takes no space (ADR 0038, section 2), so an
      --  image with pages of zeroes is charged less than its size.

      if Regions /= Before_Regions + 1 then
         Fail ("the bank was not charged one region");
      elsif Pages = Before_Pages then
         Fail ("the bank was charged no pages");
      elsif Pages > Before_Pages + Image_Pages then
         Fail ("the bank was charged more pages than the image has");
      else
         Init.Calls.Send_String
           (Standard_Output,
            "init: exec bank test: the image is charged to the bank"
            & NL);
      end if;

      --  The command waits for its launch call, which never comes, so it
      --  runs until its own bank is destroyed.

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Process_Cap);
      if Endpoint = Rose.Capabilities.Null_Capability then
         Fail ("the launch failed");
      end if;

      --  The bank goes while the command runs: exec retires the program.

      Destroy (Packages);
      Init.Calls.Send_String
        (Standard_Output,
         "init: exec bank test: bank destroyed while running" & NL);

      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Process_Cap);
      if Endpoint /= Rose.Capabilities.Null_Capability
        and then not Rose.Interfaces.Processes.Launch.Client.Has_Error
      then
         Fail ("a launch after the bank went worked");
      end if;

      --  Ending the command leaves nothing running the program, so exec
      --  frees it.

      Destroy (Process_Bank);
      return Passed;
   end Exec_Bank_Test;

   --------------------
   -- Exec_Copy_Test --
   --------------------

   function Exec_Copy_Test
     (Update_Cap    : Rose.Capabilities.Capability;
      Binary_Stream : Rose.Capabilities.Capability)
      return Forward_Result
   is
      No_Caps : constant Init.Calls.Array_Of_Capabilities (1 .. 0) :=
                  (others => Rose.Capabilities.Null_Capability);
      Launch  : Rose.Capabilities.Capability;
   begin
      if Update_Cap = Rose.Capabilities.Null_Capability then
         return No_Update_Cap;
      elsif Binary_Stream = Rose.Capabilities.Null_Capability then
         return Nothing_From_Restore;
      end if;

      Launch :=
        Init.Installer.Update_Executable
          (Update_Cap, Binary_Stream, "copy_test", No_Caps);
      Rose.System_Calls.Delete_Cap (Binary_Stream);

      if Launch = Rose.Capabilities.Null_Capability then
         return Update_Failed;
      end if;

      Rose.System_Calls.Delete_Cap (Launch);
      return Passed;
   end Exec_Copy_Test;

   -----------------------
   -- Exec_Forward_Test --
   -----------------------

   function Exec_Forward_Test
     (Update_Cap    : Rose.Capabilities.Capability;
      Binary_Stream : Rose.Capabilities.Capability;
      Old_Launch    : Rose.Capabilities.Capability;
      Install_Cap   : Rose.Capabilities.Capability)
      return Forward_Result
   is
      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Bank     : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Bank_Cap : Rose.Capabilities.Capability;
      Endpoint : Rose.Capabilities.Capability;
   begin
      if Update_Cap = Rose.Capabilities.Null_Capability then
         return No_Update_Cap;
      elsif Binary_Stream = Rose.Capabilities.Null_Capability
        or else Old_Launch = Rose.Capabilities.Null_Capability
      then
         return Nothing_From_Restore;
      end if;

      --  An install cap makes the new version count as changed, though
      --  its image is the same (ADR 0031, section 4).

      if Init.Installer.Update_Executable
        (Update_Cap, Binary_Stream, "replaceable_test", (1 => Install_Cap))
        = Rose.Capabilities.Null_Capability
      then
         return Update_Failed;
      end if;

      --  The test bank is too small for a command: replaceable_test needs
      --  a stack, a heap and its data.

      Bank_Cap := Init.Grants.Bank (Pages => 1024, Regions => 16);
      if Bank_Cap = Rose.Capabilities.Null_Capability then
         return No_Test_Bank;
      end if;
      Rose.Interfaces.Storage.Bank.Client.Open (Bank, Bank_Cap);

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Old_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank_Cap);

      --  The command waits for its launch call, which never comes:
      --  destroying its bank ends it.

      Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
      return (if Endpoint = Rose.Capabilities.Null_Capability
              then Launch_Failed else Passed);
   end Exec_Forward_Test;

   ----------------------
   -- Exec_Retire_Test --
   ----------------------

   function Exec_Retire_Test
     (Update_Cap      : Rose.Capabilities.Capability;
      Retire_Cap      : Rose.Capabilities.Capability;
      Binary_Stream   : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      Name      : String renames Retire_Test_Name;
      Other     : constant String :=
                    Name (Name'First .. Name'Last - 1) & "x";
      --  The same name, but for its last character: exec kept 16
      --  characters of a name before #2075, and found both as one.
      Launch    : Rose.Capabilities.Capability;
      Launcher  : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Bank      : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Bank_Cap  : Rose.Capabilities.Capability;
      Endpoint  : Rose.Capabilities.Capability;
      Passed    : Boolean := True;

      procedure Fail (Message : String);
      --  Report that the check Message failed.

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         Init.Calls.Send_String
           (Standard_Output,
            "init: exec retire test: FAIL: " & Message & NL);
         Passed := False;
      end Fail;

   begin
      if Update_Cap = Rose.Capabilities.Null_Capability
        or else Retire_Cap = Rose.Capabilities.Null_Capability
      then
         Fail ("no Update or Retire cap");
         return False;
      elsif Binary_Stream = Rose.Capabilities.Null_Capability then
         Fail ("nothing from restore");
         return False;
      end if;

      --  With no program of that name, Update installs it.

      Launch :=
        Init.Installer.Update_Executable
          (Update_Cap, Binary_Stream, Name, (1 .. 0 => 0));
      if Launch = Rose.Capabilities.Null_Capability then
         Fail ("the install failed");
         return False;
      end if;

      Bank_Cap := Init.Grants.Bank (Pages => 1024, Regions => 16);
      if Bank_Cap = Rose.Capabilities.Null_Capability then
         Fail ("no test bank");
         return False;
      end if;
      Rose.Interfaces.Storage.Bank.Client.Open (Bank, Bank_Cap);

      --  The command waits for its launch call, which never comes, so it
      --  runs until its bank is destroyed.

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank_Cap);
      if Endpoint = Rose.Capabilities.Null_Capability then
         Fail ("the first launch failed");
      end if;

      if Init.Installer.Retire_Executable (Retire_Cap, Other) then
         Fail ("a name that differs after 16 characters was retired");
      end if;

      if not Init.Installer.Retire_Executable (Retire_Cap, Name) then
         Fail ("Retire failed");
      else
         Init.Calls.Send_String
           (Standard_Output,
            "init: exec retire test: retired while running" & NL);
      end if;

      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank_Cap);
      if Endpoint /= Rose.Capabilities.Null_Capability
        and then not Rose.Interfaces.Processes.Launch.Client.Has_Error
      then
         Fail ("a launch after Retire worked");
      end if;

      if Init.Installer.Retire_Executable (Retire_Cap, Name) then
         Fail ("Retire worked twice");
      end if;

      --  Ending the command leaves nothing running the retired image, so
      --  exec frees it.

      Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
      return Passed;
   end Exec_Retire_Test;

   --------------------
   -- Hand_Over_Test --
   --------------------

   function Hand_Over_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Process_Banks   : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      use type Rose.Words.Word_64;
      package Bank_Client renames Rose.Interfaces.Storage.Bank.Client;
      package Named renames Rose.Interfaces.Common.Named.Client;
      package PB renames Rose.Interfaces.Storage.Process_Banks.Client;

      Old_Process : constant Rose.Objects.Object_Id := 16#7FFF_FFF0#;
      New_Process : constant Rose.Objects.Object_Id := 16#7FFF_FFF1#;
      --  Object ids that no process has, so mem ignores them.

      type Usage is
         record
            Pages   : Rose.Words.Word_64 := 0;
            Regions : Rose.Words.Word := 0;
         end record;

      Launch_Cap : constant Rose.Capabilities.Capability :=
                     Init.Calls.Find_In_Map (Find_Cap, "swap_probe");
      Bank_Cap   : constant Rose.Capabilities.Capability :=
                     Init.Grants.Bank (Probe_Page_Limit, Probe_Region_Limit);

      Passed     : Boolean := True;
      Banks      : PB.Process_Banks_Client;
      Test       : Bank_Client.Bank_Client;
      Old_Bank   : Bank_Client.Bank_Client;
      New_Bank   : Bank_Client.Bank_Client;
      Sub_Bank   : Bank_Client.Bank_Client;
      Probe      : Rose.Capabilities.Capability;
      Client     : Named.Named_Client;
      Old_Before : Usage;
      New_Before : Usage;
      Sub_Usage  : Usage;
      Test_Usage : Usage;

      function Answers return Boolean;
      --  The probe's Name is 4.

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Index_Of (Process : Rose.Objects.Object_Id)
                         return Rose.Words.Word;
      --  The index of Process's bank, or 0 if it has none.

      function Usage_Of (Bank : Bank_Client.Bank_Client) return Usage;
      --  What has been reserved from Bank and below it.

      -------------
      -- Answers --
      -------------

      function Answers return Boolean is
         Text : String (1 .. 16);
         Last : Natural;
      begin
         Named.Name (Client, Text, Last);
         return not Named.Has_Error
           and then Last in Text'Range
           and then Text (1 .. Last) = "4";
      end Answers;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "hand over", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      --------------
      -- Index_Of --
      --------------

      function Index_Of (Process : Rose.Objects.Object_Id)
                         return Rose.Words.Word
      is
         Bank : constant Bank_Client.Bank_Client :=
                  PB.Process_Bank (Banks, Process);
      begin
         if Bank_Client.Get_Interface_Cap (Bank)
           = Rose.Capabilities.Null_Capability
         then
            return 0;
         end if;
         return Bank_Client.Index (Bank);
      end Index_Of;

      --------------
      -- Usage_Of --
      --------------

      function Usage_Of (Bank : Bank_Client.Bank_Client) return Usage is
         Result       : Usage;
         Page_Limit   : Rose.Words.Word_64;
         Region_Limit : Rose.Words.Word;
      begin
         Bank_Client.Get_Usage
           (Bank, Result.Pages, Result.Regions, Page_Limit, Region_Limit);
         return Result;
      end Usage_Of;

   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Bank_Cap = Rose.Capabilities.Null_Capability
        or else Process_Banks = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      PB.Open (Banks, Process_Banks);
      Bank_Client.Open (Test, Bank_Cap);

      Old_Bank :=
        PB.Create_Process_Bank
          (Banks, Bank_Client.Index (Test), Old_Process, Transient => False);
      New_Bank :=
        PB.Create_Process_Bank
          (Banks, Bank_Client.Index (Test), New_Process, Transient => False);

      if Bank_Client.Get_Interface_Cap (Old_Bank)
        = Rose.Capabilities.Null_Capability
        or else Bank_Client.Get_Interface_Cap (New_Bank)
        = Rose.Capabilities.Null_Capability
      then
         Check ("make the two process banks", False);
         Bank_Client.Destroy (Test);
         return False;
      end if;

      Sub_Bank := Bank_Client.Create_Sub_Bank (Old_Bank, 0, 0);
      Probe := Launch_Probe (Launch_Cap,
                             Bank_Client.Get_Interface_Cap (Sub_Bank),
                             Create_Endpoint, 4,
                             Rose.Capabilities.Null_Capability);
      if Probe = Rose.Capabilities.Null_Capability then
         Check ("launch a probe below the old bank", False);
         Bank_Client.Destroy (Test);
         return False;
      end if;

      Named.Open (Client, Probe);
      Check ("the probe answers", Answers);

      Old_Before := Usage_Of (Old_Bank);
      New_Before := Usage_Of (New_Bank);
      Sub_Usage := Usage_Of (Sub_Bank);
      Test_Usage := Usage_Of (Test);
      Check ("the probe's storage is charged to the old bank",
             Sub_Usage.Regions > 0
             and then Old_Before.Regions >= Sub_Usage.Regions);

      PB.Hand_Over (Banks, Old_Process, New_Process);

      Check ("the owners are swapped",
             Index_Of (New_Process) = Bank_Client.Index (Old_Bank)
             and then Index_Of (Old_Process) = Bank_Client.Index (New_Bank));
      Check ("the sub-bank keeps its charges",
             Usage_Of (Sub_Bank) = Sub_Usage);
      Check ("its charges moved to the new bank",
             Usage_Of (Old_Bank)
             = (Old_Before.Pages - Sub_Usage.Pages,
                Old_Before.Regions - Sub_Usage.Regions)
             and then Usage_Of (New_Bank)
             = (New_Before.Pages + Sub_Usage.Pages,
                New_Before.Regions + Sub_Usage.Regions));
      Check ("the bank above them is unchanged",
             Usage_Of (Test) = Test_Usage);

      --  Mem ends the old version, which now has New's object id, and the
      --  store destroys its bank.

      PB.End_Process (Banks, New_Process);

      Check ("the old bank is gone", Index_Of (New_Process) = 0);
      Check ("the probe still answers", Answers);

      --  Destroying the test bank ends the probe.

      Bank_Client.Destroy (Test);
      return Passed;
   end Hand_Over_Test;

   -----------------
   -- Kernel_Call --
   -----------------

   procedure Kernel_Call
     (Kernel_Cap : Rose.Capabilities.Capability;
      First      : Rose.Capabilities.Capability;
      Second     : Rose.Capabilities.Capability;
      Success    : out Boolean;
      Result     : out Rose.Words.Word)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Kernel_Cap);
      Rose.System_Calls.Send_Cap (Params, First);
      if Second /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Send_Cap (Params, Second);
      end if;
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      Success := not Params.Control.Flags (Rose.Invocation.Error);
      Result :=
        (if Success
           and then Params.Control.Flags (Rose.Invocation.Send_Words)
         then Params.Data (0)
         else 0);
   end Kernel_Call;

   -----------------------------
   -- Launch_Open_Hold_Server --
   -----------------------------

   function Launch_Open_Hold_Server
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Name            : String;
      Bank            : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, Name);
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  Its role's cap, as src/utilities/hold_open_server/
      --  rose-core-hold_open_server.idl declares it: Create_Endpoint.
      --  The command replies with its Open_Hold interface.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
        or else Params.Data (0) /= Completed
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Params.Caps (0);
   end Launch_Open_Hold_Server;

   ------------------
   -- Launch_Probe --
   ------------------

   function Launch_Probe
     (Launch_Cap      : Rose.Capabilities.Capability;
      Bank            : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Number          : Natural;
      Target          : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Words.Word;
      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint : Rose.Capabilities.Capability;
      Params   : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  Its role's cap and its arguments, as src/utilities/swap_probe/
      --  rose-core-swap_probe.idl declares them: Create_Endpoint, then
      --  Target, and Number in the first data word. It replies with its
      --  Named interface, before it asks Target.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap (Params, "Target", Target);
      Rose.Launch_Calls.Send_Word
        (Params, "Number", Rose.Words.Word (Number));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Params.Caps (0);
   end Launch_Probe;

   ---------------------------
   -- Observer_Sources_Test --
   ---------------------------

   function Observer_Sources_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Mem_Observer    : Rose.Capabilities.Capability;
      Store_Observer  : Rose.Capabilities.Capability;
      Log_Observer    : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Words;
      package Memory renames Rose.Interfaces.Processes.Memory_Observer.Client;
      package Storage renames Rose.Interfaces.Storage.Store_Observer.Client;
      package Logs renames Rose.Interfaces.Checkpoints.Log_Observer.Client;

      Passed       : Boolean := True;
      Mem_Client   : Memory.Memory_Observer_Client;
      Store_Client : Storage.Store_Observer_Client;
      Count        : Natural := 0;
      Resident     : Rose.Words.Word_64 := 0;
      Faults       : Rose.Words.Word_64 := 0;
      With_Bank    : Natural := 0;
      Orphans      : Natural := 0;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "observer sources", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      Check ("mem has a Memory_Observer",
             Mem_Observer /= Rose.Capabilities.Null_Capability);
      Check ("the store has a Store_Observer",
             Store_Observer /= Rose.Capabilities.Null_Capability);
      Check ("the log server has a Log_Observer",
             Log_Observer /= Rose.Capabilities.Null_Capability);

      if not Passed then
         return False;
      end if;

      Memory.Open (Mem_Client, Mem_Observer);
      Storage.Open (Store_Client, Store_Observer);

      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send
           (Params, Rose.Init_Capabilities.Process_Readings_Cap);
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(0));
         Rose.System_Calls.Send_Buffer
           (Params, Rose.Limits.Page_Size, Readings_Buffer'Address,
            Writable => True);
         Rose.System_Calls.Receive_Words (Params, 4);
         Rose.System_Calls.Invoke_Capability (Params);

         if not Params.Control.Flags (Rose.Invocation.Error) then
            Count := Natural'Min (Natural (Params.Data (0)),
                                  Readings_Buffer'Length);
         end if;
      end;

      Check ("the process table is read", Count > 0);

      for I in 1 .. Count loop
         declare
            Oid         : constant Rose.Objects.Object_Id :=
                            Rose.Objects.Object_Id (Readings_Buffer (I).Oid);
            Bank        : Rose.Words.Word;
            Parent_Bank : Rose.Words.Word;
            Pages       : Rose.Words.Word_64;
         begin
            Resident := Resident + Memory.Resident_Pages (Mem_Client, Oid);
            Faults := Faults + Rose.Words.Word_64 (Readings_Buffer (I).Faults);
            Storage.Get_Process_Bank
              (Store_Client, Oid, Bank, Parent_Bank, Pages);
            if Bank /= 0 then
               With_Bank := With_Bank + 1;
               if Parent_Bank = 0 then
                  Orphans := Orphans + 1;
               end if;
            end if;
         end;
      end loop;

      Check ("processes have pages mapped", Resident > 0);
      Check ("processes have taken page faults", Faults > 0);
      Check ("some process has a bank", With_Bank > 0);
      Check ("every process bank has a parent", Orphans = 0);
      Check ("a process with no object id has no pages",
             Memory.Resident_Pages (Mem_Client, 0) = 0);

      declare
         Total, Free, Dirty : Rose.Words.Word_64;
      begin
         Memory.Get_Physical_Memory (Mem_Client, Total, Free, Dirty);
         Check ("physical memory has pages", Total > 0);
         Check ("some physical pages are in use", Free < Total);
         Check ("dirty pages are no more than all", Dirty <= Total);
      end;

      declare
         Pages, Regions, Reads, Writes : Rose.Words.Word_64;
      begin
         Storage.Get_Store_Usage (Store_Client, Pages, Regions, Reads, Writes);
         Check ("the root bank has pages", Pages > 0);
         Check ("the root bank has regions", Regions > 0);
         Check ("the store has read or written", Reads + Writes > 0);
      end;

      declare
         Log_Client    : Logs.Log_Observer_Client;
         Reads, Writes : Rose.Words.Word_64;
      begin
         Logs.Open (Log_Client, Log_Observer);
         Logs.Get_Transfers (Log_Client, Reads, Writes);
         Check ("the log server has read or written", Reads + Writes > 0);
      end;

      return Passed;
   end Observer_Sources_Test;

   -------------------
   -- Observer_Test --
   -------------------

   function Observer_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Storage         : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Objects.Object_Id;
      use type Rose.Words.Word_64;
      package Banks renames Rose.Interfaces.Storage.Bank.Client;
      package Views renames Rose.Interfaces.Processes.Observer.Client;
      package Ways renames Rose.Interfaces.Processes.Observing.Client;
      package Stores renames Rose.Interfaces.Storage.Store.Client;

      Idle_Oid : constant Rose.Objects.Object_Id := 1;
      --  The kernel's idle process, which has no bank.

      Launch_Cap     : constant Rose.Capabilities.Capability :=
                         Init.Calls.Find_In_Map (Find_Cap, "swap_probe");
      Probe_Bank_Cap : constant Rose.Capabilities.Capability :=
                         Init.Grants.Bank
                           (Probe_Page_Limit, Probe_Region_Limit);
      Empty_Bank_Cap : constant Rose.Capabilities.Capability :=
                         Init.Grants.Bank
                           (Probe_Page_Limit, Probe_Region_Limit);

      Passed     : Boolean := True;
      Way        : Ways.Observing_Client;
      Store      : Stores.Store_Client;
      Probe_Bank : Banks.Bank_Client;
      Empty_Bank : Banks.Bank_Client;
      Root_Bank  : Banks.Bank_Client;
      Probe      : Rose.Capabilities.Capability;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Count (View : Views.Observer_Client) return Natural;
      --  The processes that View lists, up to the process limit.

      function Refused (Token : Rose.Words.Word_64) return Boolean;
      --  Observing refuses an observer for Token.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "observer", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      -----------
      -- Count --
      -----------

      function Count (View : Views.Observer_Client) return Natural is
         Result  : Natural := 0;
         Process : Rose.Objects.Object_Id := 0;
      begin
         loop
            Process := Views.Next_Process (View, Process);
            exit when Process = 0
              or else Views.Has_Error
              or else Result >= Rose.Limits.Max_Processes;
            Result := Result + 1;
         end loop;
         return Result;
      end Count;

      -------------
      -- Refused --
      -------------

      function Refused (Token : Rose.Words.Word_64) return Boolean is
         View   : Views.Observer_Client := Ways.Observe (Way, Token);
         Result : constant Boolean := Ways.Has_Error;
      begin
         Views.Close (View);
         return Result;
      end Refused;

   begin
      Check ("observe gives Observing, and there are test banks",
             Observing /= Rose.Capabilities.Null_Capability
             and then Storage /= Rose.Capabilities.Null_Capability
             and then Launch_Cap /= Rose.Capabilities.Null_Capability
             and then Probe_Bank_Cap /= Rose.Capabilities.Null_Capability
             and then Empty_Bank_Cap /= Rose.Capabilities.Null_Capability);

      if not Passed then
         return False;
      end if;

      Ways.Open (Way, Observing);
      Stores.Open (Store, Storage);
      Banks.Open (Probe_Bank, Probe_Bank_Cap);
      Banks.Open (Empty_Bank, Empty_Bank_Cap);
      Root_Bank := Stores.Get_Root_Bank (Store);

      Probe := Launch_Probe (Launch_Cap, Probe_Bank_Cap, Create_Endpoint, 1,
                             Rose.Capabilities.Null_Capability);
      Check ("launch a probe in a test bank",
             Probe /= Rose.Capabilities.Null_Capability);

      declare
         Probe_Token : constant Rose.Words.Word_64 :=
                         Banks.Observer_Token (Probe_Bank);
         Empty_Token : constant Rose.Words.Word_64 :=
                         Banks.Observer_Token (Empty_Bank);
         Root_Token  : constant Rose.Words.Word_64 :=
                         Banks.Observer_Token (Root_Bank);
         Root_View   : Views.Observer_Client;
         Probe_View  : Views.Observer_Client;
         Empty_View  : Views.Observer_Client;
         First       : Rose.Objects.Object_Id;
      begin
         Check ("a bank has a token", Probe_Token /= 0);
         Check ("a bank's token stays the same",
                Banks.Observer_Token (Probe_Bank) = Probe_Token);
         Check ("each bank has its own token",
                Probe_Token /= Empty_Token
                and then Probe_Token /= Root_Token
                and then Empty_Token /= Root_Token);

         Root_View := Ways.Observe (Way, Root_Token);
         Check ("the root bank's token gives an observer",
                not Ways.Has_Error);
         Check ("the root's observer starts at idle",
                Views.Next_Process (Root_View, 0) = Idle_Oid);
         Check ("the root's observer sees more than idle",
                Count (Root_View) > 3);

         Probe_View := Ways.Observe (Way, Probe_Token);
         Check ("a test bank's token gives an observer",
                not Ways.Has_Error);
         First := Views.Next_Process (Probe_View, 0);
         Check ("the test bank's observer sees the probe",
                First /= 0 and then not Views.Has_Error);
         Check ("and nothing else", Count (Probe_View) = 1);

         declare
            Name : String (1 .. 16);
            Last : Natural;
         begin
            Views.Process_Name (Probe_View, First, Name, Last);
            Check ("the probe has a name",
                   not Views.Has_Error and then Last >= Name'First);
         end;

         declare
            State, Priority, Flags, Faults : Rose.Words.Word;
         begin
            Views.Get_State
              (Probe_View, First, State, Priority, Flags, Faults);
            Check ("the probe has a state",
                   not Views.Has_Error and then State in 1 .. 7);
            Views.Get_State
              (Probe_View, Idle_Oid, State, Priority, Flags, Faults);
            Check ("idle, outside the scope, is refused", Views.Has_Error);
         end;

         --  The probe's caps (#1266), through its own bank's observer
         --  and the root's. A cap's server shows in the probe's scope only
         --  if it is the probe itself, the one process there; the root's
         --  shows every server.

         declare
            use type Rose.Words.Word;
            Slot       : Rose.Words.Word :=
                           Views.Next_Cap (Probe_View, First, 0);
            Caps       : Natural := 0;
            Read_All   : Boolean := True;
            Same       : Boolean := True;
            Scoped     : Boolean := True;
            Kind, Flags, Index : Rose.Words.Word;
            Root_Kind, Root_Flags, Root_Index : Rose.Words.Word;
            Endpoint, Root_Endpoint : Rose.Words.Word_64;
            Server, Root_Server : Rose.Objects.Object_Id;
            Identifier, Root_Identifier : Rose.Words.Word;
         begin
            Check ("the probe holds caps",
                   Slot /= 0 and then not Views.Has_Error);

            while Slot /= 0 and then Caps < Rose.Limits.Max_Process_Caps loop
               Caps := Caps + 1;
               Views.Get_Cap
                 (Probe_View, First, Slot, Kind, Flags, Index, Endpoint);
               Read_All := Read_All and then not Views.Has_Error;
               Views.Get_Cap_Server
                 (Probe_View, First, Slot, Server, Identifier);
               Read_All := Read_All and then not Views.Has_Error;
               Views.Get_Cap
                 (Root_View, First, Slot, Root_Kind, Root_Flags, Root_Index,
                  Root_Endpoint);
               Read_All := Read_All and then not Views.Has_Error;
               Views.Get_Cap_Server
                 (Root_View, First, Slot, Root_Server, Root_Identifier);
               Read_All := Read_All and then not Views.Has_Error;

               Same := Same
                 and then Kind = Root_Kind
                 and then Kind in 1 .. 15
                 and then Flags = Root_Flags
                 and then Index = Root_Index
                 and then Endpoint = Root_Endpoint;

               Scoped := Scoped
                 and then (if Root_Server = First
                           then Server = First
                             and then Identifier = Root_Identifier
                           else Server = 0 and then Identifier = 0);

               Slot := Views.Next_Cap (Probe_View, First, Slot);
            end loop;

            Check ("each of the probe's caps is read", Read_All);
            Check ("both observers see the same caps", Same);
            Check ("the probe's scope hides servers outside it", Scoped);

            Views.Get_Cap
              (Probe_View, First, 0, Kind, Flags, Index, Endpoint);
            Check ("slot 0 is refused", Views.Has_Error);

            Slot := Views.Next_Cap (Probe_View, Idle_Oid, 0);
            Check ("idle's caps, outside the scope, are refused",
                   Views.Has_Error);

            Slot := Views.Next_Cap (Root_View, Idle_Oid, 0);
            Check ("the root's observer reads idle's caps",
                   not Views.Has_Error);
         end;

         Empty_View := Ways.Observe (Way, Empty_Token);
         Check ("the empty bank's observer sees nothing",
                not Ways.Has_Error
                and then Views.Next_Process (Empty_View, 0) = 0
                and then not Views.Has_Error);

         --  Tracers of the same scopes (ADR 0083, section 2; #2428): the
         --  test bank's sets and reads the probe's flags, and is refused
         --  for idle, outside it; the root's reads idle's. After Release,
         --  every operation fails.

         declare
            use type Rose.Words.Word;
            package Tracers renames Rose.Interfaces.Processes.Tracer.Client;
            Probe_Tracer : Tracers.Tracer_Client :=
                             Ways.Trace (Way, Probe_Token);
            Root_Tracer  : Tracers.Tracer_Client;
            Flags        : Rose.Words.Word;

            procedure Trace_Check (Name : String; Ok : Boolean);
            --  Report the tracer check Name, and fail the test if it did
            --  not hold.

            -----------------
            -- Trace_Check --
            -----------------

            procedure Trace_Check (Name : String; Ok : Boolean) is
            begin
               Report_Check (Standard_Output, "tracer", Name, Ok);
               Passed := Passed and then Ok;
            end Trace_Check;

         begin
            Trace_Check ("a test bank's token gives a tracer",
                   not Ways.Has_Error);
            Trace_Check ("the probe has no flags",
                   Tracers.Get_Trace (Probe_Tracer, First) = 0
                   and then not Tracers.Has_Error);
            Tracers.Set_Trace (Probe_Tracer, First, 3);
            Trace_Check ("set the probe's flags", not Tracers.Has_Error);
            Trace_Check ("they read back",
                   Tracers.Get_Trace (Probe_Tracer, First) = 3
                   and then not Tracers.Has_Error);
            Tracers.Set_Trace (Probe_Tracer, First, 64);
            Trace_Check ("a bit that isn't a flag is refused",
                   Tracers.Has_Error);
            Tracers.Set_Trace (Probe_Tracer, Idle_Oid, 1);
            Trace_Check ("idle, outside the scope, is refused",
                   Tracers.Has_Error);
            Flags := Tracers.Get_Trace (Probe_Tracer, Idle_Oid);
            Trace_Check ("so are idle's flags", Tracers.Has_Error);

            Root_Tracer := Ways.Trace (Way, Root_Token);
            Trace_Check ("the root bank's token gives a tracer",
                   not Ways.Has_Error);
            Flags := Tracers.Get_Trace (Root_Tracer, Idle_Oid);
            Trace_Check ("the root's tracer reads idle's flags",
                   not Tracers.Has_Error and then Flags = 0);
            Trace_Check ("and the probe's",
                   Tracers.Get_Trace (Root_Tracer, First) = 3
                   and then not Tracers.Has_Error);
            Tracers.Release (Root_Tracer);

            Tracers.Set_Trace (Probe_Tracer, First, 0);
            Trace_Check ("clear the probe's flags", not Tracers.Has_Error);
            Tracers.Release (Probe_Tracer);
            Flags := Tracers.Get_Trace (Probe_Tracer, First);
            Trace_Check ("a released tracer's Get_Trace is refused",
                   Tracers.Has_Error);
            Tracers.Set_Trace (Probe_Tracer, First, 1);
            Trace_Check ("and its Set_Trace", Tracers.Has_Error);
            Tracers.Close (Probe_Tracer);
            Tracers.Close (Root_Tracer);
         end;

         Views.Release (Probe_View);
         First := Views.Next_Process (Probe_View, 0);
         Check ("a released observer is refused", Views.Has_Error);

         Check ("a made-up token is refused", Refused (Probe_Token + 1));

         Banks.Destroy (Empty_Bank);
         Check ("a destroyed bank's token is refused", Refused (Empty_Token));

         --  Close releases an observer, and then deletes init's caps.

         Views.Close (Probe_View);
         Views.Close (Empty_View);
         Views.Close (Root_View);
      end;

      --  Ending the bank ends the probe.

      Banks.Destroy (Probe_Bank);
      Banks.Close (Probe_Bank);
      Banks.Close (Empty_Bank);
      return Passed;
   end Observer_Test;

   -------------------
   -- Packages_Test --
   -------------------

   function Packages_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Tests           : Rose.Capabilities.Capability;
      Observer        : Rose.Capabilities.Capability;
      Has_Fixture     : Boolean)
      return Boolean
   is
      package Layers renames Rose.Interfaces.Packages.Maintenance.Client;
      package Maintenance renames Rose.Interfaces.Packages.Maintenance;
      package Observers renames Rose.Interfaces.Processes.Observer.Client;
      package Registries renames Rose.Interfaces.Commands.Lookup.Client;
      package Launches renames Rose.Interfaces.Processes.Launch.Client;
      package Directories renames Rose.Interfaces.Files.Directory.Client;

      Most_Names : constant := 1000;
      --  More commands than the registry has: the listing stops here if
      --  the layer never gives an empty name.

      Test_Package : constant String := "Rose.Core.Package_Test";
      Test_Archive : constant String := "rose-core-package-test-1.0.0.zip";
      Test_Command : constant String := "package-echo";
      Hello_Text   : constant String := "hello from a package" & NL;
      --  The test package, as scripts/make-test-packages makes it.

      Later_Archive : constant String := "rose-core-package-test-1.1.0.zip";
      Major_2       : constant String := "rose-core-package-test-2.0.0.zip";
      Needs_Later   : constant String := "Rose.Core.Package_Needs_Later_Test";
      Needs_Later_Archive : constant String :=
        "rose-core-package-needs-later-test-1.0.0.zip";
      --  The test package's next version, its second major, and a package
      --  that needs at least the next version, for updates (#2086).

      Passed   : Boolean := True;
      Layer    : Layers.Maintenance_Client;
      Registry : Registries.Lookup_Client;
      Library  : Directories.Directory_Client;
      View     : Observers.Observer_Client;

      Below_E   : Natural := 0;
      Below_Pet : Natural := 0;
      Below_Zzz : Natural := 0;
      --  The commands of installed packages that the layer lists and the
      --  registry doesn't, before "e", "pet" and "zzz": the packages
      --  that the install list installed (#2079). Same_Names counts
      --  them.

      function Cap_Count return Natural;
      --  The caps that the packages process holds, as View sees them, or
      --  0 if it can't be found.

      procedure Send_Decimal (Value : Natural);
      --  Send Value, in decimal, to Standard_Output.

      function Round return Boolean;
      --  Whether each broken copy is refused, and the test package is
      --  installed and then removed, leaving nothing installed.

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Installs
        (Name      : String;
         Replacing : Boolean := False;
         Offering  : Boolean := False;
         Expected  : Maintenance.Offer_Result := Maintenance.Updated)
         return Boolean;
      --  Whether the layer installs the archive Name, from Tests, or if
      --  Replacing, updates the installed major to it. If Offering, it
      --  offers the archive instead, as the update boot does (#2088), and
      --  is whether the layer answers Expected.

      function Lists_Version (Version : String) return Boolean;
      --  Whether the layer lists the test package's major 1 at Version.

      function Lists_Need (Need : String) return Boolean;
      --  Whether the layer's Need_At gives Need at some position.

      function Checks_Index
        (Index_Name     : String;
         Signature_Name : String)
         return Boolean;
      --  Whether the layer accepts the index Index_Name, from Tests, with
      --  the signature Signature_Name (#2390).

      function Test_Package_Listed return Boolean;
      --  Whether the layer lists the test package, in any major.

      function Test_Package_Gone return Boolean;
      --  Whether the layer doesn't list the test package and has no test
      --  command. The install list's packages stay (#2079).

      function Reads_Hello return Boolean;
      --  Whether Library has hello.txt, with Hello_Text in it.

      function Same_Names return Boolean;
      --  Whether the layer gives the registry's names, in order, up to
      --  the first empty one, with the installed packages' commands
      --  among them, and there is at least one. It sets Below_E,
      --  Below_Pet and Below_Zzz.

      function Same_Positions
        (From  : String;
         Extra : Natural)
         return Boolean;
      --  Whether the layer's position for From is the registry's, after
      --  Extra commands of packages before it.

      function Finds (Name : String) return Boolean;
      --  Whether the layer finds the command Name, and gives its launch
      --  cap, which is then deleted.

      ---------------
      -- Cap_Count --
      ---------------

      function Cap_Count return Natural is
         use type Rose.Objects.Object_Id;
         use type Rose.Words.Word;
         Process : Rose.Objects.Object_Id := 0;
         Name    : String (1 .. 32);
         Last    : Natural;
         Slot    : Rose.Words.Word;
         Count   : Natural := 0;
      begin
         loop
            Process := Observers.Next_Process (View, Process);
            exit when Observers.Has_Error or else Process = 0;
            Observers.Process_Name (View, Process, Name, Last);
            exit when not Observers.Has_Error
              and then Name (1 .. Last) = "packages";
         end loop;
         if Observers.Has_Error or else Process = 0 then
            return 0;
         end if;

         Slot := Observers.Next_Cap (View, Process, 0);
         while not Observers.Has_Error and then Slot /= 0 loop
            Count := Count + 1;
            Slot := Observers.Next_Cap (View, Process, Slot);
         end loop;
         return (if Observers.Has_Error then 0 else Count);
      end Cap_Count;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "packages", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ------------------
      -- Checks_Index --
      ------------------

      function Checks_Index
        (Index_Name     : String;
         Signature_Name : String)
         return Boolean
      is
         Directory : Directories.Directory_Client;
         Index     : Rose.Interfaces.Files.File.Client.File_Client;
         Signature : Rose.Interfaces.Files.File.Client.File_Client;
         Ok        : Boolean := False;
      begin
         Directories.Open (Directory, Tests);
         declare
            Index_At     : constant Natural :=
              Directories.Find_Entry (Directory, Index_Name);
            Signature_At : constant Natural :=
              Directories.Find_Entry (Directory, Signature_Name);
         begin
            if not Directories.Has_Error
              and then Index_At /= 0 and then Signature_At /= 0
            then
               Index := Directories.Get_Ordinary_File (Directory, Index_At);
               if not Directories.Has_Error then
                  Signature :=
                    Directories.Get_Ordinary_File (Directory, Signature_At);
                  if not Directories.Has_Error then
                     Layers.Check_Index (Layer, Index, Signature);
                     Ok := not Layers.Has_Error;
                     Rose.Interfaces.Files.File.Client.Close (Signature);
                  end if;
                  Rose.Interfaces.Files.File.Client.Close (Index);
               end if;
            end if;
         end;

         --  Tests stays init's, so only the caps for the operations go.

         for Cap of Rose.Capabilities.Capability_Array'
           (Directories.Get_Find_Entry_Cap (Directory),
            Directories.Get_Get_Ordinary_File_Cap (Directory))
         loop
            if Cap /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Cap);
            end if;
         end loop;
         return Ok;
      end Checks_Index;

      -----------
      -- Finds --
      -----------

      function Finds (Name : String) return Boolean is
         Launch : constant Launches.Launch_Client :=
           Layers.Find (Layer, Name);
      begin
         if Layers.Has_Error then
            return False;
         end if;
         declare
            Cap : constant Rose.Capabilities.Capability :=
              Launches.Get_Interface_Cap (Launch);
         begin
            if Cap = Rose.Capabilities.Null_Capability then
               return False;
            end if;
            Rose.System_Calls.Delete_Cap (Cap);
            return True;
         end;
      end Finds;

      --------------
      -- Installs --
      --------------

      function Installs
        (Name      : String;
         Replacing : Boolean := False;
         Offering  : Boolean := False;
         Expected  : Maintenance.Offer_Result := Maintenance.Updated)
         return Boolean
      is
         use type Maintenance.Offer_Result;
         Directory : Directories.Directory_Client;
         Index     : Natural;
         Archive   : Rose.Interfaces.Files.File.Client.File_Client;
         Ok        : Boolean;
      begin
         Directories.Open (Directory, Tests);
         Index := Directories.Find_Entry (Directory, Name);
         if Directories.Has_Error or else Index = 0 then
            return False;
         end if;
         Archive := Directories.Get_Ordinary_File (Directory, Index);
         if Directories.Has_Error then
            return False;
         end if;
         if Offering then
            declare
               Result : constant Maintenance.Offer_Result :=
                 Layers.Offer (Layer, Archive);
            begin
               Ok := not Layers.Has_Error and then Result = Expected;
            end;
         else
            if Replacing then
               Layers.Update (Layer, Archive);
            else
               Layers.Install (Layer, Archive);
            end if;
            Ok := not Layers.Has_Error;
         end if;
         Rose.Interfaces.Files.File.Client.Close (Archive);

         --  Tests stays init's, so only the caps for the operations go.

         for Cap of Rose.Capabilities.Capability_Array'
           (Directories.Get_Find_Entry_Cap (Directory),
            Directories.Get_Get_Ordinary_File_Cap (Directory))
         loop
            if Cap /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Cap);
            end if;
         end loop;
         return Ok;
      end Installs;

      ----------------
      -- Lists_Need --
      ----------------

      function Lists_Need (Need : String) return Boolean is
         Text : String (1 .. 128);
         Last : Natural;
      begin
         for Position in 1 .. Most_Names loop
            Layers.Need_At (Layer, Position, Text, Last);
            if Layers.Has_Error or else Last = 0 then
               return False;
            elsif Text (1 .. Last) = Need then
               return True;
            end if;
         end loop;
         return False;
      end Lists_Need;

      -------------------
      -- Lists_Version --
      -------------------

      function Lists_Version (Version : String) return Boolean is
         Prefix : constant String := Test_Package & " 1 ";
         --  Compared in two parts, so that nothing on the stack has the
         --  length of Version, which may be unbounded.
         Text   : String (1 .. 64);
         Last   : Natural;
      begin
         for Position in 1 .. Most_Names loop
            Layers.Installed_At (Layer, Position, Text, Last);
            if Layers.Has_Error or else Last = 0 then
               return False;
            elsif Last = Prefix'Length + Version'Length
              and then Text (1 .. Prefix'Length) = Prefix
              and then Text (Prefix'Length + 1 .. Last) = Version
            then
               return True;
            end if;
         end loop;
         return False;
      end Lists_Version;

      -----------------
      -- Reads_Hello --
      -----------------

      function Reads_Hello return Boolean is
         package Readers renames
           Rose.Interfaces.Streams.Releasable_Reader.Client;
         Index  : constant Natural :=
           Directories.Find_Entry (Library, "hello.txt");
         File   : Rose.Interfaces.Files.File.Client.File_Client;
         Reader : Readers.Releasable_Reader_Client;
         Buffer : System.Storage_Elements.Storage_Array (1 .. 64);
         Last   : System.Storage_Elements.Storage_Offset;
         Ok     : Boolean := False;
      begin
         if Directories.Has_Error or else Index = 0 then
            return False;
         end if;
         File := Directories.Get_Ordinary_File (Library, Index);
         if Directories.Has_Error then
            return False;
         end if;
         Reader := Rose.Interfaces.Files.File.Client.Open_Reader (File);
         if not Rose.Interfaces.Files.File.Client.Has_Error then
            Readers.Read (Reader, Buffer, Last);
            if not Readers.Has_Error
              and then Natural (Last) = Hello_Text'Length
            then
               Ok := True;
               for I in Hello_Text'Range loop
                  Ok := Ok and then Character'Val
                    (Buffer (System.Storage_Elements.Storage_Offset
                       (I - Hello_Text'First + 1))) = Hello_Text (I);
               end loop;
            end if;
            Readers.Close (Reader);
         end if;
         Rose.Interfaces.Files.File.Client.Close (File);
         return Ok;
      end Reads_Hello;

      -----------
      -- Round --
      -----------

      function Round return Boolean is
         Ok : Boolean;
      begin
         Ok := not Installs ("package-test-changed.zip")
           and then not Installs ("package-test-other-key.zip")
           and then not Installs ("package-test-other-target.zip")
           and then Installs (Test_Archive);
         Layers.Remove (Layer, Test_Package, "1");
         return Ok and then not Layers.Has_Error and then Test_Package_Gone;
      end Round;

      ----------------
      -- Same_Names --
      ----------------

      function Same_Names return Boolean is
         Mine        : String (1 .. 64);
         Mine_Last   : Natural;
         Theirs      : String (1 .. 64);
         Theirs_Last : Natural;
         Next        : Positive := 1;
         --  The registry's position that the layer's next name must be,
         --  unless it is a package's command.
      begin
         Below_E := 0;
         Below_Pet := 0;
         Below_Zzz := 0;

         for Position in 1 .. Most_Names loop
            Layers.Name_At (Layer, Position, Mine, Mine_Last);
            if Layers.Has_Error then
               return False;
            end if;
            Registries.Name_At (Registry, Next, Theirs, Theirs_Last);
            if Registries.Has_Error then
               return False;
            end if;
            if Mine (1 .. Mine_Last) = Theirs (1 .. Theirs_Last) then
               if Mine_Last = 0 then
                  return Position > 1;
               end if;
               Next := Next + 1;
            elsif Mine_Last = 0 then

               --  The layer stopped before the registry did.

               return False;
            else

               --  A command of an installed package, which only the
               --  layer has.

               declare
                  Name : String renames Mine (1 .. Mine_Last);
               begin
                  if Name < "e" then
                     Below_E := Below_E + 1;
                  end if;
                  if Name < "pet" then
                     Below_Pet := Below_Pet + 1;
                  end if;
                  if Name < "zzz" then
                     Below_Zzz := Below_Zzz + 1;
                  end if;
               end;
            end if;
         end loop;
         return False;
      end Same_Names;

      --------------------
      -- Same_Positions --
      --------------------

      function Same_Positions
        (From  : String;
         Extra : Natural)
         return Boolean
      is
         Mine : constant Natural := Layers.First_Position (Layer, From);
      begin
         if Layers.Has_Error then
            return False;
         end if;
         declare
            Theirs : constant Natural :=
              Registries.First_Position (Registry, From);
         begin
            return not Registries.Has_Error
              and then Mine = Theirs + Extra;
         end;
      end Same_Positions;

      ------------------
      -- Send_Decimal --
      ------------------

      procedure Send_Decimal (Value : Natural) is
         Text  : String (1 .. 10);
         First : Positive := Text'Last + 1;
         Rest  : Natural := Value;
      begin
         loop
            First := First - 1;
            Text (First) := Character'Val (Character'Pos ('0') + Rest mod 10);
            Rest := Rest / 10;
            exit when Rest = 0;
         end loop;
         Init.Calls.Send_String (Standard_Output, Text (First .. Text'Last));
      end Send_Decimal;

      -----------------------
      -- Test_Package_Gone --
      -----------------------

      function Test_Package_Gone return Boolean is
      begin
         return not Test_Package_Listed and then not Finds (Test_Command);
      end Test_Package_Gone;

      -------------------------
      -- Test_Package_Listed --
      -------------------------

      function Test_Package_Listed return Boolean is
         Text : String (1 .. 64);
         Last : Natural;
         Size : constant Natural := Test_Package'Length;
      begin
         for Position in 1 .. Most_Names loop
            Layers.Installed_At (Layer, Position, Text, Last);
            if Layers.Has_Error or else Last = 0 then
               return False;
            elsif Last > Size
              and then Text (1 .. Size) = Test_Package
              and then Text (Size + 1) = ' '
            then
               return True;
            end if;
         end loop;
         return False;
      end Test_Package_Listed;

   begin
      if Packages = Rose.Capabilities.Null_Capability
        or else Commands = Rose.Capabilities.Null_Capability
      then
         Check ("packages is running", False);
         return False;
      end if;

      Layers.Open (Layer, Packages);
      Registries.Open (Registry, Commands);

      Check ("the names are the registry's", Same_Names);
      Check ("the first position is 1", Layers.First_Position (Layer, "") = 1
             and then not Layers.Has_Error);
      Check ("positions are the registry's",
             Same_Positions ("e", Below_E)
             and then Same_Positions ("pet", Below_Pet)
             and then Same_Positions ("zzz", Below_Zzz));
      Check ("finds a base command", Finds ("echo"));
      Check ("refuses an unknown command",
             not Finds ("no-such-command"));

      --  The install list's packages are installed (#2079), and the
      --  test package isn't yet.

      Check ("the test package isn't installed", Test_Package_Gone);

      declare
         Directory : constant
           Rose.Interfaces.Files.Directory.Client.Directory_Client :=
             Layers.Library (Layer, Test_Package, "1");
         pragma Unreferenced (Directory);
      begin
         Check ("has no package's library", Layers.Has_Error);
      end;

      Layers.Remove (Layer, Test_Package, "1");
      Check ("refuses to remove a package", Layers.Has_Error);

      --  Installs, from the test install's package, Rose.Core.Tests
      --  (#2193, #2336).

      if Tests = Rose.Capabilities.Null_Capability then
         Check ("has the test packages", False);
      else
         Check ("refuses a changed entry",
                not Installs ("package-test-changed.zip"));
         Check ("refuses an untrusted key",
                not Installs ("package-test-other-key.zip"));
         Check ("refuses the other target",
                not Installs ("package-test-other-target.zip"));
         Check ("still hasn't installed it", Test_Package_Gone);

         --  The indexes of the system's sources (ADR 0077, section 7;
         --  #2390): an ordinary build lists the source fixture, with the
         --  test key, whose indexes make-test-packages makes. A nightly
         --  or release build lists no test source (#2448).

         if Has_Fixture then
            Check ("accepts a system source's index",
                   Checks_Index ("index-1", "index-1.signature"));
            Check ("accepts a newer index",
                   Checks_Index ("index-2", "index-2.signature"));
            Check ("accepts the same index again",
                   Checks_Index ("index-2", "index-2.signature"));
            Check ("refuses an older index",
                   not Checks_Index ("index-1", "index-1.signature"));
            Check ("refuses the same number with other bytes",
                   not Checks_Index
                     ("index-2-other", "index-2-other.signature"));
            Check ("refuses another index's signature",
                   not Checks_Index ("index-2", "index-1.signature"));
            Check ("refuses a source that isn't the system's",
                   not Checks_Index
                     ("index-elsewhere", "index-elsewhere.signature"));
            Check ("refuses the other target's index",
                   not Checks_Index
                     ("index-other-target", "index-other-target.signature"));
         else
            Init.Calls.Send_String
              (Standard_Output,
               "packages test: no source fixture in this build: "
               & "index checks skipped" & NL);
         end if;

         --  An install and a remove, and the refusals, again: the first
         --  time, the server's clients make the caps for their operations,
         --  which they keep, so the caps are counted from the second.

         Check ("installs and removes it", Round);
         if Observer = Rose.Capabilities.Null_Capability then
            Check ("can count packages' caps", False);
         else
            Observers.Open (View, Observer);
            declare
               Before : constant Natural := Cap_Count;
               Again  : constant Boolean := Round;
               After  : constant Natural := Cap_Count;
            begin
               Check ("installs and removes it again", Again);
               Check ("can count packages' caps", Before > 0);
               if Before /= After then
                  Init.Calls.Send_String
                    (Standard_Output, "packages test: caps before ");
                  Send_Decimal (Before);
                  Init.Calls.Send_String (Standard_Output, ", after ");
                  Send_Decimal (After);
                  Init.Calls.Send_String (Standard_Output, (1 => NL));
               end if;
               Check ("keeps no cap for an install, a refusal or a remove",
                      Before = After);
            end;
            if Has_Fixture then
               declare
                  Before : constant Natural := Cap_Count;
                  Again  : constant Boolean :=
                    Checks_Index ("index-2", "index-2.signature")
                    and then not Checks_Index
                      ("index-1", "index-1.signature");
                  After  : constant Natural := Cap_Count;
               begin
                  Check ("checks indexes again", Again);
                  Check ("keeps no cap for an index check or a refusal",
                         Before = After);
               end;
            end if;
            Observers.Release (View);
            Observers.Close (View);
         end if;

         Check ("installs the test package", Installs (Test_Archive));
         declare
            Text : String (1 .. 64);
            Last : Natural;
         begin
            --  The install list's packages are listed too (#2079).

            Check ("lists the test package", Test_Package_Listed);
            Layers.Name_At
              (Layer, Layers.First_Position (Layer, Test_Command),
               Text, Last);
            Check ("lists its command",
                   not Layers.Has_Error
                   and then Text (1 .. Last) = Test_Command);
         end;
         Check ("finds its command", Finds (Test_Command));
         Check ("finds its qualified command",
                Finds ("rose.core.package_test." & Test_Command));

         Library := Layers.Library (Layer, Test_Package, "1");
         if Layers.Has_Error then
            Check ("gives its library", False);
         else
            Check ("gives its library", Reads_Hello);
            Directories.Close (Library);
         end if;

         Check ("refuses a second install", not Installs (Test_Archive));

         --  A package's name doesn't count case, and two names that give
         --  one archive name can't both be installed (ADR 0077,
         --  section 9; #2341).

         Library := Layers.Library (Layer, "rose.core.PACKAGE_TEST", "1");
         if Layers.Has_Error then
            Check ("finds it by its name in other case", False);
         else
            Check ("finds it by its name in other case", True);
            Directories.Close (Library);
         end if;
         Check ("takes its name in other case for it",
                not Installs ("package-test-case.zip"));
         Check ("refuses a name that gives its archive name",
                not Installs ("package-test-dotted.zip"));

         --  Updates and holds (ADR 0077, sections 6 and 9; #2086). The
         --  test package ends at 1.0.0, as it was, for the tests after
         --  this one.

         Check ("refuses an update to the same version",
                not Installs (Test_Archive, Replacing => True));
         Check ("refuses an update of a major that isn't installed",
                not Installs (Major_2, Replacing => True));
         Layers.Hold (Layer, Test_Package, "1");
         Check ("holds a major",
                not Layers.Has_Error
                and then Layers.Is_Held (Layer, Test_Package, "1")
                and then not Layers.Has_Error);
         Check ("refuses an update of a held major",
                not Installs (Later_Archive, Replacing => True)
                and then Lists_Version ("1.0.0"));
         Layers.Unhold (Layer, Test_Package, "1");
         Check ("ends a hold",
                not Layers.Has_Error
                and then not Layers.Is_Held (Layer, Test_Package, "1")
                and then not Layers.Has_Error);
         Check ("updates a major",
                Installs (Later_Archive, Replacing => True)
                and then Lists_Version ("1.1.0"));
         Check ("finds the new version's command", Finds (Test_Command));

         Library := Layers.Library (Layer, Test_Package, "1");
         if Layers.Has_Error then
            Check ("gives the new version's library", False);
         else
            Check ("gives the new version's library", Reads_Hello);
            Directories.Close (Library);
         end if;

         Check ("installs a package that needs the new version",
                Installs (Needs_Later_Archive));
         Check ("gives the lowest version that it needs",
                Lists_Need
                  (Needs_Later & " 1 " & Test_Package & " 1 1.1.0"));
         Check ("refuses to go below what a package needs",
                not Installs (Test_Archive, Replacing => True)
                and then Lists_Version ("1.1.0"));
         Layers.Remove (Layer, Needs_Later, "1");
         Check ("removes it", not Layers.Has_Error);
         Check ("goes back to an older version",
                Installs (Test_Archive, Replacing => True)
                and then Lists_Version ("1.0.0"));
         Check ("finds the older version's command", Finds (Test_Command));

         --  The update boot's offers (ADR 0077, sections 8 and 10;
         --  #2088). The test package ends at 1.0.0 again.

         Layers.Hold (Layer, Test_Package, "1");
         Check ("leaves a held major on offer",
                Installs (Later_Archive, Offering => True,
                          Expected => Maintenance.Held)
                and then Lists_Version ("1.0.0"));
         Layers.Unhold (Layer, Test_Package, "1");
         Check ("updates to a newer version on offer",
                Installs (Later_Archive, Offering => True,
                          Expected => Maintenance.Updated)
                and then Lists_Version ("1.1.0"));
         Check ("leaves the same version on offer",
                Installs (Later_Archive, Offering => True,
                          Expected => Maintenance.Current));
         Check ("never goes back on offer",
                Installs (Test_Archive, Offering => True,
                          Expected => Maintenance.Newer_Installed)
                and then Lists_Version ("1.1.0"));
         Check ("installs a new major on offer",
                Installs (Major_2, Offering => True,
                          Expected => Maintenance.New_Major)
                and then Lists_Version ("1.1.0"));
         Library := Layers.Library (Layer, Test_Package, "2");
         if Layers.Has_Error then
            Check ("gives the new major's library", False);
         else
            Check ("gives the new major's library", True);
            Directories.Close (Library);
         end if;
         Layers.Remove (Layer, Test_Package, "2");
         Check ("removes the new major", not Layers.Has_Error);
         Check ("leaves a package that isn't installed on offer",
                Installs (Needs_Later_Archive, Offering => True,
                          Expected => Maintenance.Not_Installed)
                and then not Lists_Need
                  (Needs_Later & " 1 " & Test_Package & " 1 1.1.0"));
         Check ("goes back for the tests after this one",
                Installs (Test_Archive, Replacing => True)
                and then Lists_Version ("1.0.0"));
      end if;

      --  The caps that the clients got for their operations. Closing
      --  either would delete the caps that init was given, too.

      for Cap of Rose.Capabilities.Capability_Array'
        (Layers.Get_Find_Cap (Layer), Layers.Get_First_Position_Cap (Layer),
         Layers.Get_Name_At_Cap (Layer), Layers.Get_Installed_At_Cap (Layer),
         Layers.Get_Library_Cap (Layer), Layers.Get_Install_Cap (Layer),
         Layers.Get_Remove_Cap (Layer), Layers.Get_Check_Index_Cap (Layer),
         Layers.Get_Need_At_Cap (Layer), Layers.Get_Update_Cap (Layer),
         Layers.Get_Hold_Cap (Layer), Layers.Get_Unhold_Cap (Layer),
         Layers.Get_Is_Held_Cap (Layer), Layers.Get_Offer_Cap (Layer),
         Registries.Get_Find_Cap (Registry),
         Registries.Get_First_Position_Cap (Registry),
         Registries.Get_Name_At_Cap (Registry))
      loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;

      Check ("done", Passed);
      return Passed;
   end Packages_Test;

   -------------------
   -- Page_Out_Test --
   -------------------

   function Page_Out_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Checkpointer    : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      package Named renames Rose.Interfaces.Common.Named.Client;

      Fill_Pages : constant := Rose.Limits.Min_Memory_MB * 320;
      --  One and a quarter times the least memory that Rose runs in, 120 MiB
      --  on i686 and 160 MiB on x86_64: more than the machine of the boot
      --  tests has (scripts/qemu-test-lib.sh, #1769). Page_probe fills at
      --  most this many.

      Launch_Cap : constant Rose.Capabilities.Capability :=
                     Init.Calls.Find_In_Map (Find_Cap, "page_probe");
      Passed     : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      procedure Launch
        (Bank_Cap   : Rose.Capabilities.Capability;
         Pages      : Natural;
         Checkpoint : Rose.Capabilities.Capability;
         Target     : Rose.Capabilities.Capability;
         Writer     : out Rose.Capabilities.Capability;
         Probe      : out Rose.Capabilities.Capability);
      --  Launch page_probe against Bank_Cap, with Pages, Checkpoint and
      --  Target, and return its Writer and Named interfaces, or null
      --  caps if it did not start.

      procedure Run (With_Checkpoints : Boolean);
      --  Fill Fill_Pages with a filler in a bank of its own, while a
      --  caller's buffer is lent to it, and read them back. With
      --  checkpoints, the filler takes one after each chunk, so the pages
      --  mem frees are clean. Without, every page it frees is changed,
      --  so it pages them out to the log, and asks for checkpoints when
      --  its table of changes fills (#974).

      function Take_Checkpoint return Boolean;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "page", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ------------
      -- Launch --
      ------------

      procedure Launch
        (Bank_Cap   : Rose.Capabilities.Capability;
         Pages      : Natural;
         Checkpoint : Rose.Capabilities.Capability;
         Target     : Rose.Capabilities.Capability;
         Writer     : out Rose.Capabilities.Capability;
         Probe      : out Rose.Capabilities.Capability)
      is
         Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
         Endpoint : Rose.Capabilities.Capability;
         Params   : aliased Rose.Invocation.Invocation_Record;
      begin
         Writer := Rose.Capabilities.Null_Capability;
         Probe := Rose.Capabilities.Null_Capability;

         Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
         Endpoint :=
           Rose.Interfaces.Processes.Launch.Client.Launch_Command
             (Launcher, Bank_Cap);
         if Endpoint = Rose.Capabilities.Null_Capability then
            return;
         end if;

         --  Its roles' caps and its arguments, as src/utilities/
         --  page_probe/rose-core-page_probe.idl declares them:
         --  Create_Endpoint and Standard_Output, then Checkpoint and
         --  Target, and Pages in the first data word. It replies with its
         --  Writer and Named interfaces.

         Rose.System_Calls.Initialize_Send (Params, Endpoint);
         Rose.Launch_Calls.Start;
         Rose.Launch_Calls.Send_Cap
           (Params, "Caps.Create_Endpoint", Create_Endpoint);
         Rose.Launch_Calls.Send_Cap
           (Params, "Streams.Standard_Output", Standard_Output);
         Rose.Launch_Calls.Send_Cap (Params, "Checkpoint", Checkpoint);
         Rose.Launch_Calls.Send_Cap (Params, "Target", Target);
         Rose.Launch_Calls.Send_Word
           (Params, "Pages", Rose.Words.Word (Pages));
         Rose.Launch_Calls.Send_Names (Params);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Receive_Caps (Params, 2);
         Rose.System_Calls.Invoke_Capability (Params);

         if not Params.Control.Flags (Rose.Invocation.Error)
           and then Params.Control.Flags (Rose.Invocation.Send_Words)
           and then Params.Data (0) = Completed
           and then Params.Control.Flags (Rose.Invocation.Send_Caps)
         then
            Writer := Params.Caps (0);
            Probe := Params.Caps (1);
         end if;
      end Launch;

      ---------
      -- Run --
      ---------

      procedure Run (With_Checkpoints : Boolean) is
         Bank_Cap : constant Rose.Capabilities.Capability :=
                      Init.Grants.Bank (Page_Probe_Page_Limit,
                                        Probe_Region_Limit);
         Bank     : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
         Filler   : Rose.Capabilities.Capability;
         Caller   : Rose.Capabilities.Capability;
         Unused   : Rose.Capabilities.Capability;
         Client   : Named.Named_Client;
         Text     : String (1 .. 16);
         Last     : Natural;
      begin
         if Bank_Cap = Rose.Capabilities.Null_Capability then
            Check ("make a bank", False);
            return;
         end if;

         Rose.Interfaces.Storage.Bank.Client.Open (Bank, Bank_Cap);

         Launch (Bank_Cap, Fill_Pages,
                 (if With_Checkpoints then Checkpointer
                  else Rose.Capabilities.Null_Capability),
                 Rose.Capabilities.Null_Capability,
                 Filler, Unused);
         Launch (Bank_Cap, 0, Rose.Capabilities.Null_Capability, Filler,
                 Unused, Caller);

         if Filler = Rose.Capabilities.Null_Capability
           or else Caller = Rose.Capabilities.Null_Capability
         then
            Check ("launch the filler and the caller", False);
            Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
            return;
         end if;

         --  The caller filled its buffer when it was launched. After the
         --  checkpoint the buffer is clean, so mem could drop it, but for
         --  the call in progress. Without, it is changed, so mem could
         --  page it out, but for the call.

         if With_Checkpoints then
            Check ("checkpoint the caller's buffer", Take_Checkpoint);
         end if;

         Named.Open (Client, Caller);
         Named.Name (Client, Text, Last);
         Check ((if With_Checkpoints
                 then "fill 80 MiB, checkpointing as it goes"
                 else "fill 80 MiB with no checkpoints")
                & ", and read it and the pinned buffer back",
                not Named.Has_Error
                and then Last in Text'Range
                and then Text (1 .. Last) = "passed");

         Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
      end Run;

      ---------------------
      -- Take_Checkpoint --
      ---------------------

      function Take_Checkpoint return Boolean is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Checkpointer);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         return not Params.Control.Flags (Rose.Invocation.Error)
           and then Params.Control.Flags (Rose.Invocation.Send_Words)
           and then Params.Data (0) = 1;
      end Take_Checkpoint;

   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Checkpointer = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Run (With_Checkpoints => True);
      Run (With_Checkpoints => False);
      return Passed;
   end Page_Out_Test;

   --------------
   -- PCI_Test --
   --------------

   function PCI_Test
     (Bus             : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word_32;
      package Bus_Client renames Rose.Interfaces.Devices.Pci_Bus.Client;
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;

      IDE_Ids : constant array (1 .. 2) of Rose.Words.Word_32 :=
                  (16#7010#, 16#7111#);
      --  PIIX3's and PIIX4's IDE controllers, which ata knows

      Passed     : Boolean := True;
      Bus_Item   : Bus_Client.Pci_Bus_Client;
      Device     : Device_Client.Pci_Device_Client;
      IDE_Id     : Rose.Words.Word_32 := 0;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "pci", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      Bus_Client.Open (Bus_Item, Bus);

      for Id of IDE_Ids loop
         Device := Bus_Client.Find_Device (Bus_Item, 16#8086#, Id, 0);
         if not Bus_Client.Has_Error then
            IDE_Id := Id;
            exit;
         end if;
      end loop;

      Check ("IDE controller found", IDE_Id /= 0);
      if IDE_Id = 0 then
         return False;
      end if;

      declare
         Second : constant Device_Client.Pci_Device_Client :=
                    Bus_Client.Find_Device (Bus_Item, 16#8086#, IDE_Id, 1);
         pragma Unreferenced (Second);
      begin
         Check ("no second IDE controller", Bus_Client.Has_Error);
      end;

      Check ("vendor id read back",
             Device_Client.Vendor_Id (Device) = 16#8086#
             and then Device_Client.Read_Config (Device, 0) mod 65536
                        = 16#8086#);

      --  The IDE controller found by its class, as the controller says it
      --  is, is the same device (#1967).

      declare
         Class_Reg : constant Rose.Words.Word_32 :=
                       Device_Client.Read_Config (Device, 2);
         Location  : constant Rose.Words.Word_32 :=
                       Device_Client.Location (Device);
         By_Class  : constant Device_Client.Pci_Device_Client :=
                       Bus_Client.Find_Class
                         (Bus_Item, Class_Reg / 2 ** 24,
                          Class_Reg / 2 ** 16 mod 256,
                          Class_Reg / 2 ** 8 mod 256, 0);
      begin
         Check ("IDE controller found by class",
                not Bus_Client.Has_Error
                and then Class_Reg / 2 ** 16 = 16#0101#
                and then Device_Client.Location (By_Class) = Location);

         declare
            Second : constant Device_Client.Pci_Device_Client :=
                       Bus_Client.Find_Class
                         (Bus_Item, Class_Reg / 2 ** 24,
                          Class_Reg / 2 ** 16 mod 256,
                          Class_Reg / 2 ** 8 mod 256, 1);
            pragma Unreferenced (Second);
         begin
            Check ("no second IDE controller by class",
                   Bus_Client.Has_Error);
         end;
      end;

      declare
         Is_IO      : Boolean;
         Base, Size : Rose.Words.Word_32;
      begin
         Device_Client.Get_Bar (Device, 4, Is_IO, Base, Size);
         Check ("BAR 4 is 16 I/O ports",
                not Device_Client.Has_Error and then Is_IO
                and then Size = 16 and then Base /= 0);
      end;

      declare
         Old  : constant Rose.Words.Word_32 :=
                  Device_Client.Read_Config (Device, 1) mod 65536;
      begin
         Device_Client.Set_Command (Device, Old and 16#0407#);
         Check ("command register written back unchanged",
                not Device_Client.Has_Error
                and then Device_Client.Read_Config (Device, 1) mod 65536
                           = Old);

         Device_Client.Set_Command (Device, 16#0100#);
         Check ("other command bits refused",
                Device_Client.Has_Error
                and then Device_Client.Read_Config (Device, 1) mod 65536
                           = Old);
      end;

      declare
         Old : constant Rose.Words.Word_32 :=
                 Device_Client.Read_Config (Device, 16);
         --  The IDE timing register, which is written back as it is
         BAR_0 : constant Rose.Words.Word_32 :=
                   Device_Client.Read_Config (Device, 4);
      begin
         Device_Client.Write_Config (Device, 16, Old);
         Check ("device register written back unchanged (#1966)",
                not Device_Client.Has_Error
                and then Device_Client.Read_Config (Device, 16) = Old);

         Device_Client.Write_Config (Device, 4, 0);
         Check ("header register write refused",
                Device_Client.Has_Error
                and then Device_Client.Read_Config (Device, 4) = BAR_0);

         Device_Client.Write_Config (Device, 64, 0);
         Check ("register past 63 refused", Device_Client.Has_Error);
      end;

      declare
         Owner   : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;
         Other   : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;
         Prog_IF : constant Rose.Words.Word :=
                     Rose.Words.Word
                       (Device_Client.Read_Config (Device, 2) / 2 ** 8
                        mod 256);
         Client : Device_Client.Pci_Device_Client;
         Cap    : constant Rose.Capabilities.Capability :=
                    Init.Grants.PCI_Device
                      (Owner, Bus, 16#8086#, Rose.Words.Word (IDE_Id), 0,
                     Client);
      begin
         Check ("device granted", Cap /= Rose.Capabilities.Null_Capability);
         Check ("BAR 4 ports refused, since ata has them (#1233)",
                Cap /= Rose.Capabilities.Null_Capability
                and then Init.Grants.PCI_Ports
                  (Owner, Client, 4,
                   Rose.Init_Capabilities.Port_In_Range_Endpoint,
                   Rose.Init_Capabilities.Port_Size_8)
                = Rose.Capabilities.Null_Capability);
         Check ("device refused to another owner",
                Init.Grants.PCI_Device
                  (Other, Bus, 16#8086#, Rose.Words.Word (IDE_Id), 0,
                 Client)
                = Rose.Capabilities.Null_Capability);
         Check ("device refused to another owner by class (#1967)",
                Init.Grants.PCI_Class (Other, Bus, 1, 1, Prog_IF, 0, Client)
                = Rose.Capabilities.Null_Capability);
         Check ("device given to its owner again by class",
                Init.Grants.PCI_Class (Owner, Bus, 1, 1, Prog_IF, 0, Client)
                /= Rose.Capabilities.Null_Capability);
      end;

      return Passed;
   end PCI_Test;

   ----------------
   -- Ports_Test --
   ----------------

   function Ports_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;

      Data : constant := 16#2E8#;

      Reader : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;
      Writer : constant Init.Grants.Owner_Id := Init.Grants.Next_Owner;

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Granted
        (Owner       : Init.Grants.Owner_Id;
         Endpoint    : Rose.Words.Word;
         First, Last : Rose.Words.Word)
         return Boolean
      is (Init.Grants.Ports
            (Owner, Endpoint, Rose.Init_Capabilities.Port_Size_8,
             First, Last)
          /= Rose.Capabilities.Null_Capability);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "ports", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      Check ("read granted",
             Granted (Reader, Rose.Init_Capabilities.Port_In_Endpoint,
                      Data, Data));
      Check ("write of the same port granted to another owner",
             Granted (Writer, Rose.Init_Capabilities.Port_Out_Endpoint,
                      Data, Data));
      Check ("overlapping read refused to another owner",
             not Granted
               (Writer, Rose.Init_Capabilities.Port_In_Range_Endpoint,
                Data, Data + 1));
      Check ("overlapping write refused to another owner",
             not Granted
               (Reader, Rose.Init_Capabilities.Port_Out_Range_Endpoint,
                Data, Data + 1));
      Check ("read granted to its owner again",
             Granted (Reader, Rose.Init_Capabilities.Port_In_Endpoint,
                      Data, Data));
      return Passed;
   end Ports_Test;

   -----------------------
   -- Process_Caps_Test --
   -----------------------

   function Process_Caps_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Words;
      use Rose.Cap_Readings;

      Init_Oid      : constant Rose.Words.Word := 2;
      Kernel_Kind   : constant Rose.Words.Word_8 := 7;
      Endpoint_Kind : constant Rose.Words.Word_8 := 4;
      --  Rose.Capabilities.Layout.Capability_Type'Pos of Kernel_Cap and
      --  Endpoint_Cap.

      Passed       : Boolean := True;
      Total        : Natural := 0;
      Last_Slot    : Rose.Words.Word_32 := 0;
      In_Order     : Boolean := True;
      Readings_Cap : Boolean := False;
      Caps_Cap     : Boolean := False;
      Endpoint     : Boolean := False;
      From         : Rose.Words.Word := 0;
      Next         : Rose.Words.Word := 0;
      Pages        : Natural := 0;
      Count        : Natural;
      Ignore       : Rose.Words.Word;
      Walk         : Rose.Capabilities.Capability :=
                       Rose.System_Calls.Next_Slot
                         (Rose.Capabilities.Null_Capability);
      Walk_Agrees  : Boolean := True;
      --  Init's slots, walked with the Next_Slot flag (#1038), alongside
      --  the readings, which must give the same slots.

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Read
        (Process : Rose.Words.Word;
         From    : Rose.Words.Word;
         Buffer  : Boolean;
         Count   : out Natural;
         Next    : out Rose.Words.Word)
         return Boolean;
      --  Ask for Process's caps from slot From, into Caps_Buffer if
      --  Buffer is True. False if the kernel refused.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "process caps", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ----------
      -- Read --
      ----------

      function Read
        (Process : Rose.Words.Word;
         From    : Rose.Words.Word;
         Buffer  : Boolean;
         Count   : out Natural;
         Next    : out Rose.Words.Word)
         return Boolean
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send
           (Params, Rose.Init_Capabilities.Process_Caps_Cap);
         Rose.System_Calls.Send_Word (Params, Process);
         Rose.System_Calls.Send_Word (Params, From);
         if Buffer then
            Rose.System_Calls.Send_Buffer
              (Params, Rose.Limits.Page_Size, Caps_Buffer'Address,
               Writable => True);
         end if;
         Rose.System_Calls.Receive_Words (Params, 2);
         Rose.System_Calls.Invoke_Capability (Params);

         Count := 0;
         Next := 0;
         if Params.Control.Flags (Rose.Invocation.Error) then
            return False;
         end if;

         Count := Natural'Min (Natural (Params.Data (0)),
                               Caps_Buffer'Length);
         Next := Params.Data (1);
         return True;
      end Read;

   begin
      Check ("a call with no buffer is refused",
             not Read (Init_Oid, 1, False, Count, Ignore));
      Check ("a process that isn't there is refused",
             not Read (16#FFFF_FFF0#, 1, True, Count, Ignore));

      loop
         if not Read (Init_Oid, From, True, Count, Next) then
            Check ("init's caps are read", False);
            return False;
         end if;

         Pages := Pages + 1;

         for I in 1 .. Count loop
            declare
               R : Cap_Reading renames Caps_Buffer (I);
            begin
               Total := Total + 1;
               In_Order := In_Order and then R.Slot > Last_Slot;
               Last_Slot := R.Slot;

               Walk_Agrees := Walk_Agrees
                 and then Rose.Words.Word_32 (Walk) = R.Slot;
               Walk := Rose.System_Calls.Next_Slot (Walk);

               if R.Slot = Rose.Init_Capabilities.Process_Readings_Cap then
                  Readings_Cap := R.Cap_Type = Kernel_Kind
                    and then R.Endpoint = 31
                    and then (R.Flags and Valid_Flag) /= 0;
               elsif R.Slot = Rose.Init_Capabilities.Process_Caps_Cap then
                  Caps_Cap := R.Cap_Type = Kernel_Kind
                    and then R.Endpoint = 32
                    and then (R.Flags and Valid_Flag) /= 0;
               elsif R.Cap_Type = Endpoint_Kind
                 and then R.Endpoint_Id /= 0
                 and then R.Server /= 0
                 and then (R.Flags and Valid_Flag) /= 0
               then
                  Endpoint := True;
               end if;
            end;
         end loop;

         exit when Next = 0 or else Pages > 40;
         From := Next;
      end loop;

      Check ("init's caps are read to the end", Next = 0);
      Check ("init holds its own caps and more",
             Total > Rose.Init_Capabilities.Last_Cap);
      Check ("the slots come in order", In_Order);
      Check ("the process readings cap is kernel endpoint 31",
             Readings_Cap);
      Check ("the process caps cap is kernel endpoint 32", Caps_Cap);
      Check ("init holds a valid endpoint cap, with its id and server",
             Endpoint);

      Check ("next slot walks the same slots as the readings",
             Walk_Agrees);
      Check ("next slot after the last is none",
             Walk = Rose.Capabilities.Null_Capability);
      Check ("next slot after init's own caps is above them",
             Rose.System_Calls.Next_Slot (Rose.Init_Capabilities.Last_Cap)
             > Rose.Init_Capabilities.Last_Cap);
      Check ("next slot from a number past the table is none",
             Rose.System_Calls.Next_Slot (16#FFFF_FFF0#)
             = Rose.Capabilities.Null_Capability);

      Check ("a read from a slot starts there",
             Read (Init_Oid, Rose.Init_Capabilities.Process_Caps_Cap, True,
                   Count, Ignore)
             and then Count > 0
             and then Caps_Buffer (1).Slot
               = Rose.Init_Capabilities.Process_Caps_Cap);

      return Passed;
   end Process_Caps_Test;

   ---------------------------
   -- Process_Readings_Test --
   ---------------------------

   function Process_Readings_Test
     (Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Words;

      Passed      : Boolean := True;
      Total       : Natural := 0;
      Found_Idle  : Boolean := False;
      Found_Init  : Boolean := False;
      Init_Calls  : Rose.Words.Word_64 := 0;
      Charged     : Rose.Words.Word_64 := 0;
      Clock_Ticks : Rose.Words.Word_64 := 0;
      Refused     : Boolean;
      Next        : Rose.Words.Word := 0;
      Pages       : Natural := 0;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "process readings", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send
           (Params, Rose.Init_Capabilities.Process_Readings_Cap);
         Rose.System_Calls.Receive_Words (Params, 4);
         Rose.System_Calls.Invoke_Capability (Params);
         Refused := Params.Control.Flags (Rose.Invocation.Error);
      end;

      loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
            Count  : Natural;
         begin
            Rose.System_Calls.Initialize_Send
              (Params, Rose.Init_Capabilities.Process_Readings_Cap);
            Rose.System_Calls.Send_Word (Params, Next);
            Rose.System_Calls.Send_Buffer
              (Params, Rose.Limits.Page_Size, Readings_Buffer'Address,
               Writable => True);
            Rose.System_Calls.Receive_Words (Params, 4);
            Rose.System_Calls.Invoke_Capability (Params);

            if Params.Control.Flags (Rose.Invocation.Error) then
               Check ("the table is read", False);
               return False;
            end if;

            Pages := Pages + 1;
            Count := Natural'Min (Natural (Params.Data (0)),
                                  Readings_Buffer'Length);
            Next := Params.Data (1);
            Clock_Ticks := Rose.Words.Word_64 (Params.Data (2))
              + 2 ** 32 * Rose.Words.Word_64 (Params.Data (3));

            for I in 1 .. Count loop
               declare
                  Oid : constant Rose.Words.Word_64 := Readings_Buffer (I).Oid;
               begin
                  Total := Total + 1;
                  Charged := Charged + Readings_Buffer (I).CPU_Ticks;
                  if Oid = 1 then
                     Found_Idle := Readings_Buffer (I).Name (1 .. 4) = "idle";
                  elsif Oid = 2 then
                     Found_Init := True;
                     Init_Calls := Readings_Buffer (I).Invocations;
                  end if;
               end;
            end loop;
         end;

         exit when Next = 0 or else Pages > 4;
      end loop;

      Check ("a call with no buffer is refused", Refused);
      Check ("the table is read to its end", Next = 0);
      Check ("there are processes", Total > 2);
      Check ("idle is there", Found_Idle);
      Check ("init is there", Found_Init);
      Check ("init has invoked caps", Init_Calls > 0);
      Check ("ticks were charged", Charged > 0);
      Check ("no more ticks charged than counted", Charged <= Clock_Ticks);

      return Passed;
   end Process_Readings_Test;

   -------------
   -- Replace --
   -------------

   function Replace
     (Replace_Process : Rose.Capabilities.Capability;
      Control         : Rose.Capabilities.Capability;
      Program         : Rose.Capabilities.Capability;
      Results         : Natural)
      return Boolean
   is
      use type Rose.Words.Word;
      package Replacements renames Rose.Interfaces.Processes.Replacement
        .Client;
      Launcher    : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint    : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Params      : aliased Rose.Invocation.Invocation_Record;
      Replacer    : Rose.Interfaces.Processes.Replacer.Client.Replacer_Client;
      Replacement : Replacements.Replacement_Client;
      Ready       : Boolean := False;
      Committed   : Boolean := False;

      function Start_Replacement return Replacements.Replacement_Client;
      --  Ask mem to start the replacement. Mem refuses with
      --  Request_Would_Block until a checkpoint has made room for the
      --  handover (#2122): the tests before this one change pages up to
      --  mem's limit. Wait on the timer, which lets the checkpoint run, and
      --  ask again (#2263).

      function Wait_Until_Ready return Boolean;
      --  Ask Replacement until the old version is between calls

      -----------------------
      -- Start_Replacement --
      -----------------------

      function Start_Replacement return Replacements.Replacement_Client is
         use type Rose.Invocation.Invocation_Error;
         package Replacer_Client renames
           Rose.Interfaces.Processes.Replacer.Client;
         Said_So : Boolean := False;
      begin
         for Attempt in 1 .. Rose.Limits.Replacement_Room_Waits loop
            declare
               Result : constant Replacements.Replacement_Client :=
                 Replacer_Client.Replace_Process (Replacer, Control);
            begin
               if not Replacer_Client.Has_Error
                 or else Replacer_Client.Get_Last_Error
                   /= Rose.Invocation.Request_Would_Block
                 or else Attempt = Rose.Limits.Replacement_Room_Waits
               then
                  return Result;
               end if;
            end;

            if not Said_So then
               Init.Calls.Send_String
                 ("init: waiting for a checkpoint to make room for a"
                  & " replacement" & NL);
               Said_So := True;
            end if;
            Init.Boot_Steps.Wait
              (Rose.Limits.Replacement_Room_Wait_Milliseconds);
         end loop;
         return Replacer_Client.Replace_Process (Replacer, Control);
      end Start_Replacement;

      ----------------------
      -- Wait_Until_Ready --
      ----------------------

      function Wait_Until_Ready return Boolean is
      begin
         for Attempt in 1 .. 100_000 loop
            if Replacements.Ready (Replacement) then
               return True;
            end if;
         end loop;
         return False;
      end Wait_Until_Ready;

   begin
      if Replace_Process = Rose.Capabilities.Null_Capability
        or else Control = Rose.Capabilities.Null_Capability
        or else Program = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      --  Only the new version's calls reach the old version until
      --  Commit.

      Rose.Interfaces.Processes.Replacer.Client
        .Open (Replacer, Replace_Process);
      Replacement := Start_Replacement;
      if Replacements.Get_Interface_Cap (Replacement)
        = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Ready := Wait_Until_Ready;

      if Ready then
         declare
            Sibling : constant Rose.Interfaces.Storage.Bank.Client
              .Bank_Client :=
              Replacements.Bank (Replacement);
         begin
            Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Program);
            Endpoint :=
              Rose.Interfaces.Processes.Launch.Client.Launch_Command
                (Launcher,
                 Rose.Interfaces.Storage.Bank.Client
                   .Get_Interface_Cap (Sibling));
         end;
      end if;

      if Endpoint /= Rose.Capabilities.Null_Capability then
         Replacements.Allow (Replacement, Endpoint);

         --  Previous alone, as the updater sends it (#830).

         Rose.System_Calls.Initialize_Send (Params, Endpoint);
         Rose.Launch_Calls.Start;
         Rose.Launch_Calls.Send_Cap (Params, "Previous", Control);
         Rose.Launch_Calls.Send_Names (Params);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Receive_Caps (Params, Results);
         Rose.System_Calls.Invoke_Capability (Params);

         --  The old version has just answered the new version's
         --  calls, and has to be between calls again (#926).

         Committed :=
           not Params.Control.Flags (Rose.Invocation.Error)
           and then Params.Control.Flags (Rose.Invocation.Send_Words)
           and then Params.Data (0) = Completed
           and then Wait_Until_Ready
           and then Replacements.Commit (Replacement);
      end if;

      Replacements.Release (Replacement);
      return Committed;
   end Replace;

   ------------------
   -- Replace_Auth --
   ------------------

   --  The auth command's launch call, as src/utilities/auth/
   --  rose-core-auth.idl declares it: Create_Endpoint, Find_Command,
   --  Cap_Set_Service and Kinds, then Previous; and its results Auth,
   --  Admin and Control.

   function Replace_Auth
     (Find_Cap        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability;
      Control         : Rose.Capabilities.Capability)
      return Boolean
   is (Replace
         (Replace_Process => Replace_Process,
          Control         => Control,
          Program         => Init.Calls.Find_In_Map (Find_Cap, "auth"),
          Results         => 3));

   -----------------------
   -- Replace_Held_File --
   -----------------------

   function Replace_Held_File
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Holder_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_file");
      File_Cap   : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "file");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
      Control    : Rose.Capabilities.Capability;

      function Completes return Boolean
      is (not Params.Control.Flags (Rose.Invocation.Error)
          and then Params.Control.Flags (Rose.Invocation.Send_Words)
          and then Params.Data (0) = Completed
          and then Params.Control.Flags (Rose.Invocation.Send_Caps));
      --  The launch call in Params completed, with caps.

   begin
      if Holder_Cap = Rose.Capabilities.Null_Capability
        or else File_Cap = Rose.Capabilities.Null_Capability
        or else Replace_Process = Rose.Capabilities.Null_Capability
        or else Cap_Sets = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Holder_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_file/
      --  rose-core-hold_file.idl declares them: Create_Endpoint,
      --  Standard_Output, Find_Command and Cap_Set_Service. It replies
      --  with the file's Replaceable, once it holds the file.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Standard_Output,
          Commands,
          Cap_Sets));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if not Completes then
         return False;
      end if;
      Control := Params.Caps (0);

      --  The file command's launch call, as src/drivers/file/
      --  rose-core-file.idl declares it: Create_Endpoint and
      --  Cap_Set_Service, then Previous, and its results Served and
      --  Control.

      return Replace
        (Replace_Process => Replace_Process,
         Control         => Control,
         Program         => File_Cap,
         Results         => 2);
   end Replace_Held_File;

   -----------------------
   -- Replace_Held_User --
   -----------------------

   function Replace_Held_User
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Holder_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_home");
      User_Cap   : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "user");
      Home_Cap   : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "directory");
      User_Ctl   : Rose.Capabilities.Capability;
      Home_Ctl   : Rose.Capabilities.Capability;
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Holder_Cap = Rose.Capabilities.Null_Capability
        or else User_Cap = Rose.Capabilities.Null_Capability
        or else Home_Cap = Rose.Capabilities.Null_Capability
        or else Cap_Sets = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Holder_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_home/
      --  rose-core-hold_home.idl declares them: Create_Endpoint,
      --  Standard_Output, Find_Command and Cap_Set_Service. It replies
      --  with the Replaceable interfaces of the user server and the home
      --  directory, once it holds the user.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Cap (Params, "Commands.Find_Command", Commands);
      Rose.Launch_Calls.Send_Cap (Params, "Caps.Cap_Set_Service", Cap_Sets);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return False;
      end if;

      User_Ctl := Params.Caps (0);
      Home_Ctl := Params.Caps (1);

      --  The user command's launch call, as src/utilities/user/
      --  rose-core-user.idl declares it: Create_Endpoint,
      --  Cap_Set_Service, Home, Bank and First_Process, then Previous,
      --  and its name,
      --  which a new version takes from the old one; and its results
      --  User and Control. Then the directory command's, as src/drivers/
      --  directory/rose-core-directory.idl declares it: Create_Endpoint,
      --  Cap_Set_Service, File_Launch, Directory_Launch and Kinds, then
      --  Previous; and its results Served and Control.

      return Replace
          (Replace_Process => Replace_Process,
           Control         => User_Ctl,
           Program         => User_Cap,
           Results         => 2)
        and then Replace
          (Replace_Process => Replace_Process,
           Control         => Home_Ctl,
           Program         => Home_Cap,
           Results         => 2);
   end Replace_Held_User;

   ------------------
   -- Report_Check --
   ------------------

   procedure Report_Check
     (Output : Rose.Capabilities.Capability;
      Test   : String;
      Name   : String;
      Ok     : Boolean)
   is
      Line : String (1 .. 200);
      Last : Natural := 0;
      --  A fixed buffer, since init is built with a bound on its stack
      --  use. A line too long for it is cut short.

      procedure Add (Text : String);

      ---------
      -- Add --
      ---------

      procedure Add (Text : String) is
      begin
         for Ch of Text loop
            exit when Last = Line'Last;
            Last := Last + 1;
            Line (Last) := Ch;
         end loop;
      end Add;

   begin
      Add (Test);
      Add (" test: ");
      Add (Name);
      Add ((if Ok then ": ok" else ": FAIL"));
      if Last = Line'Last then
         Line (Last) := NL;
      else
         Add ((1 => NL));
      end if;
      Init.Calls.Send_String (Output, Line (1 .. Last));
   end Report_Check;

   ---------
   -- Run --
   ---------

   function Run
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Screen          : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Replace_Process : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Remote_Hosts    : Rose.Capabilities.Capability;
      Network_Status  : Rose.Capabilities.Capability;
      Resolver        : Rose.Capabilities.Capability;
      Http            : Rose.Capabilities.Capability;
      Leander_Library : Rose.Capabilities.Capability;
      Tests_Library   : Rose.Capabilities.Capability;
      User_Layers     : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "run_self_tests");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  The command replies when the tests have finished.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Storage.Storage_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Screens.Screen_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Processes.Replace_Process");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.Remote_Hosts_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.Status_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.Resolver_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.HTTP_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Language.Leander_Library");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Core.Tests_Library");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "User_Layers");
      Rose.System_Calls.Send_Caps
        (Params,
         (Standard_Output,
          Create_Endpoint,
          Commands,
          Clock,
          Test_Bank,
          Screen,
          Create_Signal,
          Cap_Sets,
          Replace_Process,
          Timer,
          Remote_Hosts,
          Network_Status,
          Resolver,
          Http,
          Leander_Library,
          Tests_Library,
          User_Layers));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Run;

   --------------
   -- Run_Echo --
   --------------

   function Run_Echo
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "echo");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its role, as src/utilities/echo/rose-core-echo.idl declares it,
      --  and New_Line false, so that it writes nothing.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Word (Params, "New_Line", 0);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Run_Echo;

   --------------------------
   -- Start_Cap_Set_Holder --
   --------------------------

   function Start_Cap_Set_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_cap_set");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Cap_Sets = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_cap_set/
      --  rose-core-hold_cap_set.idl declares them: Create_Endpoint,
      --  Standard_Output, Find_Command and Cap_Set_Service. The command
      --  replies once it has made its set.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Standard_Output,
          Commands,
          Cap_Sets));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Cap_Set_Holder;

   -----------------------
   -- Start_Caps_Holder --
   -----------------------

   function Start_Caps_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_caps");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_caps/
      --  rose-core-hold_caps.idl declares them: Create_Endpoint and
      --  Standard_Output. The command replies once its caps are made and
      --  checked, and has said how that went on Standard_Output.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Caps_Holder;

   --------------------------
   -- Start_Derived_Holder --
   --------------------------

   function Start_Derived_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_derived");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
      Spare      : Rose.Capabilities.Capability;
      Parent     : Rose.Capabilities.Capability;
      Child      : Rose.Capabilities.Capability;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  A record is the lowest that is free, so Child, which is derived
      --  from Parent, gets a lower number than it: a restore has to put
      --  Parent back first.

      Spare  := Derive (Derive_Cap, Commands);
      Parent := Derive (Derive_Cap, Commands);
      Rose.System_Calls.Delete_Cap (Spare);
      Child  := Derive (Derive_Cap, Parent);

      if Parent = Rose.Capabilities.Null_Capability
        or else Child = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_derived/
      --  rose-core-hold_derived.idl declares them: Create_Endpoint,
      --  Standard_Output and Rescind_Cap, then its arguments, Parent and
      --  Child.  The command replies once it holds them.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Rescind_Cap");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Parent");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Child");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Standard_Output,
          Rescind_Cap,
          Parent,
          Child));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      --  Hold_derived has its own copies, which name the same records.

      Rose.System_Calls.Delete_Cap (Parent);
      Rose.System_Calls.Delete_Cap (Child);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Derived_Holder;

   ----------------------------
   -- Start_Open_Call_Holder --
   ----------------------------

   function Start_Open_Call_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_open_calls");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Lost_Bank  : Rose.Capabilities.Capability;
      Kept       : Rose.Capabilities.Capability;
      Lost       : Rose.Capabilities.Capability;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Hold_open_lost is transient, so it has a bank of its own, as
      --  hold_transient does, whose sub-bank for the process the restore
      --  destroys (#524).

      Kept := Launch_Open_Hold_Server
        (Find_Cap, Create_Endpoint, "hold_open_server",
         Rose.Capabilities.Null_Capability);
      Lost_Bank := Init.Grants.Bank (Probe_Page_Limit, Probe_Region_Limit);
      if Kept = Rose.Capabilities.Null_Capability
        or else Lost_Bank = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Lost := Launch_Open_Hold_Server
        (Find_Cap, Create_Endpoint, "hold_open_lost", Lost_Bank);
      if Lost = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps and its arguments, as src/utilities/
      --  hold_open_calls/rose-core-hold_open_calls.idl declares them:
      --  Create_Endpoint, Standard_Output, Kept and Lost. The command
      --  replies once both of its calls are open.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Cap (Params, "Kept", Kept);
      Rose.Launch_Calls.Send_Cap (Params, "Lost", Lost);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Open_Call_Holder;

   --------------------------
   -- Start_Package_Holder --
   --------------------------

   function Start_Package_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Archives        : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_packages");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Packages = Rose.Capabilities.Null_Capability
        or else Archives = Rose.Capabilities.Null_Capability
        or else Library = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_packages/
      --  rose-core-hold_packages.idl declares them: Create_Endpoint and
      --  Standard_Output, then its arguments, Layer, Archives and
      --  Library. The command replies once it holds them.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Layer");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Archives");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Library");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint, Standard_Output, Packages, Archives, Library));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Package_Holder;

   -----------------------
   -- Start_Page_Holder --
   -----------------------

   function Start_Page_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_pages");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Bank_Cap   : Rose.Capabilities.Capability;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  The bank is never destroyed: hold_pages runs for as long as the
      --  installation does.

      Bank_Cap :=
        Init.Grants.Bank (Hold_Pages_Page_Limit, Probe_Region_Limit);
      if Bank_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank_Cap);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_pages/
      --  rose-core-hold_pages.idl declares them: Create_Endpoint and
      --  Standard_Output. The command replies once its pages are filled
      --  and checked, and has said how that went on Standard_Output.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Page_Holder;

   -------------------------
   -- Start_Paused_Holder --
   -------------------------

   function Start_Paused_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_paused");
      Probe_Cap  : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "process_probe");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Probe_Cap = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_paused/
      --  rose-core-hold_paused.idl declares them: Create_Endpoint,
      --  Standard_Output, and its argument Probe_Launch. The command
      --  replies once it has taken its probe's pausable call.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Probe_Launch");
      Rose.System_Calls.Send_Caps
        (Params, (Create_Endpoint, Standard_Output, Probe_Cap));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Paused_Holder;

   -------------------------
   -- Start_Random_Holder --
   -------------------------

   function Start_Random_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_random");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Random = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_random/
      --  rose-core-hold_random.idl declares them: Create_Endpoint,
      --  Standard_Output, Create_Signal and Random_Service. The command
      --  replies once it has asked the driver to say when it is seeded.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Entropy.Random_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Standard_Output,
          Create_Signal,
          Random));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Random_Holder;

   ----------------------------
   -- Start_Suspended_Holder --
   ----------------------------

   function Start_Suspended_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_suspended");
      Probe_Cap  : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "process_probe");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Probe_Cap = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_suspended/
      --  rose-core-hold_suspended.idl declares them: Create_Endpoint,
      --  Standard_Output, and its argument Probe_Launch. The command
      --  replies once its probe is suspended.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Probe_Launch");
      Rose.System_Calls.Send_Caps
        (Params, (Create_Endpoint, Standard_Output, Probe_Cap));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Suspended_Holder;

   -----------------------
   -- Start_Task_Holder --
   -----------------------

   function Start_Task_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_tasks");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Timer = Rose.Capabilities.Null_Capability
        or else Clock = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_tasks/
      --  rose-core-hold_tasks.idl declares them: Create_Endpoint,
      --  Create_Signal, Standard_Output, Timer_Service and Clock_Service.
      --  The command replies once its tasks are created.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Create_Signal,
          Standard_Output,
          Timer,
          Clock));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Task_Holder;

   -------------------------
   -- Start_Thread_Holder --
   -------------------------

   function Start_Thread_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_threads");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Held       : Rose.Capabilities.Capability;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Timer = Rose.Capabilities.Null_Capability
        or else Clock = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Held := Launch_Open_Hold_Server
        (Find_Cap, Create_Endpoint, "hold_open_server",
         Rose.Capabilities.Null_Capability);
      if Held = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps and its argument, as src/utilities/hold_threads/
      --  rose-core-hold_threads.idl declares them: Create_Endpoint,
      --  Create_Signal, Standard_Output, Timer_Service, Clock_Service and
      --  Held. The command replies once its threads are created.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Held");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Create_Signal,
          Standard_Output,
          Timer,
          Clock,
          Held));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Thread_Holder;

   ------------------------
   -- Start_Timer_Holder --
   ------------------------

   function Start_Timer_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Signal   : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_timer");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Timer = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_timer/
      --  rose-core-hold_timer.idl declares them: Create_Endpoint,
      --  Standard_Output, Create_Signal and Timer_Service. The command
      --  replies once it has set its timer.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Standard_Output,
          Create_Signal,
          Timer));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Timer_Holder;

   ----------------------------
   -- Start_Transient_Holder --
   ----------------------------

   function Start_Transient_Holder
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "hold_transient");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Bank_Cap   : Rose.Capabilities.Capability;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  The bank is never destroyed by init: the process's own bank, a
      --  sub-bank of this one, is transient, and the restore destroys
      --  it (#524).

      Bank_Cap := Init.Grants.Bank (Probe_Page_Limit, Probe_Region_Limit);
      if Bank_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank_Cap);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps, as src/utilities/hold_transient/
      --  rose-core-hold_transient.idl declares them: Create_Endpoint and
      --  Standard_Output. The command replies once its marker is
      --  written.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Streams.Standard_Output", Standard_Output);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Params.Data (0) = Completed;
   end Start_Transient_Holder;

   ---------------------
   -- Statistics_Test --
   ---------------------

   function Statistics_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Statistics      : Rose.Capabilities.Capability;
      Checkpointer    : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      use type Rose.Words.Word_64;
      package Client renames
        Rose.Interfaces.Processes.System_Statistics.Client;

      Passed : Boolean := True;
      Stats  : Client.System_Statistics_Client;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "statistics", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      Check ("observe is running",
             Statistics /= Rose.Capabilities.Null_Capability);

      if not Passed then
         return False;
      end if;

      Client.Open (Stats, Statistics);

      declare
         Ticks, Idle_Ticks   : Rose.Words.Word_64;
         Ticks_2, Idle_2     : Rose.Words.Word_64;
         Count, Ready, Limit : Rose.Words.Word;
      begin
         Client.Get_Times (Stats, Ticks, Idle_Ticks);
         Client.Get_Processes (Stats, Count, Ready, Limit);
         Client.Get_Times (Stats, Ticks_2, Idle_2);

         Check ("the clock has ticked", Ticks > 0);
         Check ("idle has no more ticks than the clock",
                Idle_Ticks <= Ticks);
         Check ("the times only go up",
                Ticks_2 >= Ticks and then Idle_2 >= Idle_Ticks);
         Check ("there are processes", Count > 2);
         Check ("no more are ready than there are", Ready <= Count);
         Check ("observe is running, so one is ready", Ready > 0);
         Check ("no more processes than the limit", Count <= Limit);
      end;

      declare
         Total, Free, Dirty : Rose.Words.Word_64;
      begin
         Client.Get_Memory (Stats, Total, Free, Dirty);
         Check ("physical memory has pages", Total > 0);
         Check ("some physical pages are in use", Free < Total);
         Check ("dirty pages are no more than all", Dirty <= Total);
      end;

      declare
         Pages, Regions, Reads, Writes : Rose.Words.Word_64;
      begin
         Client.Get_Storage (Stats, Pages, Regions);
         Client.Get_Storage_Transfers (Stats, Reads, Writes);
         Check ("the root bank has pages", Pages > 0);
         Check ("the root bank has regions", Regions > 0);
         Check ("the store has read or written", Reads + Writes > 0);
      end;

      --  A checkpoint writes every dirty page, so the pages written grow
      --  by at least those dirty before it: the log server's writes are
      --  counted (#1930).

      declare
         Total, Free, Dirty     : Rose.Words.Word_64;
         Reads, Before, After   : Rose.Words.Word_64;
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Client.Get_Storage_Transfers (Stats, Reads, Before);
         Client.Get_Memory (Stats, Total, Free, Dirty);
         Rose.System_Calls.Initialize_Send (Params, Checkpointer);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         Check ("a checkpoint is taken",
                not Params.Control.Flags (Rose.Invocation.Error)
                and then Params.Control.Flags (Rose.Invocation.Send_Words)
                and then Params.Data (0) = 1);
         Client.Get_Storage_Transfers (Stats, Reads, After);
         Check ("a checkpoint writes at least the dirty pages",
                After >= Before and then After - Before >= Dirty);
      end;

      return Passed;
   end Statistics_Test;

   ---------------
   -- Swap_Test --
   ---------------

   function Swap_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Derive_Cap      : Rose.Capabilities.Capability;
      Record_Swapper  : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      package Named renames Rose.Interfaces.Common.Named.Client;
      package Init_Caps renames Rose.Init_Capabilities;

      Receiving : constant Rose.Words.Word := 1;
      --  Process_State's word for a process that waits to receive.

      Calling   : constant Rose.Words.Word := 2;
      --  Process_State's word for a process in a call of its own.

      Launch_Cap : constant Rose.Capabilities.Capability :=
                     Init.Calls.Find_In_Map (Find_Cap, "swap_probe");
      Bank_Cap   : constant Rose.Capabilities.Capability :=
                     Init.Grants.Bank (Probe_Page_Limit, Probe_Region_Limit);
      Bank       : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Swapper    : Rose.Interfaces.Processes.Record_Swapper.Client
        .Record_Swapper_Client;

      Passed     : Boolean := True;
      Probe_1    : Rose.Capabilities.Capability;
      Probe_2    : Rose.Capabilities.Capability;
      Probe_3    : Rose.Capabilities.Capability;
      Client_1   : Named.Named_Client;
      Client_2   : Named.Named_Client;
      Client_3   : Named.Named_Client;
      Derived    : Named.Named_Client;
      Ok         : Boolean;
      State      : Rose.Words.Word := 0;

      function Answers
        (Client   : Named.Named_Client;
         Expected : String)
         return Boolean;
      --  Client's Name is Expected.

      function Both_Receiving return Boolean;
      --  Probes 1 and 2 both wait to receive.

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Refused (Client : Named.Named_Client) return Boolean;
      --  A call to Client's Name fails.

      -------------
      -- Answers --
      -------------

      function Answers
        (Client   : Named.Named_Client;
         Expected : String)
         return Boolean
      is
         Text : String (1 .. 16);
         Last : Natural;
      begin
         Named.Name (Client, Text, Last);
         return not Named.Has_Error
           and then Last in Text'Range
           and then Text (1 .. Last) = Expected;
      end Answers;

      --------------------
      -- Both_Receiving --
      --------------------

      function Both_Receiving return Boolean is
         Ok_1, Ok_2       : Boolean;
         State_1, State_2 : Rose.Words.Word;
      begin
         Kernel_Call (Init_Caps.Process_State_Cap, Probe_1,
                      Rose.Capabilities.Null_Capability, Ok_1, State_1);
         Kernel_Call (Init_Caps.Process_State_Cap, Probe_2,
                      Rose.Capabilities.Null_Capability, Ok_2, State_2);
         return Ok_1 and then State_1 = Receiving
           and then Ok_2 and then State_2 = Receiving;
      end Both_Receiving;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "swap", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      -------------
      -- Refused --
      -------------

      function Refused (Client : Named.Named_Client) return Boolean is
         Text : String (1 .. 16);
         Last : Natural;
      begin
         Named.Name (Client, Text, Last);
         return Named.Has_Error;
      end Refused;

   begin
      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Bank_Cap = Rose.Capabilities.Null_Capability
        or else Record_Swapper = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Storage.Bank.Client.Open (Bank, Bank_Cap);
      Rose.Interfaces.Processes.Record_Swapper.Client.Open
        (Swapper, Record_Swapper);

      Probe_1 := Launch_Probe (Launch_Cap, Bank_Cap, Create_Endpoint, 1,
                               Rose.Capabilities.Null_Capability);
      Probe_2 := Launch_Probe (Launch_Cap, Bank_Cap, Create_Endpoint, 2,
                               Rose.Capabilities.Null_Capability);

      if Probe_1 = Rose.Capabilities.Null_Capability
        or else Probe_2 = Rose.Capabilities.Null_Capability
      then
         Check ("launch probes 1 and 2", False);
         Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
         return False;
      end if;

      Named.Open (Client_1, Probe_1);
      Named.Open (Client_2, Probe_2);
      Check ("probes 1 and 2 answer their numbers",
             Answers (Client_1, "1") and then Answers (Client_2, "2"));

      Named.Open_Cap_Set
        (Derived, Derive (Derive_Cap, Named.Get_Name_Cap (Client_1)));

      --  Hold every call to probe 1, and launch probe 3, which calls it
      --  once its launch call has returned. Wait until that call waits.

      Kernel_Call (Init_Caps.Hold_Calls_Cap, Probe_1,
                   Rose.Capabilities.Null_Capability, Ok, State);
      Check ("hold the calls to probe 1", Ok);

      Probe_3 := Launch_Probe (Launch_Cap, Bank_Cap, Create_Endpoint, 3,
                               Probe_1);
      Check ("launch probe 3",
             Probe_3 /= Rose.Capabilities.Null_Capability);

      if Probe_3 /= Rose.Capabilities.Null_Capability then
         for Attempt in 1 .. 100 loop
            Kernel_Call (Init_Caps.Process_State_Cap, Probe_3,
                         Rose.Capabilities.Null_Capability, Ok, State);
            exit when not Ok or else State = Calling;
            Init.Boot_Steps.Wait (10);
         end loop;
         Check ("probe 3's call to probe 1 waits",
                Ok and then State = Calling);
      end if;

      --  The kernel refuses the swap while a probe waits for mem to
      --  answer a fault, since mem knows the probes by their object ids,
      --  which the swap exchanges (#2116). So the swap waits until both
      --  are back in their receives, as a replacement waits for its old
      --  version to be between calls (ADR 0032, section 4), and is tried
      --  again if a probe faults before it is made, for up to five
      --  seconds, which a fault on a loaded host can take.

      Ok := False;
      for Attempt in 1 .. 500 loop
         if Both_Receiving then
            Kernel_Call (Init_Caps.Swap_Processes_Cap, Probe_1, Probe_2,
                         Ok, State);
            exit when Ok;
         end if;
         Init.Boot_Steps.Wait (10);
      end loop;
      Check ("swap probes 1 and 2 once both wait to receive", Ok);

      --  A refused swap changed nothing, and the calls to probe 1 are
      --  still held, so the probes can't be checked; ending the bank
      --  ends them.

      if not Ok then
         Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
         return False;
      end if;

      --  Mem's records of the probes follow their object ids, as a
      --  replacement's Commit has them follow, so that a fault of probe
      --  2's is served from its own record, not probe 1's (#2116).

      Ok := Rose.Interfaces.Processes.Record_Swapper.Client.Swap_Records
        (Swapper, Probe_1, Probe_2);
      Check ("mem swaps its records of probes 1 and 2", Ok);

      if not Ok then
         Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
         return False;
      end if;

      --  Probe_1 now names probe 2's process, which has the calls held.

      Kernel_Call (Init_Caps.Release_Calls_Cap, Probe_1,
                   Rose.Capabilities.Null_Capability, Ok, State);
      Check ("release the calls", Ok);

      --  Probe 3's call is the first that probe 2 takes. If it is never
      --  answered, probe 2 would not answer init's calls either, and the
      --  test would wait for ever, so after five seconds it fails
      --  instead, and ending the bank ends the probes (#2116).

      if Probe_3 /= Rose.Capabilities.Null_Capability then
         for Attempt in 1 .. 500 loop
            Kernel_Call (Init_Caps.Process_State_Cap, Probe_3,
                         Rose.Capabilities.Null_Capability, Ok, State);
            exit when not Ok or else State /= Calling;
            Init.Boot_Steps.Wait (10);
         end loop;
         Check ("probe 2 takes probe 3's call",
                Ok and then State /= Calling);

         if not Ok or else State = Calling then
            Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
            return False;
         end if;
      end if;

      Check ("a cap to probe 1 reaches probe 2", Answers (Client_1, "2"));
      Check ("a cap derived from one reaches probe 2",
             Answers (Derived, "2"));

      if Probe_3 /= Rose.Capabilities.Null_Capability then
         Named.Open (Client_3, Probe_3);
         Check ("probe 3's waiting call was answered by probe 2",
                Answers (Client_3, "2"));
      end if;

      Check ("a cap to probe 2 is refused", Refused (Client_2));

      --  Ending the bank ends the three probes, including probe 1's
      --  process, which is retired.

      Rose.Interfaces.Storage.Bank.Client.Destroy (Bank);
      return Passed;
   end Swap_Test;

   ---------------
   -- Test_Bank --
   ---------------

   function Test_Bank return Rose.Capabilities.Capability
   is (Init.Grants.Bank (Test_Page_Limit, Test_Region_Limit));

   ----------------
   -- Trace_Test --
   ----------------

   function Trace_Test
     (Find_Cap        : Rose.Capabilities.Capability;
      Standard_Output : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;

      Traced   : constant Rose.Words.Word :=
                   Rose.Trace_Flags.Calls + Rose.Trace_Flags.Children;
      Init_Oid : constant Rose.Words.Word :=
                   Rose.Words.Word (Rose.Objects.Init_Object_Id);
      No_Oid   : constant Rose.Words.Word := 16#7FFF_FFF0#;
      --  An object id that no process has.

      Passed   : Boolean := True;
      Result   : Rose.Words.Word;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Call
        (Words  : Natural;
         Oid    : Rose.Words.Word;
         Flags  : Rose.Words.Word;
         Result : out Rose.Words.Word)
         return Boolean;
      --  Invoke Process_Trace with the first Words of Oid and Flags; True
      --  if it didn't fail, with the word it replied in Result.

      ----------
      -- Call --
      ----------

      function Call
        (Words  : Natural;
         Oid    : Rose.Words.Word;
         Flags  : Rose.Words.Word;
         Result : out Rose.Words.Word)
         return Boolean
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Result := 0;
         Rose.System_Calls.Initialize_Send
           (Params, Rose.Init_Capabilities.Process_Trace_Cap);
         if Words >= 1 then
            Rose.System_Calls.Send_Word (Params, Oid);
         end if;
         if Words >= 2 then
            Rose.System_Calls.Send_Word (Params, Flags);
         end if;
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         if Params.Control.Flags (Rose.Invocation.Error) then
            return False;
         end if;
         if Params.Control.Flags (Rose.Invocation.Send_Words) then
            Result := Params.Data (0);
         end if;
         return True;
      end Call;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "trace", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

   begin
      Check ("init has no flags",
             Call (1, Init_Oid, 0, Result) and then Result = 0);
      Check ("init takes calls and children",
             Call (2, Init_Oid, Traced, Result) and then Result = 0);
      Check ("init's flags read back",
             Call (1, Init_Oid, 0, Result) and then Result = Traced);
      Check ("echo runs traced", Run_Echo (Find_Cap, Standard_Output));
      Check ("init's flags are cleared",
             Call (2, Init_Oid, 0, Result) and then Result = Traced);
      Check ("init has no flags again",
             Call (1, Init_Oid, 0, Result) and then Result = 0);
      Check ("a bit that isn't a flag is refused",
             not Call (2, Init_Oid, Rose.Trace_Flags.All_Flags + 1, Result));
      Check ("no words are refused", not Call (0, 0, 0, Result));
      Check ("a process that doesn't exist is refused",
             not Call (1, No_Oid, 0, Result));
      return Passed;
   end Trace_Test;

   ------------------------
   -- User_Packages_Test --
   ------------------------

   function User_Packages_Test
     (Standard_Output : Rose.Capabilities.Capability;
      User_Layers     : Rose.Capabilities.Capability;
      User            : Rose.Capabilities.Capability;
      Tests           : Rose.Capabilities.Capability)
      return Boolean
   is
      package Layers renames Rose.Interfaces.Packages.Maintenance.Client;
      package Makers renames Rose.Interfaces.Packages.User_Layers.Client;
      package Users renames Rose.Interfaces.Users.User.Client;
      package Banks renames Rose.Interfaces.Storage.Bank.Client;
      package Homes renames
        Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
      package Launches renames Rose.Interfaces.Processes.Launch.Client;
      package Directories renames Rose.Interfaces.Files.Directory.Client;

      use type Rose.Words.Word_64;

      Test_Package : constant String := "Rose.Core.Package_Test";
      Test_Archive : constant String := "rose-core-package-test-1.0.0.zip";
      Test_Command : constant String := "package-echo";
      --  The test package, as scripts/make-test-packages makes it, which
      --  Packages_Test leaves installed for everyone.

      Passed : Boolean := True;
      Maker  : Makers.User_Layers_Client;
      Owner  : Users.User_Client;
      Layer  : Layers.Maintenance_Client;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Bank_Pages return Rose.Words.Word_64;
      --  The pages that the user's packages bank has reserved, or 0 if it
      --  can't be asked.

      function Finds
        (Item : Layers.Maintenance_Client;
         Name : String)
         return Boolean;
      --  Whether Item finds the command Name, and gives its launch cap,
      --  which is then deleted.

      function Has_Packages_Folder return Boolean;
      --  Whether the user's home has packages, as the packages server
      --  makes it for the user's archives.

      function Installs (Name : String) return Boolean;
      --  Whether Layer installs the archive Name, from Tests.

      function Lists_Test_Package
        (Item : Layers.Maintenance_Client)
         return Boolean;
      --  Whether the first package that Item lists is the test package.

      function Lists_None (Item : Layers.Maintenance_Client) return Boolean;
      --  Whether Item lists no package.

      ----------------
      -- Bank_Pages --
      ----------------

      function Bank_Pages return Rose.Words.Word_64 is
         Bank         : Banks.Bank_Client := Users.Packages_Bank (Owner);
         Pages        : Rose.Words.Word_64 := 0;
         Regions      : Rose.Words.Word;
         Page_Limit   : Rose.Words.Word_64;
         Region_Limit : Rose.Words.Word;
      begin
         if Users.Has_Error then
            return 0;
         end if;
         Banks.Get_Usage (Bank, Pages, Regions, Page_Limit, Region_Limit);
         if Banks.Has_Error then
            Pages := 0;
         end if;
         Banks.Close (Bank);
         return Pages;
      end Bank_Pages;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "user packages", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      -----------
      -- Finds --
      -----------

      function Finds
        (Item : Layers.Maintenance_Client;
         Name : String)
         return Boolean
      is
         Launch : constant Launches.Launch_Client :=
           Layers.Find (Item, Name);
      begin
         if Layers.Has_Error then
            return False;
         end if;
         declare
            Cap : constant Rose.Capabilities.Capability :=
              Launches.Get_Interface_Cap (Launch);
         begin
            if Cap = Rose.Capabilities.Null_Capability then
               return False;
            end if;
            Rose.System_Calls.Delete_Cap (Cap);
            return True;
         end;
      end Finds;

      -------------------------
      -- Has_Packages_Folder --
      -------------------------

      function Has_Packages_Folder return Boolean is
         Home : Homes.Kinded_Writable_Directory_Client :=
           Users.Home_Directory (Owner);
         Ok   : Boolean;
      begin
         if Users.Has_Error then
            return False;
         end if;
         Ok := Homes.Find_Entry (Home, "packages") /= 0
           and then not Homes.Has_Error;
         Homes.Close (Home);
         return Ok;
      end Has_Packages_Folder;

      --------------
      -- Installs --
      --------------

      function Installs (Name : String) return Boolean is
         Directory : Directories.Directory_Client;
         Index     : Natural;
         Archive   : Rose.Interfaces.Files.File.Client.File_Client;
         Ok        : Boolean;
      begin
         Directories.Open (Directory, Tests);
         Index := Directories.Find_Entry (Directory, Name);
         if Directories.Has_Error or else Index = 0 then
            return False;
         end if;
         Archive := Directories.Get_Ordinary_File (Directory, Index);
         if Directories.Has_Error then
            return False;
         end if;
         Layers.Install (Layer, Archive);
         Ok := not Layers.Has_Error;
         Rose.Interfaces.Files.File.Client.Close (Archive);

         --  Tests stays init's, so only the caps for the operations go.

         for Cap of Rose.Capabilities.Capability_Array'
           (Directories.Get_Find_Entry_Cap (Directory),
            Directories.Get_Get_Ordinary_File_Cap (Directory))
         loop
            if Cap /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Cap);
            end if;
         end loop;
         return Ok;
      end Installs;

      ----------------
      -- Lists_None --
      ----------------

      function Lists_None (Item : Layers.Maintenance_Client) return Boolean
      is
         Text : String (1 .. 64);
         Last : Natural;
      begin
         Layers.Installed_At (Item, 1, Text, Last);
         return not Layers.Has_Error and then Last = 0;
      end Lists_None;

      ------------------------
      -- Lists_Test_Package --
      ------------------------

      function Lists_Test_Package
        (Item : Layers.Maintenance_Client)
         return Boolean
      is
         Text : String (1 .. 64);
         Last : Natural;
         Size : constant Natural := Test_Package'Length;
      begin
         Layers.Installed_At (Item, 1, Text, Last);
         return not Layers.Has_Error
           and then Last > Size
           and then Text (1 .. Size) = Test_Package
           and then Text (Size + 1) = ' ';
      end Lists_Test_Package;

   begin
      if User_Layers = Rose.Capabilities.Null_Capability
        or else User = Rose.Capabilities.Null_Capability
        or else Tests = Rose.Capabilities.Null_Capability
      then
         Check ("has the users' layers, the user and the test packages",
                False);
         return False;
      end if;

      Makers.Open (Maker, User_Layers);
      Users.Open (Owner, User);

      Layer := Makers.For_User (Maker, Owner);
      if Makers.Has_Error
        or else Layers.Get_Interface_Cap (Layer)
          = Rose.Capabilities.Null_Capability
      then
         Check ("gives the user's layer", False);
         return False;
      end if;
      Check ("gives the user's layer", True);

      Check ("finds a base command", Finds (Layer, "echo"));
      Check ("lists none of the user's packages", Lists_None (Layer));

      declare
         Before : constant Rose.Words.Word_64 := Bank_Pages;
      begin
         Check ("refuses an untrusted key",
                not Installs ("package-test-other-key.zip"));
         Check ("installs the system's package, from the same key",
                Installs (Test_Archive));
         Check ("charges it to the user's packages bank",
                Bank_Pages > Before);
      end;

      Check ("keeps its archive in home/packages", Has_Packages_Folder);
      Check ("lists it", Lists_Test_Package (Layer));
      Check ("refuses the same major again", not Installs (Test_Archive));

      --  The user's layer is the same layer the next time that it is
      --  asked for.

      declare
         Again : Layers.Maintenance_Client := Makers.For_User (Maker, Owner);
      begin
         Check ("gives the same layer again",
                not Makers.Has_Error and then Lists_Test_Package (Again));
         Check ("finds its command", Finds (Again, Test_Command));
         declare
            Library : Directories.Directory_Client :=
              Layers.Library (Again, Test_Package, "1");
         begin
            Check ("gives its library", not Layers.Has_Error);
            if not Layers.Has_Error then
               Directories.Close (Library);
            end if;
         end;
         Layers.Close (Again);
      end;

      Layers.Remove (Layer, Test_Package, "1");
      Check ("removes it", not Layers.Has_Error and then Lists_None (Layer));
      Check ("still finds the system's command", Finds (Layer, Test_Command));

      Layers.Close (Layer);
      return Passed;
   end User_Packages_Test;

   -----------
   -- Works --
   -----------

   function Works
     (Cap : Rose.Capabilities.Capability)
      return Boolean
   is
   begin
      return Init.Calls.Find_In_Map (Cap, "run_self_tests")
        /= Rose.Capabilities.Null_Capability;
   end Works;

   ----------------
   -- Zones_Test --
   ----------------

   function Zones_Test
     (Standard_Output : Rose.Capabilities.Capability;
      Zones           : Rose.Capabilities.Capability;
      Admin           : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Interfaces.Core.Units.Time;
      use type Standard.Interfaces.Integer_32;
      package Zone_Client renames Rose.Interfaces.Time.Zone.Client;
      package Zones_Client renames Rose.Interfaces.Time.Zones.Client;

      Second : constant := 1_000_000_000;

      January_15 : constant Rose.Interfaces.Core.Units.Time :=
        1_768_435_200 * Second;
      July_1     : constant Rose.Interfaces.Core.Units.Time :=
        1_782_864_000 * Second;
      DST_Starts : constant Rose.Interfaces.Core.Units.Time :=
        1_774_746_000 * Second;
      --  2026-01-15 and 2026-07-01 at 00:00 UTC, and 2026-03-29 at 01:00
      --  UTC, when daylight saving starts in the European Union.

      Passed : Boolean := True;
      Root   : Zones_Client.Zones_Client;

      procedure Check (Name : String; Ok : Boolean);
      --  Report the check Name, and fail the test if it did not hold.

      function Is_Open (Zone : Zone_Client.Zone_Client) return Boolean
      is (not Zones_Client.Has_Error
          and then Zone_Client.Get_Interface_Cap (Zone)
                   /= Rose.Capabilities.Null_Capability);
      --  Whether Zone was given, by the call just made.

      function Has_Name
        (Zone     : Zone_Client.Zone_Client;
         Expected : String)
         return Boolean;
      --  Whether Zone's name is Expected.

      function Has_Abbreviation
        (Zone     : Zone_Client.Zone_Client;
         At_Time  : Rose.Interfaces.Core.Units.Time;
         Expected : String)
         return Boolean;
      --  Whether Zone's abbreviation at At_Time is Expected.

      function Refused (Name : String) return Boolean;
      --  Whether Get_Zone fails for Name.

      procedure Release;
      --  Delete the caps that Root got for its operations. Closing Root
      --  would delete Zones too, which init keeps, and gives the
      --  supervisor for petal (#2158).

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         Report_Check (Standard_Output, "zones", Name, Ok);
         Passed := Passed and then Ok;
      end Check;

      ----------------------
      -- Has_Abbreviation --
      ----------------------

      function Has_Abbreviation
        (Zone     : Zone_Client.Zone_Client;
         At_Time  : Rose.Interfaces.Core.Units.Time;
         Expected : String)
         return Boolean
      is
         Text : String (1 .. 16);
         Last : Natural;
      begin
         Zone_Client.Abbreviation (Zone, At_Time, Text, Last);
         return not Zone_Client.Has_Error
           and then Text (1 .. Last) = Expected;
      end Has_Abbreviation;

      --------------
      -- Has_Name --
      --------------

      function Has_Name
        (Zone     : Zone_Client.Zone_Client;
         Expected : String)
         return Boolean
      is
         Text : String (1 .. 64);
         Last : Natural;
      begin
         Zone_Client.Name (Zone, Text, Last);
         return not Zone_Client.Has_Error
           and then Text (1 .. Last) = Expected;
      end Has_Name;

      -------------
      -- Refused --
      -------------

      function Refused (Name : String) return Boolean is
         Zone : Zone_Client.Zone_Client :=
           Zones_Client.Get_Zone (Root, Name);
         Open : constant Boolean := Is_Open (Zone);
      begin
         if Open then
            Zone_Client.Close (Zone);
         end if;
         return not Open;
      end Refused;

      -------------
      -- Release --
      -------------

      procedure Release is
      begin
         Rose.System_Calls.Delete_Cap (Zones_Client.Get_Get_Zone_Cap (Root));
         Rose.System_Calls.Delete_Cap
           (Zones_Client.Get_System_Zone_Cap (Root));
         Rose.System_Calls.Delete_Cap
           (Zones_Client.Get_Zone_Count_Cap (Root));
         Rose.System_Calls.Delete_Cap
           (Zones_Client.Get_Zone_Name_Cap (Root));
      end Release;

      ----------------
      -- Zone_Names --
      ----------------

      procedure Zone_Names;
      --  Check the list of zones (ADR 0079, section 8; #2161): it has
      --  many, in the order of their names' bytes, with Europe/Amsterdam
      --  and not the version file, and nothing past its end.

      procedure Zone_Names is
         Count    : constant Natural := Zones_Client.Zone_Count (Root);
         Previous : String (1 .. 64) := (others => ' ');
         Prev_Last : Natural := 0;
         Text     : String (1 .. 64);
         Last     : Natural;
         Ordered  : Boolean := not Zones_Client.Has_Error;
         Found    : Boolean := False;
         Version  : Boolean := False;
      begin
         Check ("there are many zones", Ordered and then Count > 300);
         if not Passed then
            return;
         end if;

         for Index in 1 .. Count loop
            Zones_Client.Zone_Name (Root, Index, Text, Last);
            if Zones_Client.Has_Error then
               Ordered := False;
               exit;
            end if;
            if Index > 1
              and then Previous (1 .. Prev_Last) >= Text (1 .. Last)
            then
               Ordered := False;
            end if;
            Found := Found or else Text (1 .. Last) = "Europe/Amsterdam";
            Version := Version or else Text (1 .. Last) = "version";
            Previous (1 .. Last) := Text (1 .. Last);
            Prev_Last := Last;
         end loop;

         Check ("the zones are listed in order", Ordered);
         Check ("Europe/Amsterdam is listed", Found);
         Check ("the version file isn't listed", not Version);
         Zones_Client.Zone_Name (Root, Count + 1, Text, Last);
         Check ("there is no zone past the last",
                Zones_Client.Has_Error);
      end Zone_Names;

   begin
      Check ("zones is running",
             Zones /= Rose.Capabilities.Null_Capability);
      if not Passed then
         return False;
      end if;

      Zones_Client.Open (Root, Zones);

      declare
         Zone : Zone_Client.Zone_Client :=
           Zones_Client.Get_Zone (Root, "Europe/Amsterdam");
      begin
         Check ("Europe/Amsterdam is a zone", Is_Open (Zone));
         if not Passed then
            Release;
            return False;
         end if;

         Check ("its name", Has_Name (Zone, "Europe/Amsterdam"));
         Check ("an hour ahead in winter",
                Zone_Client.Utc_Offset (Zone, January_15) = 3600);
         Check ("CET in winter", Has_Abbreviation (Zone, January_15, "CET"));
         Check ("two hours ahead in summer",
                Zone_Client.Utc_Offset (Zone, July_1) = 7200);
         Check ("CEST in summer", Has_Abbreviation (Zone, July_1, "CEST"));
         Check ("the offset changes when daylight saving starts",
                Zone_Client.Offset_Until (Zone, January_15) = DST_Starts);
         Zone_Client.Close (Zone);
      end;

      Check ("an unknown name is refused", Refused ("Europe/Atlantis"));
      Check ("names match exactly", Refused ("europe/amsterdam"));
      Check ("a directory isn't a zone", Refused ("Europe"));
      Check ("the version file isn't a zone", Refused ("version"));

      declare
         Zone : Zone_Client.Zone_Client := Zones_Client.System_Zone (Root);
      begin
         Check ("the system has a zone", Is_Open (Zone));
         if Is_Open (Zone) then
            Check ("it is UTC, with no setting", Has_Name (Zone, "UTC"));
            Check ("UTC has no offset",
                   Zone_Client.Utc_Offset (Zone, July_1) = 0);
            Check ("UTC never changes",
                   Zone_Client.Offset_Until (Zone, July_1)
                   = Rose.Interfaces.Core.Units.Time'Last);
            Zone_Client.Close (Zone);
         end if;
      end;

      Zone_Names;

      --  The system's zone is set through Admin. UTC is set, so that
      --  the install's zone, which the person installing names after the
      --  self tests, is the one that the system has.

      Check ("zones has its admin interface",
             Admin /= Rose.Capabilities.Null_Capability);
      if Admin /= Rose.Capabilities.Null_Capability then
         declare
            package Admin_Client renames
              Rose.Interfaces.Time.Zones_Admin.Client;
            Setter : Admin_Client.Zones_Admin_Client;
         begin
            Admin_Client.Open (Setter, Admin);
            Admin_Client.Set_System_Zone (Setter, "Europe/Atlantis");
            Check ("a name that isn't a zone can't be set",
                   Admin_Client.Has_Error);
            Admin_Client.Set_System_Zone (Setter, "UTC");
            Check ("the system's zone can be set", not Admin_Client.Has_Error);
            Rose.System_Calls.Delete_Cap
              (Admin_Client.Get_Set_System_Zone_Cap (Setter));
         end;

         declare
            Zone : Zone_Client.Zone_Client :=
              Zones_Client.System_Zone (Root);
         begin
            Check ("the system's zone is the one set",
                   Is_Open (Zone) and then Has_Name (Zone, "UTC"));
            if Is_Open (Zone) then
               Zone_Client.Close (Zone);
            end if;
         end;
      end if;

      Release;
      return Passed;
   end Zones_Test;

end Init.Self_Tests;
