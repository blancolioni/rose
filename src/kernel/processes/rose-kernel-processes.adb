with System.Address_To_Access_Conversions;
with System.Storage_Elements;

with Rose.Boot.Console;
with Rose.Interfaces.Processes.Memory;
with Rose.Interfaces.Processes.Process;
with Rose.Interfaces.Processes.Signalled;

with Rose.Arch.Interrupts;
with Rose.Checkpoints;
with Rose.Kernel.Cap_Tables;
with Rose.Kernel.Capabilities.Processes;
with Rose.Kernel.Checkpoint_Copies;
with Rose.Kernel.Clock;
with Rose.Kernel.Derivations;
with Rose.Kernel.Page_Table;
with Rose.Kernel.Processes.Checkpoint_Waits;
with Rose.Kernel.Processes.Debug;
with Rose.Kernel.Processes.Queue;
with Rose.Kernel.Processes;

with Rose.Kernel.Heap;

with Rose.Kernel.Panic;
with Rose.Invocation.Trace;
with Rose.Trace_Flags;

with Rose.Arch;

package body Rose.Kernel.Processes is

   use type Rose.Words.Word_16;
   use type Rose.Words.Word_64;

   FPU_Buffer : Rose.Kernel.Arch.FPU_State
     with Alignment => 16;
   --  FXSAVE and FXRSTOR need an area aligned to 16, which a process
   --  table entry is not, so the state passes through here.

   Swap_Member_Sets : Rose.Checkpoints.Member_Set_Array;
   --  Where Swap_Processes builds the new process's member sets, which at
   --  2 KiB are kept off the kernel stack.

   Log_Shared_Buffers : constant Boolean := False;
   Log_State_Changes  : constant Boolean := False;

   Active_Checkpoint : Boolean := False;
   Checkpoint_Number : Rose.Words.Word := 0;
   --  The checkpoints entered since boot (Running_Checkpoint).

   function Checkpoint_Write
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean;
   --  While the memory server writes a checkpoint, make Virtual_Page of
   --  persistent process Pid writable, if the checkpoint made it
   --  read-only or it is Write_Tracked, so that a write to it goes ahead
   --  without waiting for the checkpoint to end (ADR 0030). A page of
   --  the checkpoint that hasn't been saved is copied first, and the page
   --  is recorded as written. False if the page isn't such a page, or if
   --  there is no room for its copy or its record: the writer then waits
   --  until End_Page_Copies.

   Checkpoint_Held : Process_Id := Null_Process_Id;
   --  The process whose calls Hold_Calls_For_Checkpoint holds until the
   --  checkpoint ends (#1061).

   Memory_Held : Boolean := False;
   --  Mem's calls are held for a checkpoint (Hold_Memory, #1174).

   Memory_Waiter : Process_Id := Null_Process_Id;
   --  The process that waits for mem to receive before it starts a
   --  checkpoint (Wait_For_Memory).
   --
   --  Each process's part in a handover (Hold_Calls, Swap_Processes) is
   --  its Handover_Of record. It is kept out of the process entry, as its
   --  Checked_Of record is: a checkpoint never starts while a handover is
   --  in progress.

   procedure Release_Entry (Pid : Process_Id);

   procedure Leave_Waiting_Lists (Pid : Process_Id);
   --  Take Pid off the list of the process it waits to send to, if it is
   --  on one, and delete the reply cap that its call made there: the
   --  receiver never took the call.

   procedure Leave_Waiting_Lists
     (Pid   : Process_Id;
      Found : out Boolean);
   --  The same, and Found is True if Pid was on a list.

   procedure Interrupt_Process (Pid : Process_Id);
   --  Pid handles Interrupt, which has just been sent to it: cancel the
   --  call it is blocked in, end its receive, or keep the interrupt for
   --  its next blocking invocation (Send_Signal, #1076).

   procedure Restore_Slot
     (Pid  : Process_Id;
      Page : Virtual_Page_Address);
   --  Map Pid's shared slot at Page to Pid's own invocation page again,
   --  or unmap it if Pid has none, as a boot module hasn't. A late write
   --  into the slot then can't fault or reach a caller's memory (#1114).

   procedure Hold_Invocation_Buffer
     (Server : Process_Id;
      Caller : Process_Id;
      Number : Rose.Objects.Call_Number);
   --  Caller's call number Number, which Server has received, has been
   --  cancelled: restore the slots of Server that map Caller's buffer,
   --  and hold them until Server drops the call's reply cap (#1076).

   procedure Release_Held_Slots
     (Server : Process_Id;
      Reply  : Rose.Capabilities.Layout.Capability_Layout);
   --  Server is deleting its reply cap Reply: free the slots that were
   --  held for that call (#1076).

   procedure Abandon_Call (Pid : Process_Id);
   --  Pid is ending: hold the slots of any server that maps the buffer of
   --  its call, so that the server's late write lands in its own page,
   --  not in frames that mem frees (#1076). Its open calls' slots are
   --  held too (#1068).

   function Sending_Slot (Pid : Process_Id) return Open_Call_Index
   with Pre => Entry_Of (Pid).Flags (Sending_Open_Call);
   --  The slot of the open call that Pid is sending.

   procedure Open_Call_Sent (Pid : Process_Id)
   with Pre => Entry_Of (Pid).Flags (Sending_Open_Call);
   --  The receiver has Pid's open call: it is Open, and Pid goes on, with
   --  the call number in its invocation's Identifier.

   function Open_Caller
     (Pid    : Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Process_Id;
   --  The caller whose open call the reply cap Layout, held by Pid,
   --  answers, or null if it answers none.

   function Is_Receiving_Any (Pid : Process_Id) return Boolean;
   --  Whether Pid is blocked in a receive on every endpoint.

   function Paused_Slot (Pid : Process_Id) return Open_Call_Index
   with Pre => Has_Paused_Call (Pid);
   --  The slot of Pid's paused call.

   function Signal_Message
     (Process : Process_Id)
      return Rose.Invocation.Invocation_Record;
   --  The message that tells Process of its pending signals: the bits in
   --  data word 0, and after a restore the reply caps that it deleted
   --  (#1114). The bits, and the reply caps, are taken.

   procedure Withdraw_Paused_Call (Process : Process_Id);
   --  A signal that Process handles came while it was sending its
   --  pausable call. If the call waits on a receiver's list, it is taken
   --  off it, and returns Not_Sent with the signals (#2482).

   procedure Make_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Params          : Rose.Invocation.Invocation_Record;
      Wants_Caps      : Boolean;
      Last_Wanted     : Rose.Invocation.Capability_Index;
      Reply           : out Rose.Invocation.Invocation_Record);
   --  The reply that From_Process_Id sends with Params, as To_Process_Id
   --  is to get it: the caps it sends move to To_Process_Id, at most
   --  those it asked for. If To_Process_Id has no room for them, Reply,
   --  and the server's own record, say Out_Of_Capabilities.

   procedure Count_Page_Fault
     (Pid     : Process_Id;
      Write   : Boolean;
      Execute : Boolean);
   --  Count a fault by Pid, to write, to execute or else to read, in the
   --  process and in the account it is charged to (#2364).

   function Charging_Account
     (Pid : Process_Id)
      return Rose.Kernel.Accounts.Account_Reference;
   --  The account that Pid's calls and faults carry, and that a process it
   --  creates is charged to: the one it serves, if any, or else the one it
   --  is charged to (ADR 0081, sections 2 and 3).

   function Child_Trace (Pid : Process_Id) return Rose.Words.Word_8;
   --  The trace flags that a process created by Pid starts with: Pid's,
   --  if they include Children, or else those that the call Pid serves
   --  passes on, which may be none (ADR 0083, section 1).

   procedure Serve
     (Pid      : Process_Id;
      Account  : Rose.Kernel.Accounts.Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
      Caller   : Process_Id := Null_Process_Id;
      Fault    : Boolean := False);
   --  Pid serves Account's call to Endpoint from Caller, or Caller's page
   --  fault if Fault, or none if Account is No_Account. If Pid is running,
   --  its cycles until now are charged to what it served before.
   --  Pid has a page fault: count it, for the system and for Pid.

   procedure Add_Reference
     (Layout : Rose.Capabilities.Layout.Capability_Layout);
   --  A slot now holds Layout.

   procedure Drop_Reference
     (Layout : Rose.Capabilities.Layout.Capability_Layout);
   --  A slot no longer holds Layout.

   function Is_Valid_Derivation
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Boolean;
   --  The record that Layout was derived from, if any, and the records
   --  above it have not been revoked.

   function Has_Send_Cap
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  Whether the send cap recorded for Pid's endpoint Index is still
   --  there: an endpoint cap in Pid's table for that endpoint, naming Pid.
   --  Delete_Cap clears the record when the cap goes, but a slot that it
   --  names is checked anyway, since what is in it now decides whether
   --  calls are valid (#1638).

   function Send_Layout
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Capabilities.Layout.Capability_Layout;
   --  The send cap of Pid's endpoint Index, which endpoint caps for it are
   --  checked against (Cap_Tables.Same_Count). If it has none
   --  (Has_Send_Cap), the layout that one that was never rescinded would
   --  have, with a count of zero, which is what an empty slot gave before
   --  #1638.

   function Is_Repeated_Single_Use
     (Pid       : Process_Id;
      Params    : Rose.Invocation.Invocation_Record;
      Cap_Index : Rose.Invocation.Capability_Index)
      return Boolean;
   --  The cap that Params sends at Cap_Index is a single-use cap of Pid's
   --  that it sends at an earlier index too.  It arrives once, at the
   --  first (ADR 0032, #864).

   procedure Move_Single_Use_Caps
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record);
   --  Params, from Pid, has been delivered with its caps.  A single-use
   --  cap, such as a reply cap, is moved, not copied, so that it is still
   --  used once: empty each one in Pid's table.  The slot stays held, so
   --  that its number isn't given to another cap that Pid would take for
   --  it; nothing can be sent or invoked through it, and deleting it
   --  frees it (ADR 0032, #864).

   function Waiting_Caller
     (Pid    : Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Process_Id;
   --  The caller that the reply cap Layout, held by Pid, would answer
   --  now: one that is blocked waiting for the reply to the call that
   --  Layout is for. Null_Process_Id if there is none, as for a reply
   --  cap for an earlier call, whose caller has gone on (#1076).

   procedure Wake_Waiting_Processes (Pid : Process_Id);
   --  Wake each process that is waiting on Pid, which is being killed,
   --  as if its call had failed: those blocked sending to it, and those
   --  waiting for its reply, which it holds reply caps for.

   procedure Wake_With_Error
     (Pid   : Process_Id;
      Error : Rose.Invocation.Invocation_Error);
   --  Make the blocked process Pid ready, with its call failing with
   --  Error.
   --  Take the process in entry Pid off the run queue and every wait
   --  list, give its kernel pages back to the heap, and clear the entry
   --  as it was before its first use, keeping its pid and object id.

   procedure Show_Address
     (Addr : Rose.Words.Word);
   pragma Export (C, Show_Address, "debug_show_address");

   Current_Page_Fault_Count  : Natural := 0;
   Page_Fault_Params         : aliased Rose.Invocation.Invocation_Record;

   Heap_Request_Pending : Boolean := False;
   Heap_Refused         : Boolean := False;
   --  mem had nothing for the last request; asking again before a
   --  checkpoint ends would only flood it (#1051).
   Heap_Request_Amount  : Rose.Addresses.Physical_Bytes := 0;

   Page_Tables_Per_Process : constant := 4;
   --  The page tables that a process takes from the heap once mem maps
   --  its pages: one each for its code and data, its stack, the top of
   --  its address space, and its heap. None exists when it is made. In
   --  the self tests, 71 of 80 processes had 3 or 4 (#1546).

   Process_Heap_Reserve : constant := 64 * 1024;
   --  A new process takes heap pages at once, and more as it runs, for
   --  page tables and capabilities. Below this, it is refused, and the
   --  heap is left to the processes there are, rather than panic when
   --  mem can only add a few pages at a time (#1286). The page tables
   --  that the heap keeps, for the processes there are and for this
   --  one, don't count (#1546). A restored process waits for it too
   --  (Heap_For_Process, #1769).

   Owed_Tables : Natural := 0;
   --  The page tables that the heap keeps for the processes there are:
   --  the sum of their Tables_Owed.

   function Unowed_Heap return Rose.Addresses.Physical_Bytes;
   --  The heap less the page tables that it keeps (Owed_Tables).

   Last_Fault_Pid       : Process_Id := Null_Process_Id;
   --  Page faults and requests for heap memory go to mem only while it
   --  waits to receive. If it waits for the reply to a call, they would
   --  be taken as that reply (#270), so they wait for its next receive.

   function Can_Send_To_Memory return Boolean;
   --  True if mem is in a receive, so that a request can go to it now.

   procedure Send_Heap_Request;
   --  Ask mem for Heap_Request_Amount of memory.

   procedure Send_Page_Fault (Pid : Process_Id);
   --  Tell mem about the page fault recorded for Pid.

   procedure Put_Fault
     (Params : in out Rose.Invocation.Invocation_Record;
      Pid    : Process_Id);
   --  Add the words that describe Pid's pending fault to Params, and clear
   --  its Fault_Pending: the process's object id, the page, the frame if
   --  it is mapped or else 0, and the access.

   procedure Send_Exit (Pid : Process_Id);
   --  Tell mem that Pid has exited, as if Pid had called Exit_Process on
   --  its Process interface.

   procedure Put_Lost_Message
     (Pid      : Process_Id;
      Kind     : Message_Kind;
      Endpoint : Rose.Objects.Endpoint_Index);
   --  Report that the message queued for Pid is lost, because a message
   --  of Kind for Endpoint takes its place (#1014).

   Page_Fault_Address : Rose.Addresses.Virtual_Address;
   pragma Import (C, Page_Fault_Address, "page_fault_address");
   --  CR2, saved by the page fault entry (mp.s).

   function Handle_Page_Fault
     (Code : Rose.Words.Word)
      return Rose.Kernel.Interrupts.Interrupt_Handler_Status;

   function Free_Shared_Run
     (Pid   : Process_Id;
      Count : Positive)
      return Shared_Page_Count;
   --  The first of Count shared slots of Pid, next to each other, that
   --  are free, or if there are none, that are free or held for
   --  interrupted calls: 0 if there are neither (#1910).

   procedure Share_Pages
     (From_Process : Rose.Kernel.Processes.Process_Id;
      To_Process   : Rose.Kernel.Processes.Process_Id;
      Address      : Rose.Addresses.Virtual_Page_Address;
      Count        : Positive;
      Start        : Shared_Page_Index;
      Writable     : Boolean;
      Shared       : out Rose.Addresses.Virtual_Page_Address);
   --  Map From_Process's Count pages from Address into To_Process's Count
   --  shared slots from Start, which Free_Shared_Run found, and set Shared
   --  to the first slot's page. A buffer of several pages is then whole
   --  in the server too, and never runs into another caller's slot
   --  (#1649).

   procedure Disable_Write_Pages
     (Process : in out Kernel_Process_Entry);

   procedure End_Write_Pages
     (Process : in out Kernel_Process_Entry;
      Saved   : Boolean);

   package Chunk_Conversions is
     new System.Address_To_Access_Conversions (Process_Chunk);
   package Entry_Conversions is
     new System.Address_To_Access_Conversions (Kernel_Process_Entry);
   --  At library level, so that Add_Entry can keep what it allocates in
   --  Chunks.

   ------------------
   -- Abandon_Call --
   ------------------

   procedure Abandon_Call (Pid : Process_Id) is
   begin

      --  Each open call's slots are held for its own number, before the
      --  rest, which are its one other call's (#1068).

      for Call of Entry_Of (Pid).Open_Calls loop
         if Call.State = Open then
            for Server in 1 .. Last_Pid loop
               if Server /= Pid
                 and then Entry_Of (Server).State not in Available | Killed
               then
                  Hold_Invocation_Buffer (Server, Pid, Call.Number);
               end if;
            end loop;
         end if;
      end loop;

      --  Their replies go nowhere now: a late one is dropped, as for a
      --  call that the process waited on.

      for Call of Entry_Of (Pid).Open_Calls loop
         if Call.State = Open then
            Call.State := Free;
         end if;
      end loop;

      --  A caller has one call at a time besides its open calls, so every
      --  other slot that names it is this call's.

      for Server in 1 .. Last_Pid loop
         if Server /= Pid
           and then Entry_Of (Server).State not in Available | Killed
         then
            Hold_Invocation_Buffer
              (Server, Pid, Entry_Of (Pid).Call_Number);
         end if;
      end loop;
   end Abandon_Call;

   ---------------
   -- Add_Entry --
   ---------------

   function Add_Entry return Boolean is
      Align       : constant := 8;
      Chunk_Bytes : constant Rose.Addresses.Virtual_Bytes :=
                      Process_Chunk'Size / 8;
      Entry_Bytes : constant Rose.Addresses.Virtual_Bytes :=
                      Kernel_Process_Entry'Size / 8;
      Pid         : constant Process_Id := Last_Pid + 1;
      Index       : constant Chunk_Index :=
                      Chunk_Index ((Pid - 1) / Chunk_Entries);
      New_Chunk   : constant Boolean := Chunks (Index) = null;
      Needed      : constant Rose.Addresses.Virtual_Bytes :=
                      Entry_Bytes + Align
                      + (if New_Chunk then Chunk_Bytes + Align else 0);
   begin
      if Last_Pid >= Rose.Kernel.Limits.Max_Processes then
         return False;
      end if;

      if Rose.Kernel.Heap.Contiguous_Heap < Needed then
         Rose.Boot.Console.Put_Line
           ("kernel: too little heap for a process entry");
         Expand_Heap (128 * 1024);
         return False;
      end if;

      --  Allocate zeroes what it gives: an empty chunk, and an entry
      --  whose other fields Create_Process_Table_Entry sets.

      if New_Chunk then
         Chunks (Index) :=
           Process_Chunk_Access
             (Chunk_Conversions.To_Pointer
                (System'To_Address
                   (Rose.Kernel.Heap.Allocate
                      (Count => Chunk_Bytes, Align => Align))));
      end if;

      declare
         P : constant Kernel_Process_Access :=
               Kernel_Process_Access
                 (Entry_Conversions.To_Pointer
                    (System'To_Address
                       (Rose.Kernel.Heap.Allocate
                          (Count => Entry_Bytes, Align => Align))));
      begin
         P.Pid := Pid;
         P.Oid := Rose.Objects.Null_Object_Id;
         P.State := Available;
         P.Name := (others => ' ');
         P.Shared_Pages := (others => (Page => 0, Pid => 0, others => <>));
         Chunks (Index).Entries ((Pid - 1) mod Chunk_Entries) := P;
      end;

      Last_Pid := Pid;
      return True;
   end Add_Entry;

   -------------------
   -- Add_Reference --
   -------------------

   procedure Add_Reference
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
   is
      use Rose.Kernel.Derivations;
      use type Rose.Objects.Derivation_Id;
      Id : constant Record_Id := Layout.Header.Derivation;
   begin
      if Id /= 0
        and then Is_Used (Derivation_Records, Id)
        and then Slots (Derivation_Records, Id) < Max_Slots
      then
         Add_Slot (Derivation_Records, Id);
      end if;
   end Add_Reference;

   ----------------------
   -- Assign_Object_Id --
   ----------------------

   procedure Assign_Object_Id (Pid : Process_Id) is
      use type Rose.Objects.Object_Id;
   begin
      Entry_Of (Pid).Oid := Next_Object_Id;
      Next_Object_Id := Next_Object_Id + 1;
   end Assign_Object_Id;

   ------------------
   -- Buffer_Pages --
   ------------------

   function Buffer_Pages
     (Params : Rose.Invocation.Invocation_Record)
      return Natural
   is
      use Rose.Words;
      Length : constant Word_64 := Word_64 (Params.Buffer_Length);
      Offset : constant Word_64 :=
                 Word_64 (To_Virtual_Address (Params.Buffer_Address)
                          mod Virtual_Page_Bytes);
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
        or else Length = 0
      then
         return 0;
      end if;

      --  In 64 bits, so that no length wraps: a length of up to 4 GiB
      --  gives about a million pages.

      return Natural ((Offset + Length - 1) / Virtual_Page_Bytes) + 1;
   end Buffer_Pages;

   ---------------------
   -- Can_Lend_Buffer --
   ---------------------

   function Can_Lend_Buffer
     (Sender   : Process_Id;
      Receiver : Process_Id;
      Params   : Rose.Invocation.Invocation_Record;
      Waited   : Boolean := False)
      return Boolean
   is
      Count : constant Natural := Buffer_Pages (Params);
   begin
      if Count = 0
        or else not Entry_Of (Receiver).Current_Params.Control.Flags
                      (Rose.Invocation.Send_Buffer)
        or else Free_Shared_Run (Receiver, Count) /= 0
      then
         return True;
      end if;

      Debug.Put (Sender);
      Rose.Boot.Console.Put (" -> ");
      Debug.Put (Receiver);
      Rose.Boot.Console.Put (": call fails: no run of ");
      Rose.Boot.Console.Put (Count);
      Rose.Boot.Console.Put (" free shared slots");
      if Waited then
         Rose.Boot.Console.Put (" (it waited)");
      end if;
      Rose.Boot.Console.New_Line;
      return False;
   end Can_Lend_Buffer;

   ------------------
   -- Can_Map_Page --
   ------------------

   function Can_Map_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      Map_Heap_Reserve : constant := 32 * 1024;
      --  The heap that a page table for mem's mapping may not take. It
      --  is kept for what the kernel allocates without a check: the
      --  pages of a process that New_Process allowed, and the page
      --  tables of shared buffers and windows. New_Process keeps more,
      --  so that a launch is refused before a mapping is (#1540).

      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if not Rose.Kernel.Page_Table.Needs_Page_Table
        (Physical_Address_To_Page (P.Directory_Page),
         Virtual_Page)
      then
         return True;
      end if;

      --  Map_Page takes the table from those that are owed.

      if P.Tables_Owed > 0
        and then Rose.Kernel.Heap.Available_Heap >= Physical_Page_Bytes
      then
         return True;
      end if;

      --  A table beyond those owed may take heap that is kept for other
      --  processes' tables. Launches are refused while the heap less
      --  those is low (New_Process), so mappings are refused after
      --  launches, as they should be. Measured against that, a process
      --  with many tables was refused after a restore, when every
      --  restored process is owed its tables again (#1546).

      if Rose.Kernel.Heap.Available_Heap
        >= Map_Heap_Reserve + Physical_Page_Bytes
      then
         return True;
      end if;

      Expand_Heap (128 * 1024);
      return False;
   end Can_Map_Page;

   ------------------------
   -- Can_Send_To_Memory --
   ------------------------

   function Can_Send_To_Memory return Boolean is
   begin
      --  Blocked alone isn't enough: mem may be waiting for a busy
      --  receiver, or be in its own invocation of a kernel cap, and a
      --  request sent then would be lost under that invocation (#1232).
      --  A request that can't go now waits for mem's next receive.

      return Current_Activity (Mem_Process) = Receiving;
   end Can_Send_To_Memory;

   ----------------------
   -- Cancel_Open_Call --
   ----------------------

   procedure Cancel_Open_Call (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.Flags (Sending_Open_Call) then
         P.Open_Calls (Sending_Slot (Pid)).State := Free;
         P.Open_Calls (Sending_Slot (Pid)).Paused := False;
         P.Flags (Sending_Open_Call) := False;
      end if;
   end Cancel_Open_Call;

   ----------------
   -- Cap_Layout --
   ----------------

   function Cap_Layout
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Layout.Capability_Layout
   is
   begin
      return Cap_Tables.Layout (Entry_Of (Pid).Caps, Cap);
   end Cap_Layout;

   --------------
   -- Cap_Type --
   --------------

   function Cap_Type
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Layout.Capability_Type
   is
   begin
      if Is_Valid_Process_Id (Pid)
        and then Has_Cap (Pid, Cap)
      then
         return Cap_Layout (Pid, Cap).Header.Cap_Type;
      else
         return Rose.Capabilities.Layout.Null_Cap;
      end if;
   end Cap_Type;

   --------------------
   -- Charge_Account --
   --------------------

   procedure Charge_Account
     (Pid     : Process_Id;
      Account : Rose.Kernel.Accounts.Account_Reference)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if not P.Charging then
         P.Charged_Before := P.Account;
         P.Charging := True;
      end if;
      P.Account := Account;
   end Charge_Account;

   -----------------
   -- Charge_Tick --
   -----------------

   procedure Charge_Tick (Pid : Process_Id) is
   begin
      if Has_Entry (Pid) then
         Entry_Of (Pid).CPU_Ticks := Entry_Of (Pid).CPU_Ticks + 1;
      end if;
   end Charge_Tick;

   ----------------------
   -- Charging_Account --
   ----------------------

   function Charging_Account
     (Pid : Process_Id)
      return Rose.Kernel.Accounts.Account_Reference
   is
      use type Rose.Kernel.Accounts.Account_Reference;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return (if P.Serving_Account /= Rose.Kernel.Accounts.No_Account
              then P.Serving_Account
              else P.Account);
   end Charging_Account;

   ------------------------
   -- Check_Buffer_Pages --
   ------------------------

   procedure Check_Buffer_Pages
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record;
      Mapped : out Boolean)
   is
      First    : constant Virtual_Address :=
                   To_Virtual_Address (Params.Buffer_Address);
      Length   : constant Virtual_Address :=
                   Virtual_Address (Params.Buffer_Length);
      Writable : constant Boolean :=
                   Params.Control.Flags (Rose.Invocation.Writable_Buffer);
   begin
      Mapped := True;

      if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
        or else Length = 0
      then
         return;
      end if;

      for Page in Rose.Addresses.Virtual_Address_To_Page (First)
        .. Rose.Addresses.Virtual_Address_To_Page (First + Length - 1)
      loop
         if not Is_User_Page (Pid, Page) then
            Fault_Call (Pid, Page, Is_Mapped => False, Write => Writable);
            Mapped := False;
            return;
         elsif Writable and then not Is_Writable_User_Page (Pid, Page) then
            Fault_Call (Pid, Page, Is_Mapped => True, Write => True);
            Mapped := False;
            return;
         end if;
      end loop;
   end Check_Buffer_Pages;

   ---------------------
   -- Check_Interrupt --
   ---------------------

   procedure Check_Interrupt
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Record;
      Refuse : out Boolean)
   is
      use type Rose.Capabilities.Layout.Capability_Type;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Refuse := False;

      if not P.Flags (Interrupt_Pending)
        or else not Params.Control.Flags (Rose.Invocation.Block)
      then
         return;
      end if;

      if Cap.Header.Cap_Type = Rose.Capabilities.Layout.Endpoint_Cap then
         Refuse := True;
      elsif Cap.Header.Cap_Type = Rose.Capabilities.Layout.Receive_Cap then
         Refuse := not Has_Pending_Signals (Pid, Cap.Header.Endpoint);
      else
         return;
      end if;

      P.Flags (Interrupt_Pending) := False;
   end Check_Interrupt;

   ------------------------
   -- Check_Reply_Record --
   ------------------------

   procedure Check_Reply_Record
     (Pid      : Process_Id;
      Writable : out Boolean)
   is
      use type Rose.Words.Word;
      P            : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Record_Bytes : constant Virtual_Address :=
                       Rose.Invocation.Invocation_Record'Size / 8;
      First        : constant Virtual_Address :=
                       Rose.Kernel.Arch.Invocation_Address (P.Stack);

      procedure Hold (Page : Rose.Addresses.Virtual_Page_Address);
      --  Hold the reply for a write fault on Page.

      ----------
      -- Hold --
      ----------

      procedure Hold (Page : Rose.Addresses.Virtual_Page_Address) is
      begin
         Writable := False;

         if Traces (Pid, Rose.Trace_Flags.Page_Faults) then
            Debug.Put (Pid);
            Rose.Boot.Console.Put (": reply held for page ");
            Rose.Boot.Console.Put (Rose.Words.Word (Page) * 4096);
            Rose.Boot.Console.New_Line;
         end if;

         --  Reply_Fault first, so that Set_Current_State keeps
         --  Invoke_Reply.

         P.Flags (Reply_Fault) := True;
         Set_Current_State (Pid, Interrupted);

         Count_Page_Fault (Pid, Write => True, Execute => False);

         Handle_Page_Fault
           (Pid               => Pid,
            Virtual_Page      => Page,
            Is_Mapped         => Is_User_Page (Pid, Page),
            Read_Attempt      => False,
            Write_Attempt     => True,
            Execution_Attempt => False);
      end Hold;

   begin
      Writable := True;

      --  During a checkpoint, the kernel writes the reply to the process's
      --  own frame, and the checkpoint keeps a copy of the frame as it was
      --  when the call was saved (ADR 0030, section 2).

      for Page in Rose.Addresses.Virtual_Address_To_Page (First)
        .. Rose.Addresses.Virtual_Address_To_Page (First + Record_Bytes - 1)
      loop
         if not Is_Writable_User_Page (Pid, Page)
           and then not Checkpoint_Write (Pid, Page)
         then
            Hold (Page);
            return;
         end if;
      end loop;

      for Index in 0 .. P.Lent_Buffer_Pages - 1 loop
         declare
            Page : constant Rose.Addresses.Virtual_Page_Address :=
                     P.Lent_Buffer_Page
                       + Rose.Addresses.Virtual_Page_Address (Index);
         begin
            if not Is_Writable_User_Page (Pid, Page)
              and then not Checkpoint_Write (Pid, Page)
            then
               Hold (Page);
               return;
            end if;
         end;
      end loop;

      P.Lent_Buffer_Pages := 0;
   end Check_Reply_Record;

   ----------------------
   -- Checkpoint_Write --
   ----------------------

   function Checkpoint_Write
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      use Rose.Kernel.Page_Table;
      P         : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Directory : Rose.Addresses.Physical_Page_Address;
      Kind      : Checkpoint_Page_Kind;
      Ready     : Boolean;
   begin
      if not Rose.Kernel.Checkpoint_Copies.Copying
        or else not P.Flags (Persistent)
      then
         return False;
      end if;

      Directory :=
        Physical_Address_To_Page (P.Directory_Page);
      Kind := Checkpoint_Kind (Directory, Virtual_Page);

      case Kind is
         when Other_Page =>
            return False;

         when Checkpoint_Read_Only_Page =>

            --  The page was changed before the checkpoint started. Unless
            --  the memory server has saved it, its frame is copied, and
            --  the checkpoint saves the copy.

            Rose.Kernel.Checkpoint_Copies.Prepare_Write
              (Mapped_Physical_Page (Directory, Virtual_Page), Ready);
            if not Ready then
               Rose.Kernel.Checkpoint_Copies.Report_Full ("copy reserve");
               return False;
            end if;

         when Write_Tracked_Page =>

            --  The page is clean, so it isn't in the checkpoint, and needs
            --  no copy (section 3).

            null;
      end case;

      Rose.Kernel.Checkpoint_Copies.Record_Written
        (P.Oid, Virtual_Page, Ready);

      if not Ready then
         Rose.Kernel.Checkpoint_Copies.Report_Full ("written pages");
         return False;
      end if;

      Make_Written (Directory, Virtual_Page);
      return True;
   end Checkpoint_Write;

   -----------------
   -- Child_Trace --
   -----------------

   function Child_Trace (Pid : Process_Id) return Rose.Words.Word_8 is
      use type Rose.Words.Word_8;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return (if (P.Trace_Flags and Rose.Trace_Flags.Children) /= 0
              then P.Trace_Flags
              else P.Serving_Trace);
   end Child_Trace;

   --------------
   -- Copy_Cap --
   --------------

   procedure Copy_Cap
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Cap             : Rose.Capabilities.Capability)
   is
      To_Cap : constant Rose.Capabilities.Capability :=
                 Create_Cap (To_Process_Id);
   begin
      --  A capability that From_Process_Id does not hold is not copied.
      --  It still takes a number in the other table, which holds nothing,
      --  since those that follow are at numbers that count on it.

      --  A single-use cap moves, as it does in a message (ADR 0032, #864).

      if Has_Cap (From_Process_Id, Cap) then
         Copy_Cap_Layout (From_Process_Id, Cap,
                          To_Process_Id, To_Cap);
         if Cap_Layout (From_Process_Id, Cap).Header.Single_Use then
            Set_Cap (From_Process_Id, Cap,
                     Rose.Capabilities.Layout.Empty_Capability);
         end if;
      end if;
   end Copy_Cap;

   ---------------------
   -- Copy_Cap_Layout --
   ---------------------

   procedure Copy_Cap_Layout
     (From_Process_Id : Process_Id;
      From_Cap        : Rose.Capabilities.Capability;
      To_Process_Id   : Process_Id;
      To_Cap          : Rose.Capabilities.Capability)
   is
   begin
      Set_Cap (To_Process_Id, To_Cap,
               Cap_Layout (From_Process_Id, From_Cap));
   end Copy_Cap_Layout;

   ----------------------
   -- Count_Page_Fault --
   ----------------------

   procedure Count_Page_Fault
     (Pid     : Process_Id;
      Write   : Boolean;
      Execute : Boolean)
   is
   begin
      Current_Page_Fault_Count := Current_Page_Fault_Count + 1;
      if Has_Entry (Pid) then
         Entry_Of (Pid).Faults := Entry_Of (Pid).Faults + 1;
         Rose.Kernel.Accounts.Count_Fault
           (Entry_Of (Pid).Account, Write, Execute);
      end if;
   end Count_Page_Fault;

   ----------------
   -- Create_Cap --
   ----------------

   function Create_Cap
     (Pid : Process_Id)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Cap : Rose.Capabilities.Capability;
   begin
      loop
         Cap_Tables.Create (Entry_Of (Pid).Caps, Cap);
         exit when Cap /= Rose.Capabilities.Null_Capability;

         --  Every capability in the pages there are is in use: add the
         --  first page that isn't there, up to the quota (#1465).

         declare
            use type Cap_Tables.Capability_Page_Count;
            Missing : Cap_Tables.Capability_Page_Count := 0;
            Loaded  : Boolean;
         begin
            for Page in Cap_Tables.Capability_Page_Index loop
               if not Cap_Tables.Has_Page (Entry_Of (Pid).Caps, Page) then
                  Missing := Page;
                  exit;
               end if;
            end loop;

            if Missing = 0 then
               Debug.Put (Pid);
               Rose.Boot.Console.Put_Line (": out of capabilities");
               return Rose.Capabilities.Null_Capability;
            end if;

            Load_Cap_Page (Pid, Missing, Loaded);
            if not Loaded then
               return Rose.Capabilities.Null_Capability;
            end if;
         end;
      end loop;

      return Cap;
   end Create_Cap;

   -----------------
   -- Create_Caps --
   -----------------

   procedure Create_Caps
     (Pid   : Process_Id;
      Caps  : out Rose.Capabilities.Capability_Array)
   is
      use Rose.Capabilities;
   begin
      for I in Caps'Range loop
         Caps (I) := Create_Cap (Pid);
         if Caps (I) = Null_Capability then
            for J in Caps'First .. I - 1 loop
               Delete_Cap (Pid, Caps (J));
               Caps (J) := 0;
            end loop;
            return;
         end if;
      end loop;
   end Create_Caps;

   ---------------------
   -- Create_Endpoint --
   ---------------------

   function Create_Endpoint
     (Pid : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if Reverse_Boot_Endpoints and then P.Flags (Boot_Module) then
         for I in reverse P.Endpoints'Range loop
            if P.Endpoints (I).Endpoint = Rose.Objects.Null_Endpoint_Id then
               P.Endpoints (I).Endpoint := Endpoint;
               return I;
            end if;
         end loop;
         return 0;
      end if;

      for I in P.Endpoints'Range loop
         if P.Endpoints (I).Endpoint = Rose.Objects.Null_Endpoint_Id then
            P.Endpoints (I).Endpoint := Endpoint;
            return I;
         end if;
      end loop;
      return 0;
   end Create_Endpoint;

   -------------------------
   -- Create_Endpoint_Cap --
   -------------------------

   function Create_Endpoint_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      use Rose.Capabilities, Rose.Objects;
      Eix : constant Rose.Objects.Endpoint_Index :=
              Find_Endpoint (Pid, Endpoint);
   begin
      if Eix = 0 then
         return Null_Capability;
      end if;

      return Cap : constant Capability := Create_Cap (Pid) do
         if Cap /= Null_Capability then
            Entry_Of (Pid).Endpoints (Eix).Send_Cap := Cap;
         end if;
      end return;
   end Create_Endpoint_Cap;

   --------------------------------
   -- Create_Process_Table_Entry --
   --------------------------------

   procedure Create_Process_Table_Entry
     (Pid        : Rose.Kernel.Processes.Process_Id;
      Name       : String;
      Persistent : Boolean := True)
   is
      use Rose.Kernel.Page_Table;
      Proc : Kernel_Process_Entry renames Entry_Of (Pid).all;
      System_Call_Page : constant Physical_Page_Address :=
                                  Physical_Address_To_Page
                                    (Image_Physical_Address
                                       (System_Call_Entry'Address));
      Physical_Directory_Page : Physical_Page_Address;
      Proc_Name               : Process_Name := (others => ' ');
   begin

      --  Kill_Process does not release the entry of the process that is
      --  running, whose page directory is in use, so that is done here.

      if Proc.Directory_Page /= 0 then
         Release_Entry (Pid);
      end if;

      --  A new process starts with a clean FPU and SSE state.

      if FPU_Owner = Entry_Of (Pid) then
         FPU_Owner := null;
      end if;
      Proc.FPU_Valid := False;
      Proc.Signals := 0;
      Proc.Handled_Signals := 0;
      Proc.Ignored_Signals := 0;
      Proc.Orphan_Reply_Count := 0;
      Proc.CPU_Ticks := 0;
      Proc.Invocations := 0;
      Proc.Received := 0;
      Proc.Created_Tick := Current_Tick;
      Proc.Faults := 0;
      Proc.CPU_Cycles := 0;
      Proc.Account := Rose.Kernel.Accounts.No_Account;
      Proc.Serving_Account := Rose.Kernel.Accounts.No_Account;
      Proc.Serving_Endpoint := 0;
      Proc.Queued_Account := Rose.Kernel.Accounts.No_Account;
      Proc.Charging := False;
      Proc.Charged_Before := Rose.Kernel.Accounts.No_Account;
      Proc.Trace_Flags := 0;
      Proc.Serving_Trace := 0;
      Proc.Lent_Buffer_Pages := 0;
      Proc.Pinned_Pages := 0;

      for Call of Proc.Open_Calls loop
         Call.State := Free;
         Call.Lent_Pages := 0;
         Call.Pinned_Pages := 0;
      end loop;
      Proc.Reply_Order := 0;

      --  Its page tables come later, as mem maps its pages, and the heap
      --  keeps them for it until then (#1546). A restored process takes
      --  them again too.

      Proc.Tables_Owed := Page_Tables_Per_Process;
      Owed_Tables := Owed_Tables + Page_Tables_Per_Process;

      Assign_Object_Id (Pid);
      Proc.Priority := Process_Priority'Last - 1;

      if Name'Length <= Proc_Name'Length then
         Proc_Name (1 .. Name'Length) := Name;
      else
         Proc_Name := Name (Name'First .. Name'First + Proc_Name'Length - 1);
      end if;

      Proc.Name := Proc_Name;

      Proc.State := Starting;
      Proc.Quantum_Ticks := 10;
      Proc.Remaining_Ticks := 10;
      Proc.Command_Endpoint := 0;
      Proc.Faults_At_Create := Current_Page_Fault_Count;

      Proc.Page_Flags := (others => (others => False));
      Proc.Page_Ranges := (others => (others => 0));

      Physical_Directory_Page := Rose.Kernel.Heap.Allocate_Page;

      Proc.Directory_Page :=
        Physical_Page_To_Address (Physical_Directory_Page);

      Rose.Kernel.Page_Table.Init_User_Page_Directory
        (Physical_Directory_Page);
      Proc.Invocation_Page := Rose.Kernel.Heap.Allocate_Page;

      Proc.Page_Ranges (Stack_Range_Index) :=
        (Virtual_Address_To_Page (Process_Stack_Bound - 16#1_0000#),
         Virtual_Address_To_Page (Process_Stack_Bound));
      Proc.Page_Flags (Stack_Range_Index) :=
        (Valid  => True, Readable => True, Writable => True,
         others => False);

      Proc.Page_Ranges (Invocation_Range_Index) :=
        (Virtual_Address_To_Page (Invocation_Buffer_Range_Base),
         Virtual_Address_To_Page (Invocation_Buffer_Range_Bound));

      Proc.Shared_Pages :=
        (1      => (Page   => Proc.Page_Ranges (Invocation_Range_Index).Base,
                    Pid    => 0,
                    others => <>),
         others => (Page => 0, Pid => 0, others => <>));

      --  Each shared slot maps the process's own invocation page while
      --  no caller lends it a buffer there. A call the process kept from
      --  before a restore, whose buffer nothing maps any more, then
      --  writes into its own page instead of faulting (#1114).

      for Slot in 0 .. Max_Shared_Pages - 1 loop
         Map_Page
           (Directory_Page => Physical_Directory_Page,
            Virtual_Page   =>
              Virtual_Address_To_Page (Invocation_Buffer_Range_Base)
              + Virtual_Page_Address (Slot),
            Physical_Page  => Proc.Invocation_Page,
            Readable       => True,
            Writable       => True,
            Executable     => False,
            User           => True);
      end loop;

      Map_Page
        (Directory_Page => Physical_Directory_Page,
         Virtual_Page   =>
           Virtual_Address_To_Page (16#FFFF_0000#),
         Physical_Page  => System_Call_Page,
         Readable       => True,
         Writable       => False,
         Executable     => True,
         User           => True);

      Proc.Flags := (others => False);
      Proc.Flags (Rose.Kernel.Processes.Persistent) := Persistent;

      declare
         use type Rose.Objects.Object_Id;
      begin
         if Proc.Oid = Trace_Object_Id then
            Proc.Trace_Flags := Rose.Trace_Flags.All_But_Children;
         end if;
      end;

   end Create_Process_Table_Entry;

   ----------------------
   -- Current_Activity --
   ----------------------

   function Current_Activity
     (Pid : Process_Id)
      return Activity
   is
      use type Rose.Capabilities.Capability;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.State /= Blocked then
         return Other;
      elsif P.Flags (Paused_Wait) then
         return Pausing;
      elsif P.Flags (Wait_Reply) then
         return Calling;
      elsif P.Receive_Cap /= Rose.Capabilities.Null_Capability
        and then P.Current_Params.Cap = P.Receive_Cap
      then

         --  Receive and Receive_Any set both. A process that waits for a
         --  receiver has its send cap in its current invocation instead.

         return Receiving;
      else
         return Calling;
      end if;
   end Current_Activity;

   ------------------
   -- Current_Tick --
   ------------------

   function Current_Tick return Rose.Words.Word_64 is
      Low, High : Rose.Words.Word;
   begin
      Rose.Kernel.Clock.Current_Ticks_64 (Low, High);
      return Rose.Words.Word_64 (High) * 2 ** 32 + Rose.Words.Word_64 (Low);
   end Current_Tick;

   ---------------------
   -- Declare_Members --
   ---------------------

   procedure Declare_Members
     (Pid   : Process_Id;
      Ids   : Endpoint_Id_Array;
      Error : out Rose.Invocation.Invocation_Error)
   is
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      P       : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Indices : array (Ids'Range) of Rose.Objects.Endpoint_Index :=
                  (others => 0);
   begin
      if Ids'Length = 0 then
         Error := Rose.Invocation.Request_Error;
         return;
      end if;

      --  Find_Endpoint would find a free entry for the null id.

      for I in Ids'Range loop
         if Ids (I) /= Rose.Objects.Null_Endpoint_Id then
            Indices (I) := Find_Endpoint (Pid, Ids (I));
         end if;

         if Indices (I) = 0 then
            Error := Rose.Invocation.Invalid_Endpoint;
            return;
         end if;
      end loop;

      if P.Member_Page = 0 then
         if Rose.Kernel.Heap.Available_Heap < Physical_Page_Bytes then
            Debug.Put (Pid);
            Rose.Boot.Console.Put_Line (": no heap for a member page");
            Expand_Heap (128 * 1024);
            Error := Rose.Invocation.Request_Would_Block;
            return;
         end if;

         P.Member_Page := Rose.Kernel.Heap.Allocate_Page;

         declare
            Page : Rose.Checkpoints.Member_Page
              with Import,
              Address => Rose.Kernel.Heap.Page_Address (P.Member_Page);
         begin
            --  The page is all zeros, so every set is empty.

            Page.Magic := Rose.Checkpoints.Member_Page_Magic;
         end;
      end if;

      declare
         Page      : Rose.Checkpoints.Member_Page
           with Import,
           Address => Rose.Kernel.Heap.Page_Address (P.Member_Page);
         Interface_Index : constant Positive :=
                             Positive (Indices (Ids'First));
         Set       : Rose.Checkpoints.Member_Set :=
                       Page.Sets (Interface_Index);
      begin
         --  The set is changed in a copy: GNAT can't assign a component
         --  of a packed array in place in the packed page.

         for Index of Indices loop
            Set (Positive (Index)) := True;
         end loop;
         Page.Sets (Interface_Index) := Set;
      end;

      Error := Rose.Invocation.OK;
   end Declare_Members;

   ----------------
   -- Delete_Cap --
   ----------------

   procedure Delete_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Capabilities.Layout.Capability_Type;
      Layout : constant Rose.Capabilities.Layout.Capability_Layout :=
                 Cap_Tables.Layout (Entry_Of (Pid).Caps, Cap);
   begin
      if Cap_Tables.Is_Active (Entry_Of (Pid).Caps, Cap) then
         Drop_Reference (Layout);

         --  The slot goes back to the table, and may hold any cap next.
         --  An endpoint that recorded it as its send cap has none now
         --  (#1638).

         if Layout.Header.Cap_Type = Rose.Capabilities.Layout.Endpoint_Cap
         then
            for Ep of Entry_Of (Pid).Endpoints loop
               if Ep.Send_Cap = Cap then
                  Ep.Send_Cap := Rose.Capabilities.Null_Capability;
               end if;
            end loop;

         --  The server is done with the call, so slots held since its
         --  caller was interrupted can be used again (#1076). A reply
         --  deletes the cap before it is handled, after the server has
         --  written the buffer.

         elsif Layout.Header.Cap_Type = Rose.Capabilities.Layout.Reply_Cap
         then
            Release_Held_Slots (Pid, Layout);
         end if;
      end if;

      Cap_Tables.Delete (Entry_Of (Pid).Caps, Cap);
   end Delete_Cap;

   --------------------
   -- Deliver_Paused --
   --------------------

   procedure Deliver_Paused (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.Open_Calls (Paused_Slot (Pid)).State = Replied then
         Send_Paused_Reply (Pid);
      elsif Has_Pending_Signals (Pid, 0) then
         Send_Paused_Signals (Pid, Rose.Invocation.Signalled);
      end if;
   end Deliver_Paused;

   ----------------
   -- Derive_Cap --
   ----------------

   procedure Derive_Cap
     (Pid     : Process_Id;
      Cap     : Rose.Capabilities.Capability;
      New_Cap : out Rose.Capabilities.Capability;
      Error   : out Rose.Invocation.Invocation_Error)
   is
      use Rose.Kernel.Derivations;
      use type Rose.Capabilities.Capability;
      use type Rose.Objects.Derivation_Id;
      Layout    : Rose.Capabilities.Layout.Capability_Layout;
      Source_Id : Record_Id;
      New_Id    : Record_Id := 0;
   begin
      New_Cap := Rose.Capabilities.Null_Capability;
      Error   := Rose.Invocation.Invalid_Operation;

      if not Has_Cap (Pid, Cap) then
         return;
      end if;

      Layout := Cap_Layout (Pid, Cap);
      Source_Id := Layout.Header.Derivation;

      if not Is_Valid_Derivation (Layout)
        or else Depth (Derivation_Records, Source_Id) >= Max_Depth
      then
         return;
      end if;

      Error := Rose.Invocation.Out_Of_Capabilities;

      New_Cap := Create_Cap (Pid);

      if New_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Derive (Derivation_Records, Source_Id, New_Id);

      if New_Id = 0 then
         Delete_Cap (Pid, New_Cap);
         New_Cap := Rose.Capabilities.Null_Capability;
         return;
      end if;

      --  Derive counted the slot that it made the record for, and Set_Cap
      --  counts the slot that it writes.

      Layout.Header.Derivation := New_Id;
      Set_Cap (Pid, New_Cap, Layout);
      Remove_Slot (Derivation_Records, New_Id);
   end Derive_Cap;

   -------------------------
   -- Disable_Write_Pages --
   -------------------------

   procedure Disable_Write_Pages
     (Process : in out Kernel_Process_Entry)
   is
      Addr : constant Rose.Addresses.Physical_Page_Address :=
               Physical_Address_To_Page (Process.Directory_Page);
   begin
      Debug.Put (Process.Pid);
      Rose.Boot.Console.Put (": disable write pages");
      Rose.Boot.Console.New_Line;
      Rose.Kernel.Page_Table.Activate_Page_Directory (Addr);
      Rose.Kernel.Page_Table.Disable_Page_Writes (Addr);
   end Disable_Write_Pages;

   -----------------
   -- Discard_Cap --
   -----------------

   procedure Discard_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Layout.Capability_Type;
   begin
      if Cap_Tables.Is_Active (Entry_Of (Pid).Caps, Cap) then
         declare
            Layout : constant Rose.Capabilities.Layout.Capability_Layout :=
              Cap_Layout (Pid, Cap);
         begin
            if Layout.Header.Cap_Type = Rose.Capabilities.Layout.Reply_Cap
            then
               declare
                  Caller : constant Process_Id :=
                    Waiting_Caller (Pid, Layout);
               begin
                  if Caller /= Null_Process_Id then
                     Wake_With_Error (Caller, Rose.Invocation.Closed);

                     --  The server that received the call may still have
                     --  the caller's buffer mapped, and goes on running,
                     --  unlike one that is killed. A caller has one call
                     --  at a time, so every slot that names it is this
                     --  call's: free them, so that the server can't write
                     --  pages that the caller now uses for something
                     --  else, and doesn't run out of slots.

                     for Server in 1 .. Last_Pid loop
                        if Server /= Caller
                          and then Entry_Of (Server).State
                            not in Available | Killed
                        then
                           Unmap_Invocation_Buffer
                             (Server, Caller,
                              Rose.Capabilities.Layout.Call_Of (Layout));
                        end if;
                     end loop;
                  end if;
               end;

               --  An open call fails the same way, and its reply says so
               --  (#1068).

               declare
                  Caller : constant Process_Id :=
                    Open_Caller (Pid, Layout);
                  Number : constant Rose.Objects.Call_Number :=
                    Rose.Capabilities.Layout.Call_Of (Layout);
               begin
                  if Caller /= Null_Process_Id then
                     for Server in 1 .. Last_Pid loop
                        if Server /= Caller
                          and then Entry_Of (Server).State
                            not in Available | Killed
                        then
                           Unmap_Invocation_Buffer (Server, Caller, Number);
                        end if;
                     end loop;
                     Fail_Open_Call (Caller, Number, Rose.Invocation.Closed);
                  end if;
               end;
            end if;
         end;
      end if;

      Delete_Cap (Pid, Cap);
   end Discard_Cap;

   --------------------
   -- Drop_Reference --
   --------------------

   procedure Drop_Reference
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
   is
      use Rose.Kernel.Derivations;
      use type Rose.Objects.Derivation_Id;
      Id : constant Record_Id := Layout.Header.Derivation;
   begin
      if Id /= 0
        and then Is_Used (Derivation_Records, Id)
        and then Slots (Derivation_Records, Id) > 0
      then
         Remove_Slot (Derivation_Records, Id);
      end if;
   end Drop_Reference;

   ---------------------
   -- End_Page_Copies --
   ---------------------

   procedure End_Page_Copies (Saved : Boolean) is
   begin
      Rose.Kernel.Checkpoint_Copies.Stop_Copies;

      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if P.State /= Available
              and then P.Flags (Persistent)
            then
               End_Write_Pages (P, Saved);
               if P.State = Interrupted
                 and then P.Flags (Checkpoint_Page_Fault)
               then
                  Debug.Put (To_Process_Id (P.Oid));
                  Rose.Boot.Console.Put_Line (": resuming after checkpoint");
                  P.Flags (Checkpoint_Page_Fault) := False;

                  if Current_Process_Id = Mem_Process then

                     --  Mem is in its own call, End_Page_Copies, whose reply
                     --  would replace a fault sent to it now, and the writer
                     --  would wait for ever. The fault waits until mem next
                     --  receives, as one does while mem is busy (#1013).

                     P.Pending_Fault_Page := P.Checkpoint_Fault;
                     P.Pending_Fault_Mapped := True;
                     P.Pending_Fault_Write := True;
                     P.Pending_Fault_Execute := False;
                     P.Flags (Fault_Pending) := True;
                  else
                     Handle_Page_Fault
                       (Pid               => P.Pid,
                        Virtual_Page      => P.Checkpoint_Fault,
                        Is_Mapped         => True,
                        Read_Attempt      => False,
                        Write_Attempt     => True,
                        Execution_Attempt => False);
                  end if;
               end if;
            end if;
         end;
      end loop;
   end End_Page_Copies;

   ---------------------
   -- End_Write_Pages --
   ---------------------

   procedure End_Write_Pages
     (Process : in out Kernel_Process_Entry;
      Saved   : Boolean)
   is
      Addr : constant Rose.Addresses.Physical_Page_Address :=
               Physical_Address_To_Page (Process.Directory_Page);
   begin
      Debug.Put (Process.Pid);
      Rose.Boot.Console.Put (": end write pages");
      Rose.Boot.Console.New_Line;
      Rose.Kernel.Page_Table.End_Page_Writes (Addr, Saved);
   end End_Write_Pages;

   ------------------------------
   -- Endpoint_Rescinded_Count --
   ------------------------------

   function Endpoint_Rescinded_Count
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Objects.Rescinded_Count
   is (Send_Layout (Pid, Index).Header.Rescinded_Count);

   ----------------------
   -- Enter_Checkpoint --
   ----------------------

   procedure Enter_Checkpoint is
      use type Rose.Words.Word;
   begin
      Active_Checkpoint := True;
      Checkpoint_Number :=
        (if Checkpoint_Number = Rose.Words.Word'Last then 1
         else Checkpoint_Number + 1);

      --  Before the pages are made read-only, which notes the frames that
      --  are changed (ADR 0030).

      Rose.Kernel.Checkpoint_Copies.Start_Copies;

      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if P.State /= Available
              and then P.Flags (Persistent)
            then
               Disable_Write_Pages (P);
            end if;
         end;
      end loop;
   end Enter_Checkpoint;

   ------------------
   -- Exit_Process --
   ------------------

   procedure Exit_Process (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if not Have_Process_Handlers
        or else not P.Flags (Memory_Registered)
      then
         Kill_Process (Pid);
         return;
      end if;

      --  The entry stays until mem kills the process, so it is not used
      --  again before mem has forgotten it.

      Abandon_Call (Pid);
      Wake_Waiting_Processes (Pid);
      Set_Current_State (Pid, Killed);

      --  During a checkpoint, the exit waits for it to end (#1174).

      if Can_Send_To_Memory and then not Active_Checkpoint then
         Send_Exit (Pid);
      else
         P.Flags (Exit_Pending) := True;
      end if;
   end Exit_Process;

   -----------------
   -- Expand_Heap --
   -----------------

   procedure Expand_Heap
     (Amount : Rose.Addresses.Physical_Bytes)
   is
   begin
      if Heap_Request_Pending or else Heap_Refused then
         return;
      end if;

      --  More memory would be a region that the heap has no room for:
      --  the kernel refuses as if mem had nothing, and a launch is
      --  refused rather than the kernel panic (#1468).

      if Rose.Kernel.Heap.Regions_Full then
         Rose.Boot.Console.Put_Line ("kernel: heap has no room for a region");
         Heap_Refused := True;
         Heap_Answered;
         return;
      end if;

      Heap_Request_Amount := Amount;
      if Can_Send_To_Memory then
         Send_Heap_Request;
      else
         Heap_Request_Pending := True;
      end if;
   end Expand_Heap;

   --------------------
   -- Fail_Open_Call --
   --------------------

   procedure Fail_Open_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number;
      Error  : Rose.Invocation.Invocation_Error;
      Notify : Boolean := True)
   is
      use type Rose.Objects.Call_Number;
      use type Rose.Words.Word_32;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Call of P.Open_Calls loop
         if Call.State = Open and then Call.Number = Number then
            Call.Reply := (others => <>);
            Call.Reply.Control.Flags :=
              (Rose.Invocation.Error => True,
               Rose.Invocation.Reply => True,
               others                => False);
            Call.Reply.Control.Error := Error;
            Call.Lent_Pages := 0;
            Call.Pinned_Pages := 0;
            Call.State := Replied;
            P.Reply_Order := P.Reply_Order + 1;
            Call.Order := P.Reply_Order;

            if Call.Paused then
               if Notify and then P.Flags (Paused_Wait) then
                  Send_Paused_Reply (Pid);
               end if;
            elsif Notify and then Is_Receiving_Any (Pid) then
               Send_Held_Reply (Pid);
            end if;
            return;
         end if;
      end loop;
   end Fail_Open_Call;

   ----------------
   -- Fault_Call --
   ----------------

   procedure Fault_Call
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address;
      Is_Mapped    : Boolean;
      Write        : Boolean)
   is
      use type Rose.Words.Word;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if Traces (Pid, Rose.Trace_Flags.Page_Faults) then
         Debug.Put (Pid);
         Rose.Boot.Console.Put (": call faults on buffer page ");
         Rose.Boot.Console.Put (Rose.Words.Word (Virtual_Page) * 4096);
         Rose.Boot.Console.New_Line;
      end if;

      --  Interrupted, as for a fault in user mode, so that mem's resume
      --  and a checkpoint treat it the same way; Call_Restart makes it
      --  return by making the call again.

      Set_Current_State (Pid, Interrupted);
      Restart_Call (P);
      P.Flags (Call_Restart) := True;

      --  An open call that waited for its receiver has a slot, which the
      --  call made again would not use: it would take another, and the
      --  reply to it would be lost (#2068).

      Cancel_Open_Call (Pid);

      Count_Page_Fault (Pid, Write => Write, Execute => False);

      Handle_Page_Fault
        (Pid               => Pid,
         Virtual_Page      => Virtual_Page,
         Is_Mapped         => Is_Mapped,
         Read_Attempt      => not Write,
         Write_Attempt     => Write,
         Execution_Attempt => False);
   end Fault_Call;

   --------------------------
   -- Find_Available_Entry --
   --------------------------

   function Find_Available_Entry
     (Start : Process_Id)
      return Process_Id
   is
      Pid : Process_Id := (if Has_Entry (Start) then Start else 1);
   begin
      for Count in 1 .. Last_Pid loop
         if Entry_Of (Pid).State = Available then
            return Pid;
         end if;
         Pid := (if Pid >= Last_Pid then 1 else Pid + 1);
      end loop;

      Pid := Last_Pid + 1;
      return (if Add_Entry then Pid else Null_Process_Id);
   end Find_Available_Entry;

   -------------------
   -- Find_Endpoint --
   -------------------

   function Find_Endpoint
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Id in P.Endpoints'Range loop
         if P.Endpoints (Id).Endpoint = Endpoint then
            return Id;
         end if;
      end loop;
      return 0;
   end Find_Endpoint;

   -----------------------
   -- Find_Endpoint_Cap --
   -----------------------

   function Find_Endpoint_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Rec of P.Endpoints loop
         if Rec.Endpoint = Endpoint then
            return Rec.Send_Cap;
         end if;
      end loop;
      return Rose.Capabilities.Null_Capability;
   end Find_Endpoint_Cap;

   ----------------------
   -- Find_Receive_Cap --
   ----------------------

   function Find_Receive_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Rec of P.Endpoints loop
         if Rec.Endpoint = Endpoint then
            return Rec.Receive_Cap;
         end if;
      end loop;
      return Rose.Capabilities.Null_Capability;
   end Find_Receive_Cap;

   --------------------
   -- Free_Cap_Count --
   --------------------

   function Free_Cap_Count (Pid : Process_Id) return Natural is
      Table : Cap_Tables.Cap_Table renames Entry_Of (Pid).Caps;
      Used  : Natural := 0;
   begin
      for Cap in 1 .. Cap_Tables.Last_Cap (Table) loop
         if Cap_Tables.Is_Active (Table, Cap) then
            Used := Used + 1;
         end if;
      end loop;
      return Cap_Tables.Max_Capability_Index - Used;
   end Free_Cap_Count;

   ---------------------
   -- Free_Shared_Run --
   ---------------------

   function Free_Shared_Run
     (Pid   : Process_Id;
      Count : Positive)
      return Shared_Page_Count
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;

      function Run_Fits
        (First    : Shared_Page_Index;
         Use_Held : Boolean)
         return Boolean
      is (for all Index in First .. First + Shared_Page_Count (Count) - 1
          => P.Shared_Pages (Index).Pid = 0
             or else (Use_Held and then P.Shared_Pages (Index).Held));
      --  True if the Count slots from First are free, or with Use_Held,
      --  held for interrupted calls.

   begin
      if Count > Max_Shared_Pages then
         return 0;
      end if;

      --  A slot held for an interrupted call is taken only when there
      --  aren't enough free ones. A late write could then reach this
      --  buffer, but a server that never answers its interrupted calls
      --  would otherwise have its calls fail when its slots run out
      --  (#1076).

      for Use_Held in Boolean loop
         for First in 1 .. Shared_Page_Index (Max_Shared_Pages - Count + 1)
         loop
            if Run_Fits (First, Use_Held) then
               return First;
            end if;
         end loop;
      end loop;

      return 0;
   end Free_Shared_Run;

   -------------
   -- Get_Cap --
   -------------

   procedure Get_Cap
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Layout : out Rose.Capabilities.Layout.Capability_Layout)
   is
   begin
      Layout := Cap_Tables.Layout (Entry_Of (Pid).Caps, Cap);
   end Get_Cap;

   ----------------------------
   -- Get_Current_Invocation --
   ----------------------------

   procedure Get_Current_Invocation
     (Pid        : Process_Id;
      Invocation : out Rose.Invocation.Invocation_Record)
   is
   begin
      Invocation := Entry_Of (Pid).Current_Params;
   end Get_Current_Invocation;

   ----------------------
   -- Get_Process_Name --
   ----------------------

   procedure Get_Process_Name
     (Pid  : Process_Id;
      Name : out String;
      Last : out Natural)
   is
   begin
      Last := Name'First - 1;
      for Ch of Entry_Of (Pid).Name loop
         exit when Ch = ' ' or else Last >= Name'Last;
         Last := Last + 1;
         Name (Last) := Ch;
      end loop;
   end Get_Process_Name;

   -------------------------------------
   -- Handle_General_Protection_Fault --
   -------------------------------------

   function Handle_General_Protection_Fault
     return Rose.Kernel.Interrupts.Interrupt_Handler_Status
   is
   begin
      Debug.Put (Current_Process_Id);
      Rose.Boot.Console.Put_Line (": general protection fault");
      Debug.Report_Process (Current_Process_Id);
      Rose.Boot.Console.Put_Line ("mapped page report");
      Rose.Kernel.Page_Table.Report_Mapped_Pages
        (Current_Process.Directory_Page);

      Rose.Boot.Console.Put_Line ("Faulted");
      Set_Current_State (Current_Process_Id, Killed);
      return Rose.Kernel.Interrupts.Not_Finished;
   end Handle_General_Protection_Fault;

   -----------------------
   -- Handle_Page_Fault --
   -----------------------

   function Handle_Page_Fault
     (Code : Rose.Words.Word)
      return Rose.Kernel.Interrupts.Interrupt_Handler_Status
   is
      use type Rose.Words.Word;
      Virtual_Address : constant Rose.Addresses.Virtual_Address :=
                          Page_Fault_Address;
      Virtual_Page    : constant Rose.Addresses.Virtual_Page_Address :=
                          Rose.Addresses.Virtual_Address_To_Page
                            (Virtual_Address);
      User_Mode            : constant Boolean := (Code and 4) /= 0;
      Protection_Violation : constant Boolean := (Code and 1) /= 0;
      Write_Attempt        : constant Boolean := (Code and 2) /= 0;
      Execution_Attempt    : constant Boolean := (Code and 16) /= 0;
   begin

      if not User_Mode then
         Rose.Kernel.Panic.Panic
           (Message => "page fault in supervisor mode",
            Addr    => Virtual_Address);
      end if;

      if Traces (Current_Process_Id, Rose.Trace_Flags.Page_Faults) then
         Rose.Boot.Console.Put ("page-fault: ");
         Rose.Boot.Console.Put ("pid ");
         Rose.Boot.Console.Put (Rose.Words.Word_8 (Current_Process_Id));
         Rose.Boot.Console.Put ("; address ");
         Rose.Boot.Console.Put (Rose.Words.Word (Virtual_Address));
         Rose.Boot.Console.Put ("; flags ");
         Rose.Boot.Console.Put (if Execution_Attempt then "x" else "-");
         Rose.Boot.Console.Put (if User_Mode then "u" else "-");
         Rose.Boot.Console.Put (if Write_Attempt then "w" else "-");
         Rose.Boot.Console.Put (if Protection_Violation then "p" else "-");
         Rose.Boot.Console.New_Line;
         Debug.Report_Process (Current_Process_Id);
      end if;

      Count_Page_Fault
        (Current_Process_Id,
         Write   => Write_Attempt,
         Execute => Execution_Attempt);

      --  While mem writes a checkpoint, the kernel makes a page writable
      --  itself where it can, and the process goes on at once with the
      --  write (ADR 0030).

      if Protection_Violation
        and then Write_Attempt
        and then Checkpoint_Write (Current_Process_Id, Virtual_Page)
      then
         return Rose.Kernel.Interrupts.Finished;
      end if;

      Handle_Page_Fault
        (Pid               => Current_Process_Id,
         Virtual_Page      => Virtual_Page,
         Is_Mapped         => Protection_Violation,
         Read_Attempt      => not Write_Attempt and then not Execution_Attempt,
         Write_Attempt     => Write_Attempt,
         Execution_Attempt => Execution_Attempt);

      return Rose.Kernel.Interrupts.Not_Finished;
   end Handle_Page_Fault;

   -----------------------
   -- Handle_Page_Fault --
   -----------------------

   procedure Handle_Page_Fault
     (Pid               : Process_Id;
      Virtual_Page      : Rose.Addresses.Virtual_Page_Address;
      Is_Mapped         : Boolean;
      Read_Attempt      : Boolean;
      Write_Attempt     : Boolean;
      Execution_Attempt : Boolean)
   is
      pragma Unreferenced (Read_Attempt);
      use type Rose.Words.Word;
   begin

      if Rose.Kernel.Checkpoint_Copies.Copying
        and then Is_Mapped
        and then Write_Attempt
        and then Entry_Of (Pid).Flags (Persistent)
      then
         --  A write to a mapped page while mem writes the checkpoint,
         --  which the kernel couldn't make writable (Checkpoint_Write):
         --  the reserve of copies or the list of written pages is full,
         --  or the page is read-only for some other reason. Mem is busy,
         --  so the process waits until End_Page_Copies (ADR 0030).
         --
         --  Only a persistent process has its pages made read-only by a
         --  checkpoint, and End_Page_Copies only resumes those, so any
         --  other write fault goes to mem as usual (#231).

         Debug.Put (Pid);
         Rose.Boot.Console.Put (": checkpoint write blocked");
         Rose.Boot.Console.New_Line;
         Rose.Boot.Console.Put ("virtual: ");
         Rose.Boot.Console.Put (Rose.Words.Word (Virtual_Page));
         Rose.Boot.Console.New_Line;
         Debug.Report_Process (Pid);

         declare
            Proc : Kernel_Process_Entry renames
                     Entry_Of (Pid).all;
         begin
            Proc.Flags (Checkpoint_Page_Fault) := True;
            Proc.Checkpoint_Fault := Virtual_Page;
         end;

         return;
      end if;

      if Pid = Mem_Process then
         Rose.Boot.Console.Put ("virtual ");
         Rose.Boot.Console.Put (Rose.Words.Word (Virtual_Page) * 4096);
         Rose.Boot.Console.New_Line;
         Rose.Kernel.Processes.Debug.Report_Process (Pid);
         Rose.Kernel.Panic.Panic
           ("page fault in page fault handler process");
      end if;

      declare
         Proc : Kernel_Process_Entry renames Entry_Of (Pid).all;
      begin
         Proc.Pending_Fault_Page := Virtual_Page;
         Proc.Pending_Fault_Mapped := Is_Mapped;
         Proc.Pending_Fault_Write := Write_Attempt;
         Proc.Pending_Fault_Execute := Execution_Attempt;
      end;

      --  The process stays interrupted until mem resumes it, so a fault
      --  that has to wait for mem to receive is only marked.

      if Can_Send_To_Memory then
         Send_Page_Fault (Pid);
      else
         Entry_Of (Pid).Flags (Fault_Pending) := True;
      end if;

   end Handle_Page_Fault;

   -------------------
   -- Handle_Signal --
   -------------------

   procedure Handle_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
   is
      use type Rose.Words.Word_32;
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      P.Handled_Signals := P.Handled_Signals or 2 ** Bit;
   end Handle_Signal;

   --------------------
   -- Handles_Signal --
   --------------------

   function Handles_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
      return Boolean
   is
      use type Rose.Words.Word_32;
   begin
      return (Entry_Of (Process).Handled_Signals and 2 ** Bit) /= 0;
   end Handles_Signal;

   --------------------------
   -- Handover_In_Progress --
   --------------------------

   function Handover_In_Progress return Boolean is
   begin
      for Pid in 1 .. Last_Pid loop
         if (Handover_Of (Pid).Held
             and then not (Memory_Held and then Pid = Mem_Process))
           or else Handover_Of (Pid).Retired
         then
            return True;
         end if;
      end loop;
      return False;
   end Handover_In_Progress;

   -------------
   -- Has_Cap --
   -------------

   function Has_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Capabilities.Layout;
      Layout : Capability_Layout;
   begin
      if not Cap_Tables.Is_Active (Entry_Of (Pid).Caps, Cap) then
         return False;
      else
         Get_Cap (Pid, Cap, Layout);
         return Layout.Header.Cap_Type /= Null_Cap;
      end if;
   end Has_Cap;

   ------------------------
   -- Has_Checked_Record --
   ------------------------

   function Has_Checked_Record
     (Pid     : Process_Id;
      Address : Rose.Addresses.Virtual_Address)
      return Boolean
   is
      use type Rose.Kernel.Page_Table.Change_Count;
      Checked : Checked_Record renames Checked_Of (Pid).all;
   begin
      return Checked.Valid
        and then Checked.Address = Address
        and then Checked.Changes = Rose.Kernel.Page_Table.Changes;
   end Has_Checked_Record;

   ------------------------
   -- Has_Free_Open_Call --
   ------------------------

   function Has_Free_Open_Call (Pid : Process_Id) return Boolean is
   begin
      return (for some Call of Entry_Of (Pid).Open_Calls =>
                Call.State = Free);
   end Has_Free_Open_Call;

   --------------------
   -- Has_Held_Reply --
   --------------------

   function Has_Held_Reply
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Index;
   begin
      return Endpoint = 0
        and then (for some Call of Entry_Of (Pid).Open_Calls =>
                    Call.State = Replied and then not Call.Paused);
   end Has_Held_Reply;

   -----------------
   -- Has_Members --
   -----------------

   function Has_Members
     (Pid             : Process_Id;
      Interface_Index : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.Member_Page = 0
        or else Interface_Index not in Registered_Endpoint_Index
      then
         return False;
      end if;

      declare
         Page : Rose.Checkpoints.Member_Page
           with Import,
           Address => Rose.Kernel.Heap.Page_Address (P.Member_Page);
      begin
         return Page.Sets (Positive (Interface_Index))
                         (Positive (Interface_Index));
      end;
   end Has_Members;

   ---------------------
   -- Has_Paused_Call --
   ---------------------

   function Has_Paused_Call (Pid : Process_Id) return Boolean is
     (for some Call of Entry_Of (Pid).Open_Calls =>
        Call.Paused and then Call.State /= Free);

   -----------------------
   -- Has_Pending_Fault --
   -----------------------

   function Has_Pending_Fault return Boolean is
   begin
      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if P.Flags (Fault_Pending) then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Has_Pending_Fault;

   --------------------------------
   -- Has_Pending_Memory_Request --
   --------------------------------

   function Has_Pending_Memory_Request
     (Receiver : Process_Id)
      return Boolean
   is
   begin
      if Receiver /= Mem_Process then
         return False;
      elsif Heap_Request_Pending then
         return True;
      end if;

      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if P.Flags (Fault_Pending)
              or else (P.Flags (Exit_Pending) and then not Active_Checkpoint)
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Has_Pending_Memory_Request;

   -------------------------
   -- Has_Pending_Signals --
   -------------------------

   function Has_Pending_Signals
     (Process  : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Index;
      use type Rose.Words.Word_32;
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      if P.Signals = 0 then
         return False;
      end if;

      declare
         Signal_Endpoint : constant Rose.Objects.Endpoint_Index :=
                             Find_Endpoint
                               (Process,
                                Rose.Interfaces.Processes.Signalled
                                  .Signal_Endpoint);
      begin
         return Signal_Endpoint /= 0
           and then (Endpoint = 0 or else Endpoint = Signal_Endpoint);
      end;
   end Has_Pending_Signals;

   ------------------------
   -- Has_Queued_Message --
   ------------------------

   function Has_Queued_Message
     (Process     : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Index;
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      return P.Flags (Message_Queued)
        and then (Endpoint = 0
                  or else Endpoint = P.Queued_Endpoint);
   end Has_Queued_Message;

   ------------------
   -- Has_Send_Cap --
   ------------------

   function Has_Send_Cap
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use Rose.Capabilities.Layout;
      use type Rose.Capabilities.Capability;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Endpoint_Index;
      P   : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Cap : constant Rose.Capabilities.Capability :=
              P.Endpoints (Index).Send_Cap;
   begin
      if Cap = Rose.Capabilities.Null_Capability
        or else not Has_Cap (Pid, Cap)
      then
         return False;
      end if;

      declare
         Layout : constant Capability_Layout := Cap_Layout (Pid, Cap);
      begin
         return Layout.Header.Cap_Type = Endpoint_Cap
           and then Layout.Header.Endpoint = Index
           and then Object_Of (Layout) = P.Oid;
      end;
   end Has_Send_Cap;

   ---------------------------
   -- Have_Process_Handlers --
   ---------------------------

   function Have_Process_Handlers return Boolean is
   begin
      return Mem_Process /= 0;
   end Have_Process_Handlers;

   -------------------
   -- Heap_Answered --
   -------------------

   procedure Heap_Answered is
   begin
      for Pid in 1 .. Last_Pid loop
         declare
            W : Kernel_Process_Entry renames Entry_Of (Pid).all;
         begin
            if W.Heap_Waiting then
               W.Heap_Waiting := False;
               W.Current_Params.Control.Flags :=
                 (Rose.Invocation.Error => True,
                  Rose.Invocation.Reply => True,
                  others                => False);
               W.Current_Params.Control.Last_Sent_Word := 0;
               W.Current_Params.Control.Error :=
                 Rose.Invocation.Request_Would_Block;
               Set_Current_State (Pid, Ready);
            end if;
         end;
      end loop;
   end Heap_Answered;

   --------------------------
   -- Heap_For_Boot_Module --
   --------------------------

   procedure Heap_For_Boot_Module
     (Heap_Pages : Natural;
      Ready      : out Boolean;
      Would_Wait : out Boolean)
   is
      Needed    : constant Rose.Addresses.Physical_Bytes :=
                    Rose.Addresses.Physical_Bytes (Heap_Pages)
                    * Physical_Page_Bytes;
      Cap_Pages : constant := 2;
      --  The module's capability table takes pages from the heap too:
      --  the launch fills its first, with the caps that init sends, and
      --  the module's first endpoints can take a second. At 768 MB, store
      --  was loaded with the heap one page short, and couldn't have a cap
      --  page (#2304).
   begin
      Ready := Needed <= Rose.Kernel.Heap.Available_Heap;
      Would_Wait := False;

      --  Mem adds to the heap when the kernel needs it for mem's own
      --  mappings and for new processes, 128 KB at a time, so the boot
      --  modules launched after mem can find it nearly used up. How much
      --  is left depends on the machine's memory, since mem's tables grow
      --  with it: a boot module didn't fit with 768 MB or 1 GB (#2304).

      --  Before mem runs, there is only the heap that Boot_Module_Pages
      --  keeps, and a module that doesn't fit in it can't be loaded.

      if Mem_Process /= Null_Process_Id
        and then Needed + Cap_Pages * Physical_Page_Bytes
          > Rose.Kernel.Heap.Available_Heap
      then
         Expand_Heap
           (Rose.Addresses.Physical_Bytes'Max (128 * 1024, Needed));
         if not Heap_Refused then
            Ready := False;
            Would_Wait := True;
         end if;
      end if;
   end Heap_For_Boot_Module;

   ----------------------
   -- Heap_For_Process --
   ----------------------

   procedure Heap_For_Process
     (Extra_Pages : Natural;
      Ready       : out Boolean;
      Would_Wait  : out Boolean)
   is
   begin
      Ready := Unowed_Heap
        >= Process_Heap_Reserve
          + Rose.Addresses.Physical_Bytes
              (Page_Tables_Per_Process + Extra_Pages)
            * Physical_Page_Bytes;
      Would_Wait := False;

      if not Ready then
         Expand_Heap (128 * 1024);
         Would_Wait := not Heap_Refused;
      end if;
   end Heap_For_Process;

   ----------------
   -- Hold_Calls --
   ----------------

   procedure Hold_Calls
     (Pid     : Process_Id;
      Except  : Rose.Objects.Endpoint_Id;
      Caller  : Process_Id;
      Success : out Boolean)
   is
      use type Rose.Objects.Endpoint_Id;
   begin
      if Active_Checkpoint then
         Success := False;
         return;
      end if;

      --  Find_Endpoint would find a free slot for the null id.

      Handover_Of (Pid).Held := True;
      Handover_Of (Pid).Except :=
        (if Except = Rose.Objects.Null_Endpoint_Id then 0
         else Find_Endpoint (Pid, Except));
      Handover_Of (Pid).Caller := Caller;
      Success := True;
   end Hold_Calls;

   -------------------------------
   -- Hold_Calls_For_Checkpoint --
   -------------------------------

   procedure Hold_Calls_For_Checkpoint
     (Pid     : Process_Id;
      Except  : Rose.Objects.Endpoint_Id;
      Caller  : Process_Id;
      Success : out Boolean)
   is
      use type Rose.Objects.Endpoint_Id;
   begin
      if not Active_Checkpoint
        or else Checkpoint_Held /= Null_Process_Id
        or else Handover_Of (Pid).Held
      then
         Success := False;
         return;
      end if;

      Handover_Of (Pid).Held := True;
      Handover_Of (Pid).Except :=
        (if Except = Rose.Objects.Null_Endpoint_Id then 0
         else Find_Endpoint (Pid, Except));
      Handover_Of (Pid).Caller := Caller;
      Checkpoint_Held := Pid;
      Success := True;
   end Hold_Calls_For_Checkpoint;

   -----------------
   -- Hold_Memory --
   -----------------

   procedure Hold_Invocation_Buffer
     (Server : Process_Id;
      Caller : Process_Id;
      Number : Rose.Objects.Call_Number)
   is
      use type Rose.Objects.Call_Number;
      S        : Kernel_Process_Entry renames Entry_Of (Server).all;
      For_Open : constant Boolean := Is_Open_Call (Caller, Number);
   begin
      for Rec of S.Shared_Pages loop
         if Rec.Pid = Caller and then not Rec.Held
           and then (if For_Open then Rec.Call = Number
                     else not Is_Open_Call (Caller, Rec.Call))
         then
            Restore_Slot (Server, Rec.Page);
            Rec.Held := True;
            Rec.Call := Number;
            Rec.Caller := Entry_Of (Caller).Oid;
         end if;
      end loop;
   end Hold_Invocation_Buffer;

   -----------------
   -- Hold_Memory --
   -----------------

   procedure Hold_Memory (Caller : Process_Id) is
   begin
      if not Have_Process_Handlers or else Memory_Held then
         return;
      end if;

      Handover_Of (Mem_Process).Held := True;
      Handover_Of (Mem_Process).Except := 0;
      Handover_Of (Mem_Process).Caller := Caller;
      Memory_Held := True;
   end Hold_Memory;

   ----------------
   -- Hold_Reply --
   ----------------

   procedure Hold_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Number          : Rose.Objects.Call_Number;
      Params          : Rose.Invocation.Invocation_Record)
   is
      use type Rose.Objects.Call_Number;
      use type Rose.Words.Word_32;
      To : Kernel_Process_Entry renames Entry_Of (To_Process_Id).all;
   begin
      for Call of To.Open_Calls loop
         if Call.State = Open and then Call.Number = Number then
            Make_Reply (From_Process_Id, To_Process_Id, Params,
                        Call.Wants_Caps, Call.Last_Wanted, Call.Reply);
            Call.State := Replied;
            To.Reply_Order := To.Reply_Order + 1;
            Call.Order := To.Reply_Order;

            if Call.Paused then
               if To.Flags (Paused_Wait) then
                  Send_Paused_Reply (To_Process_Id);
               end if;
            elsif Is_Receiving_Any (To_Process_Id) then
               Send_Held_Reply (To_Process_Id);
            end if;
            return;
         end if;
      end loop;
   end Hold_Reply;

   -------------------
   -- Ignore_Signal --
   -------------------

   procedure Ignore_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
   is
      use type Rose.Words.Word_32;
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      P.Ignored_Signals := P.Ignored_Signals or 2 ** Bit;
   end Ignore_Signal;

   --------------------
   -- Ignores_Signal --
   --------------------

   function Ignores_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
      return Boolean
   is
      use type Rose.Words.Word_32;
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      return P.State not in Available | Killed
        and then (P.Ignored_Signals and 2 ** Bit) /= 0;
   end Ignores_Signal;

   ---------------------
   -- Inherit_Account --
   ---------------------

   procedure Inherit_Account
     (Child   : Process_Id;
      Creator : Process_Id)
   is
   begin
      Entry_Of (Child).Account := Charging_Account (Creator);
      Rose.Kernel.Accounts.Trace_Created
        (Entry_Of (Child).Account,
         Rose.Words.Word (Child), Rose.Words.Word (Creator));
   end Inherit_Account;

   -------------------
   -- Inherit_Trace --
   -------------------

   procedure Inherit_Trace
     (Child   : Process_Id;
      Creator : Process_Id)
   is
      use type Rose.Words.Word_8;
      P : Kernel_Process_Entry renames Entry_Of (Child).all;
   begin
      P.Trace_Flags := P.Trace_Flags or Child_Trace (Creator);
   end Inherit_Trace;

   ----------------------------
   -- Is_Blocked_On_Endpoint --
   ----------------------------

   procedure Interrupt_Process (Pid : Process_Id) is
      use type Rose.Objects.Endpoint_Index;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin

      --  Interrupt cancels every open call that a server has, whatever
      --  the process is doing (ADR 0006, section 4; #1068). Each server's
      --  slots for it are held, as for a call that the process waits on,
      --  and each call's reply is Interrupted, received at the process's
      --  next receive. One that it is still sending is a call that it
      --  waits on, below.

      for Call of P.Open_Calls loop
         if Call.State = Open then
            for Server in 1 .. Last_Pid loop
               if Server /= Pid
                 and then Entry_Of (Server).State not in Available | Killed
               then
                  Hold_Invocation_Buffer (Server, Pid, Call.Number);
               end if;
            end loop;
            Fail_Open_Call
              (Pid, Call.Number, Rose.Invocation.Interrupted,
               Notify => False);
         end if;
      end loop;

      --  A process that sends itself Interrupt is in an invocation of
      --  its own, and one that isn't blocked is running or ready to run.
      --  Either way, its next blocking call or receive is refused.

      if Pid = Current_Process_Id or else P.State /= Blocked then
         P.Flags (Interrupt_Pending) := True;
         return;
      end if;

      case Current_Activity (Pid) is
         when Receiving =>

            --  A receive that can take the Signalled message gets it from
            --  Raise_Signal, which runs next.

            declare
               Signal_Endpoint : constant Rose.Objects.Endpoint_Index :=
                                   Find_Endpoint
                                     (Pid,
                                      Rose.Interfaces.Processes.Signalled
                                        .Signal_Endpoint);
            begin
               if Signal_Endpoint = 0
                 or else not Is_Blocked_On_Endpoint (Pid, Signal_Endpoint)
               then
                  Wake_With_Error (Pid, Rose.Invocation.Interrupted);
               end if;
            end;

         when Calling =>
            declare
               Queued  : Boolean;
               Ignored : Rose.Objects.Call_Number;
            begin
               Leave_Waiting_Lists (Pid, Queued);

               --  Blocked in a call that is neither queued nor waiting
               --  for its reply is waiting for the kernel, which resumes
               --  it itself.

               if not Queued and then not P.Flags (Wait_Reply) then
                  P.Flags (Interrupt_Pending) := True;
                  return;
               end if;

               --  A server that has received the call may write the
               --  caller's buffer until it replies. Its slots go back to
               --  its own page, and are held, so that the write lands
               --  there.

               if not Queued then
                  Abandon_Call (Pid);
               end if;

               --  The next call number drops the reply when it comes.

               P.Lent_Buffer_Pages := 0;
               P.Pinned_Pages := 0;
               Start_Call (Pid, Ignored);
               Wake_With_Error (Pid, Rose.Invocation.Interrupted);
            end;

         when Pausing =>

            --  The paused call was failed with Interrupted above, and
            --  that is its reply (#2482).

            Send_Paused_Reply (Pid);

         when Other =>
            P.Flags (Interrupt_Pending) := True;
      end case;
   end Interrupt_Process;

   ----------------------------
   -- Is_Blocked_On_Endpoint --
   ----------------------------

   function Is_Blocked_On_Endpoint
     (Pid            : Process_Id;
      Endpoint_Index : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.State /= Blocked then
         return False;
      end if;

      if P.Flags (Receive_Any) then
         return True;
      end if;

      --  Blocked can also mean waiting for a reply, waiting for a busy
      --  receiver, or in an invocation of its own that hasn't received
      --  yet, with the last receive cap still recorded (#1229).

      if Current_Activity (Pid) /= Receiving then
         return False;
      end if;

      if not Has_Cap (Pid, P.Receive_Cap) then
         return False;
      end if;

      declare
         use Rose.Objects;
         use type Rose.Capabilities.Layout.Capability_Type;
         Rec : Rose.Capabilities.Layout.Capability_Layout;
         Log : constant Boolean := False;
      begin
         Get_Cap (Pid, P.Receive_Cap, Rec);
         if Rec.Header.Cap_Type /= Rose.Capabilities.Layout.Receive_Cap then
            return False;
         end if;

         declare
            Endpoint : constant Rose.Objects.Endpoint_Index :=
                         Rec.Header.Endpoint;
            Blocked  : constant Boolean :=
                         Endpoint = 0
                             or else Endpoint = Endpoint_Index;
         begin
            if not Blocked then
               if Log then
                  Debug.Put (Current_Process_Id);
                  Rose.Boot.Console.Put (": receiver ");
                  Debug.Put (Pid);
                  Rose.Boot.Console.Put (" is blocked on ");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_8
                       (Rec.Header.Endpoint));
                  Rose.Boot.Console.Put (" ");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_64
                       (P.Endpoints (Rec.Header.Endpoint).Endpoint));
                  Rose.Boot.Console.New_Line;

                  Rose.Boot.Console.Put (" but we are sending to ");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_8
                       (Endpoint_Index));
                  Rose.Boot.Console.Put (" ");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_64
                       (P.Endpoints (Endpoint_Index).Endpoint));
                  Rose.Boot.Console.New_Line;
               end if;
            end if;

            return Blocked;
         end;
      end;
   end Is_Blocked_On_Endpoint;

   ----------------
   -- Is_Command --
   ----------------

   function Is_Command (Pid : Process_Id) return Boolean is
      use type Rose.Objects.Endpoint_Index;
   begin
      return Entry_Of (Pid).Command_Endpoint /= 0;
   end Is_Command;

   -------------------------
   -- Is_Command_Endpoint --
   -------------------------

   function Is_Command_Endpoint
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Index;
   begin
      return Endpoint /= 0
        and then Entry_Of (Pid).Command_Endpoint = Endpoint;
   end Is_Command_Endpoint;

   ---------------------
   -- Is_Current_Call --
   ---------------------

   function Is_Current_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean
   is
      use type Rose.Objects.Call_Number;
   begin
      return Entry_Of (Pid).Call_Number = Number;
   end Is_Current_Call;

   -------------
   -- Is_Held --
   -------------

   function Is_Held
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index;
      Caller   : Process_Id)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Index;
   begin
      return Handover_Of (Pid).Held
        and then Endpoint /= Handover_Of (Pid).Except
        and then (Handover_Of (Pid).Caller = Null_Process_Id
                  or else Caller /= Handover_Of (Pid).Caller);
   end Is_Held;

   ------------------
   -- Is_Open_Call --
   ------------------

   function Is_Open_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean
   is
      use type Rose.Objects.Call_Number;
   begin
      return (for some Call of Entry_Of (Pid).Open_Calls =>
                Call.State = Open and then Call.Number = Number);
   end Is_Open_Call;

   --------------------
   -- Is_Pinned_Page --
   --------------------

   function Is_Pinned_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;

      function In_Range
        (First : Rose.Addresses.Virtual_Page_Address;
         Count : Natural)
         return Boolean
      is (Count > 0
          and then Virtual_Page >= First
          and then Virtual_Page - First
                     < Rose.Addresses.Virtual_Page_Address (Count));

   begin
      if In_Range (P.Pinned_Page, P.Pinned_Pages) then
         return True;
      end if;

      --  An open call's buffer is pinned until its reply (#1068).

      for Call of P.Open_Calls loop
         if Call.State in Sending | Open
           and then In_Range (Call.Pinned_Page, Call.Pinned_Pages)
         then
            return True;
         end if;
      end loop;

      return False;
   end Is_Pinned_Page;

   ----------------------
   -- Is_Receiving_Any --
   ----------------------

   function Is_Receiving_Any (Pid : Process_Id) return Boolean is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.State /= Blocked
        or else Current_Activity (Pid) /= Receiving
      then
         return False;
      end if;

      return P.Flags (Receive_Any) or else Is_Blocked_On_Endpoint (Pid, 0);
   end Is_Receiving_Any;

   ----------------------------
   -- Is_Repeated_Single_Use --
   ----------------------------

   function Is_Repeated_Single_Use
     (Pid       : Process_Id;
      Params    : Rose.Invocation.Invocation_Record;
      Cap_Index : Rose.Invocation.Capability_Index)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Invocation.Capability_Index;
      Cap : constant Rose.Capabilities.Capability := Params.Caps (Cap_Index);
   begin
      if Cap_Index = 0 or else not Cap_Layout (Pid, Cap).Header.Single_Use
      then
         return False;
      end if;

      for Earlier in 0 .. Cap_Index - 1 loop
         if Params.Caps (Earlier) = Cap then
            return True;
         end if;
      end loop;

      return False;
   end Is_Repeated_Single_Use;

   ----------------
   -- Is_Retired --
   ----------------

   function Is_Retired
     (Pid : Process_Id)
      return Boolean
   is
   begin
      return Handover_Of (Pid).Retired;
   end Is_Retired;

   --------------------------
   -- Is_Sending_Open_Call --
   --------------------------

   function Is_Sending_Open_Call (Pid : Process_Id) return Boolean is
   begin
      return Entry_Of (Pid).Flags (Sending_Open_Call);
   end Is_Sending_Open_Call;

   ------------------
   -- Is_Suspended --
   ------------------

   function Is_Suspended (Pid : Process_Id) return Boolean is
   begin
      return Entry_Of (Pid).Flags (Suspended);
   end Is_Suspended;

   ------------------
   -- Is_User_Page --
   ------------------

   function Is_User_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return Rose.Kernel.Page_Table.Is_User_Page
        (Physical_Address_To_Page (P.Directory_Page),
         Virtual_Page);
   end Is_User_Page;

   -----------------------------
   -- Is_Valid_Derivation --
   -------------------------

   function Is_Valid_Derivation
     (Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Boolean
   is
      use Rose.Kernel.Derivations;
      use type Rose.Objects.Derivation_Id;
      Id : constant Record_Id := Layout.Header.Derivation;
   begin
      return Id = 0
        or else (Is_Used (Derivation_Records, Id)
                 and then Is_Valid (Derivation_Records, Id));
   end Is_Valid_Derivation;

   -----------------------------
   -- Is_Valid_Endpoint_Index --
   -----------------------------

   function Is_Valid_Endpoint_Index
     (Pid            : Process_Id;
      Endpoint_Index : Rose.Objects.Endpoint_Index)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return Endpoint_Index in P.Endpoints'Range
        and then P.Endpoints (Endpoint_Index).Endpoint
        /= Rose.Objects.Null_Endpoint_Id;
   end Is_Valid_Endpoint_Index;

   --------------------
   -- Is_Valid_Entry --
   --------------------

   function Is_Valid_Entry
     (Source_Cap          : Rose.Capabilities.Layout.Capability_Layout;
      Destination_Process : Process_Id)
      return Boolean
   is
      use type Rose.Objects.Endpoint_Id;
      To   : Kernel_Process_Entry renames Entry_Of (Destination_Process).all;
      Endpoint : constant Rose.Objects.Endpoint_Index :=
                   Source_Cap.Header.Endpoint;
   begin
      if Endpoint in To.Endpoints'Range
        and then To.Endpoints (Endpoint).Endpoint /= 0
      then
         return Cap_Tables.Same_Count
           (Source_Cap, Send_Layout (Destination_Process, Endpoint))
           and then Is_Valid_Derivation (Source_Cap);
      end if;
      return False;
   end Is_Valid_Entry;

   ---------------------------
   -- Is_Writable_User_Page --
   ---------------------------

   function Is_Writable_User_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return Rose.Kernel.Page_Table.Is_Writable_User_Page
        (Physical_Address_To_Page (P.Directory_Page),
         Virtual_Page);
   end Is_Writable_User_Page;

   ------------------
   -- Kill_Process --
   ------------------

   procedure Kill_Process
     (Process : Process_Id)
   is
      P : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      if Traces (Process, Rose.Trace_Flags.Events) then
         Debug.Put (Process);
         Rose.Boot.Console.Put (": trace: exit; page faults since created: ");
         Rose.Boot.Console.Put (Current_Page_Fault_Count - P.Faults_At_Create);
         Rose.Boot.Console.Put ("; cycles: ");
         Rose.Boot.Console.Put (P.CPU_Cycles);
         Rose.Boot.Console.New_Line;
      end if;

      Abandon_Call (Process);
      Wake_Waiting_Processes (Process);
      Handover_Of (Process).all := (others => <>);

      if Process = Current_Process_Id then
         P.State := Available;
      else
         Release_Entry (Process);
      end if;
   end Kill_Process;

   ----------------------
   -- Leave_Checkpoint --
   ----------------------

   procedure Leave_Checkpoint is
   begin
      Active_Checkpoint := False;
      Heap_Refused := False;

      --  The calls held while the store and mem saved their parts go
      --  through now (#1061).

      if Checkpoint_Held /= Null_Process_Id then
         Release_Calls (Checkpoint_Held);
         Checkpoint_Held := Null_Process_Id;
      end if;

      --  And the calls to mem, and the exits that waited (#1174).

      Release_Memory;

      --  Mem ends the copying when it has saved its pages. If it didn't,
      --  its pages are still changed in its tables, so none is clean, and
      --  the pages written meanwhile wait in the list for its next
      --  End_Page_Copies.

      if Rose.Kernel.Checkpoint_Copies.Copying then
         Rose.Boot.Console.Put_Line
           ("kernel: checkpoint left before End_Page_Copies");
         End_Page_Copies (Saved => False);
      end if;
   end Leave_Checkpoint;

   -------------------------
   -- Leave_Waiting_Lists --
   -------------------------

   procedure Leave_Waiting_Lists (Pid : Process_Id) is
      Ignored : Boolean;
   begin
      Leave_Waiting_Lists (Pid, Ignored);
   end Leave_Waiting_Lists;

   procedure Leave_Waiting_Lists
     (Pid   : Process_Id;
      Found : out Boolean)
   is
      Me : constant Kernel_Process_Access := Entry_Of (Pid);
   begin
      Found := False;
      for Receiver_Pid in 1 .. Last_Pid loop
         declare
            Receiver : Kernel_Process_Entry renames
              Entry_Of (Receiver_Pid).all;
            On_List  : Boolean := False;
         begin
            if Receiver.Waiting_First = Me then
               Receiver.Waiting_First := Me.Waiting_Next;
               On_List := True;
            else
               declare
                  It : Kernel_Process_Access := Receiver.Waiting_First;
               begin
                  while It /= null and then It.Waiting_Next /= Me loop
                     It := It.Waiting_Next;
                  end loop;
                  if It /= null then
                     It.Waiting_Next := Me.Waiting_Next;
                     On_List := True;
                  end if;
               end;
            end if;

            if On_List then
               Found := True;
               Me.Waiting_Next := null;
               if Me.Current_Params.Control.Flags
                 (Rose.Invocation.Create_Reply_Cap)
               then
                  Delete_Cap (Receiver_Pid, Me.Current_Params.Reply_Cap);
               end if;
            end if;
         end;
      end loop;
   end Leave_Waiting_Lists;

   -------------------
   -- Load_Cap_Page --
   -------------------

   procedure Load_Cap_Page
     (Pid     : Process_Id;
      Page    : Cap_Tables.Capability_Page_Index;
      Success : out Boolean)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Success := True;

      if Cap_Tables.Has_Page (P.Caps, Page) then
         return;
      end if;

      --  Allocate_Page takes a page that Free_Page gave back, or else one
      --  from the end of the heap, and would exhaust the heap if there
      --  were neither.

      if Rose.Kernel.Heap.Available_Heap < Physical_Page_Bytes then
         Debug.Put (Pid);
         Rose.Boot.Console.Put_Line (": no heap for a capability page");
         Expand_Heap (128 * 1024);
         Success := False;
         return;
      end if;

      declare
         Frame : constant Physical_Page_Address :=
                   Rose.Kernel.Heap.Allocate_Page;
      begin
         --  The page is all zeros, so none of its capabilities is in use.

         Cap_Tables.Set_Page
           (P.Caps, Page, Rose.Kernel.Heap.Page_Address (Frame));
      end;
   end Load_Cap_Page;

   ----------------
   -- Make_Reply --
   ----------------

   procedure Make_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Params          : Rose.Invocation.Invocation_Record;
      Wants_Caps      : Boolean;
      Last_Wanted     : Rose.Invocation.Capability_Index;
      Reply           : out Rose.Invocation.Invocation_Record)
   is
      use Rose.Capabilities;
      use Rose.Invocation;
      From : Kernel_Process_Entry renames Entry_Of (From_Process_Id).all;
   begin
      Reply := Params;

      --  Only the kernel gives a status, and only to a pausable caller: a
      --  server that replies with the record it received mustn't echo
      --  one (#2482).

      if not Reply.Control.Flags (Error) then
         Reply.Control.Error := OK;
      end if;

      begin
         if Params.Control.Flags (Send_Caps) then
            if not Wants_Caps then
               Reply.Control.Flags (Send_Caps) := False;
               Reply.Control.Last_Sent_Cap := 0;
            elsif Params.Control.Last_Sent_Cap > Last_Wanted then
               Reply.Control.Last_Sent_Cap := Last_Wanted;
            end if;
         end if;
      end;

      --  The reply is the server's record, so its Reply_Cap, Endpoint
      --  and Identifier are the server's, about the call it received.
      --  They mean nothing to the caller (#892). Nor do the cap numbers
      --  it sent, which are replaced below by the caller's own.

      Reply.Reply_Cap := Null_Capability;
      Reply.Endpoint := 0;
      Reply.Identifier := 0;
      Reply.Caps := (others => Null_Capability);

      if Reply.Control.Flags (Send_Caps) then
         for Cap_Index in 0 .. Reply.Control.Last_Sent_Cap loop
            if Params.Caps (Cap_Index) /= Null_Capability
              and then Has_Cap (From_Process_Id, Params.Caps (Cap_Index))
              and then not Is_Repeated_Single_Use
                (From_Process_Id, Params, Cap_Index)
            then
               declare
                  From_Cap : constant Capability := Params.Caps (Cap_Index);
                  New_Cap  : constant Capability := Create_Cap (To_Process_Id);
               begin
                  if New_Cap = Null_Capability then
                     if Cap_Index > 0 then
                        for Deleted_Cap_Index in 0 .. Cap_Index - 1 loop
                           Delete_Cap
                             (To_Process_Id,
                              Reply.Caps (Deleted_Cap_Index));
                        end loop;
                     end if;

                     Rose.Boot.Console.Put ("warning: process ");
                     Debug.Put (To_Process_Id);
                     Rose.Boot.Console.Put (": out of capabilities");
                     Rose.Boot.Console.New_Line;

                     --  The caller's call fails, and it runs again with
                     --  the error. Left blocked, and no longer waiting for
                     --  the reply, it would take its next message as the
                     --  reply (#913). The server keeps its caps, and is
                     --  told too.

                     Reply.Caps := (others => Null_Capability);
                     Rose.Invocation.Set_Error
                       (Params => Reply,
                        Error  => Rose.Invocation.Out_Of_Capabilities);

                     Rose.Invocation.Set_Error
                       (Params => From.Current_Params,
                        Error  => Rose.Invocation.Out_Of_Capabilities);
                     return;
                  end if;

                  Set_Cap (To_Process_Id, New_Cap,
                           Cap_Layout (From_Process_Id, From_Cap));
                  Reply.Caps (Cap_Index) := New_Cap;
               end;
            else

               --  Nothing that the sender holds, so nothing arrives, and
               --  not the number that it named, which is another process's
               --  capability here.

               Reply.Caps (Cap_Index) := Null_Capability;
            end if;
         end loop;
      end if;

      --  A single-use cap that the server sent leaves it, whether or not
      --  the caller asked for it.

      if Params.Control.Flags (Send_Caps) then
         Move_Single_Use_Caps (From_Process_Id, Params);
      end if;

   end Make_Reply;

   --------------
   -- Map_Page --
   --------------

   procedure Map_Page
     (Pid           : Process_Id;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
      Physical_Page : Rose.Addresses.Physical_Page_Address;
      Readable      : Boolean;
      Writable      : Boolean;
      Executable    : Boolean;
      User          : Boolean;
      Managed       : Boolean := False;
      Write_Tracked : Boolean := False;
      Cache_Disable : Boolean := False)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Directory : constant Physical_Page_Address :=
                    Physical_Address_To_Page (P.Directory_Page);
   begin
      if P.Tables_Owed > 0
        and then Rose.Kernel.Page_Table.Needs_Page_Table
          (Directory, Virtual_Page)
      then
         P.Tables_Owed := P.Tables_Owed - 1;
         Owed_Tables := Owed_Tables - 1;
      end if;

      Rose.Kernel.Page_Table.Map_Page
        (Directory,
         Virtual_Page   => Virtual_Page,
         Physical_Page  => Physical_Page,
         Readable       => Readable,
         Writable       => Writable,
         Executable     => Executable,
         User           => User,
         Managed        => Managed,
         Write_Tracked  => Write_Tracked,
         Cache_Disable  => Cache_Disable);
   end Map_Page;

   --------------------------
   -- Mapped_Physical_Page --
   --------------------------

   function Mapped_Physical_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Rose.Addresses.Physical_Page_Address
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return Rose.Kernel.Page_Table.Mapped_Physical_Page
        (Directory_Page =>
           Physical_Address_To_Page (P.Directory_Page),
         Virtual_Page   => Virtual_Page);
   end Mapped_Physical_Page;

   -----------------
   -- Mark_Paused --
   -----------------

   procedure Mark_Paused (Pid : Process_Id) is
   begin
      Entry_Of (Pid).Open_Calls (Sending_Slot (Pid)).Paused := True;
   end Mark_Paused;

   ------------------
   -- Member_Index --
   ------------------

   function Member_Index
     (Pid             : Process_Id;
      Interface_Index : Rose.Objects.Endpoint_Index;
      Member          : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index
   is
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      P     : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Index : Rose.Objects.Endpoint_Index;
   begin
      if not Has_Members (Pid, Interface_Index)
        or else Member = Rose.Objects.Null_Endpoint_Id
      then
         return 0;
      end if;

      Index := Find_Endpoint (Pid, Member);

      if Index = 0 then
         return 0;
      end if;

      declare
         Page : Rose.Checkpoints.Member_Page
           with Import,
           Address => Rose.Kernel.Heap.Page_Address (P.Member_Page);
      begin
         return (if Page.Sets (Positive (Interface_Index)) (Positive (Index))
                 then Index else 0);
      end;
   end Member_Index;

   -----------------
   -- Memory_Idle --
   -----------------

   function Memory_Idle return Boolean is
   begin
      return not Have_Process_Handlers
        or else Current_Activity (Mem_Process) = Receiving;
   end Memory_Idle;

   ----------------------
   -- Memory_Receiving --
   ----------------------

   procedure Memory_Receiving (Pid : Process_Id) is
   begin
      if Pid /= Mem_Process or else Memory_Waiter = Null_Process_Id then
         return;
      end if;

      declare
         W : Kernel_Process_Entry renames Entry_Of (Memory_Waiter).all;
      begin
         W.Current_Params.Control.Flags :=
           (Rose.Invocation.Error => True,
            Rose.Invocation.Reply => True,
            others                => False);
         W.Current_Params.Control.Last_Sent_Word := 0;
         W.Current_Params.Control.Error :=
           Rose.Invocation.Request_Would_Block;
         Set_Current_State (Memory_Waiter, Ready);
      end;
      Memory_Waiter := Null_Process_Id;
   end Memory_Receiving;

   --------------------------
   -- Move_Single_Use_Caps --
   --------------------------

   procedure Move_Single_Use_Caps
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record)
   is
      use type Rose.Capabilities.Capability;
      Cap : Rose.Capabilities.Capability;
   begin
      for Cap_Index in 0 .. Params.Control.Last_Sent_Cap loop
         Cap := Params.Caps (Cap_Index);
         if Cap /= Rose.Capabilities.Null_Capability
           and then Has_Cap (Pid, Cap)
           and then Cap_Layout (Pid, Cap).Header.Single_Use
         then
            Set_Cap (Pid, Cap, Rose.Capabilities.Layout.Empty_Capability);
         end if;
      end loop;
   end Move_Single_Use_Caps;

   -------------
   -- New_Cap --
   -------------

   function New_Cap
     (For_Process_Id : Process_Id;
      Layout         : Rose.Capabilities.Layout.Capability_Layout)
      return Rose.Capabilities.Capability
   is
   begin
      return Cap : constant Rose.Capabilities.Capability :=
        Create_Cap (For_Process_Id)
      do
         Set_Cap (For_Process_Id, Cap, Layout);
      end return;
   end New_Cap;

   -----------------
   -- New_Process --
   -----------------

   function New_Process
     (Name       : String;
      Transient  : Boolean;
      Would_Wait : out Boolean)
     return Process_Id
   is
      Pid : Process_Id;

   begin
      Would_Wait := False;

      --  Mem adds to the heap a little at a time, when asked, so a
      --  launch can find it low just before mem adds more. Only when mem
      --  has said that it has nothing is the launch refused; until then,
      --  the launcher tries again (#1546).

      if Unowed_Heap
        < Process_Heap_Reserve
          + Page_Tables_Per_Process * Physical_Page_Bytes
      then
         Expand_Heap (128 * 1024);
         if Heap_Refused then
            Rose.Boot.Console.Put_Line
              ("kernel: too little heap for a new process");
         else
            Would_Wait := True;
         end if;
         return Null_Process_Id;
      end if;

      --  Look at each entry once, from where the last search stopped, so
      --  that entries freed by processes that have gone are used again,
      --  and take a new chunk only when every entry is in use.

      Pid := Find_Available_Entry (Next_Pid);
      if Pid = Null_Process_Id then
         return Null_Process_Id;
      end if;

      Create_Process_Table_Entry (Pid, Name, Persistent => not Transient);

      Next_Pid := (if Pid >= Last_Pid then 1 else Pid + 1);
      return Pid;

   end New_Process;

   -------------------------
   -- Next_Blocked_Sender --
   -------------------------

   function Next_Blocked_Sender
     (Receiver_Id : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index)
      return Process_Id
   is
      use type Rose.Objects.Endpoint_Index;
   begin
      loop
         declare
            It     : Kernel_Process_Access :=
                       Entry_Of (Receiver_Id).Waiting_First;
            Prev   : Kernel_Process_Access := null;
            Mapped : Boolean;
         begin

            --  While its calls are held, a process takes only the calls
            --  that the hold excepts (Hold_Calls).

            while It /= null
              and then ((Endpoint /= 0
                         and then It.Waiting_Endpoint /= Endpoint)
                        or else Is_Held
                          (Receiver_Id, It.Waiting_Endpoint, It.Pid))
            loop
               Prev := It;
               It := It.Waiting_Next;
            end loop;

            if It = null then
               return Null_Process_Id;
            end if;

            if Prev = null then
               Entry_Of (Receiver_Id).Waiting_First := It.Waiting_Next;
            else
               Prev.Waiting_Next := It.Waiting_Next;
            end if;
            It.Waiting_Next := null;

            Check_Buffer_Pages (It.Pid, It.Current_Params, Mapped);

            if Mapped
              and then Can_Lend_Buffer
                (It.Pid, Receiver_Id, It.Current_Params, Waited => True)
            then
               return It.Pid;
            end if;

            --  The call is made again, or fails, so the reply cap that it
            --  made goes (Rose.Kernel.Capabilities.Endpoint). Only an
            --  endpoint call waits for a receiver, and endpoint caps are
            --  never single use, so the call can be made again.

            if It.Current_Params.Control.Flags
              (Rose.Invocation.Create_Reply_Cap)
            then
               Delete_Cap (Receiver_Id, It.Current_Params.Reply_Cap);
            end if;

            --  The receiver has no shared slots for the buffer, so the
            --  call fails, as it would have if the receiver had been
            --  waiting for it when it was made, and the receiver goes on
            --  to the next (#1910).

            if Mapped then
               Wake_With_Error
                 (It.Pid, Rose.Invocation.Request_Would_Block);
            end if;
         end;
      end loop;
   end Next_Blocked_Sender;

   --------------
   -- Next_Cap --
   --------------

   function Next_Cap
     (Pid   : Process_Id;
      After : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Table : Cap_Tables.Cap_Table renames Entry_Of (Pid).Caps;
      Last  : constant Rose.Capabilities.Capability :=
                Cap_Tables.Last_Cap (Table);
   begin
      if After >= Last then
         return Rose.Capabilities.Null_Capability;
      end if;

      for Cap in After + 1 .. Last loop
         if Cap_Tables.Is_Active (Table, Cap) then
            return Cap;
         end if;
      end loop;
      return Rose.Capabilities.Null_Capability;
   end Next_Cap;

   --------------------
   -- Open_Call_Sent --
   --------------------

   procedure Open_Call_Sent (Pid : Process_Id) is
      P    : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Call : Open_Call_Record renames P.Open_Calls (Sending_Slot (Pid));
   begin
      Call.State := Open;
      P.Flags (Sending_Open_Call) := False;

      --  A pausable call goes on waiting for its reply, or a signal
      --  (#2482).

      if Call.Paused then
         Wait_Paused (Pid);
         return;
      end if;

      --  Open_Call says that the call is open: a kernel cap, which makes
      --  no open call, answers at once, and its reply doesn't have it
      --  (#363).

      P.Current_Params.Control.Flags :=
        (Rose.Invocation.Reply     => True,
         Rose.Invocation.Open_Call => True,
         others                    => False);
      P.Current_Params.Control.Last_Sent_Word := 0;
      P.Current_Params.Control.Last_Sent_Cap := 0;
      P.Current_Params.Reply_Cap := Rose.Capabilities.Null_Capability;
      P.Current_Params.Endpoint := 0;
      P.Current_Params.Identifier :=
        Rose.Objects.Capability_Identifier (Call.Number);
      Set_Current_State (Pid, Ready);
   end Open_Call_Sent;

   -----------------
   -- Open_Caller --
   -----------------

   function Open_Caller
     (Pid    : Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Process_Id
   is
      Caller : constant Process_Id :=
                 To_Process_Id (Rose.Capabilities.Layout.Object_Of (Layout));
   begin
      if Caller /= Null_Process_Id
        and then Caller /= Pid
        and then Is_Open_Call
                   (Caller, Rose.Capabilities.Layout.Call_Of (Layout))
      then
         return Caller;
      else
         return Null_Process_Id;
      end if;
   end Open_Caller;

   ----------------------
   -- Page_Fault_Count --
   ----------------------

   function Page_Fault_Count
     return Natural
   is
   begin
      return Current_Page_Fault_Count;
   end Page_Fault_Count;

   -----------------
   -- Paused_Slot --
   -----------------

   function Paused_Slot (Pid : Process_Id) return Open_Call_Index is
   begin
      for Index in Open_Call_Index loop
         if Entry_Of (Pid).Open_Calls (Index).Paused
           and then Entry_Of (Pid).Open_Calls (Index).State /= Free
         then
            return Index;
         end if;
      end loop;

      --  The precondition says that there is one.

      return Open_Call_Index'First;
   end Paused_Slot;

   ---------------
   -- Put_Fault --
   ---------------

   procedure Put_Fault
     (Params : in out Rose.Invocation.Invocation_Record;
      Pid    : Process_Id)
   is
      use Rose.Invocation;
      Proc : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Proc.Flags (Fault_Pending) := False;

      Send_Object_Id (Params, To_Object_Id (Pid));
      Send_Word (Params, Rose.Words.Word (Proc.Pending_Fault_Page));

      if Proc.Pending_Fault_Mapped then
         Send_Word (Params,
                    Rose.Words.Word
                      (Mapped_Physical_Page
                         (Pid, Proc.Pending_Fault_Page)));
      else
         Send_Word (Params, 0);
      end if;

      if Proc.Pending_Fault_Write then
         Send_Word (Params, 1);
      elsif Proc.Pending_Fault_Execute then
         Send_Word (Params, 2);
      else
         Send_Word (Params, 0);
      end if;
   end Put_Fault;

   ----------------------
   -- Put_Lost_Message --
   ----------------------

   procedure Put_Lost_Message
     (Pid      : Process_Id;
      Kind     : Message_Kind;
      Endpoint : Rose.Objects.Endpoint_Index)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;

      procedure Put_Kind (Item : Message_Kind);

      --------------
      -- Put_Kind --
      --------------

      procedure Put_Kind (Item : Message_Kind) is
      begin
         case Item is
            when Call =>
               Rose.Boot.Console.Put ("call");
            when Signals =>
               Rose.Boot.Console.Put ("signals");
            when Interrupt =>
               Rose.Boot.Console.Put ("interrupt");
            when Timeout =>
               Rose.Boot.Console.Put ("timeout");
            when Unknown =>
               Rose.Boot.Console.Put ("message from before the restore");
         end case;
      end Put_Kind;

   begin
      Rose.Boot.Console.Put ("lost queued message: ");
      Debug.Put (Pid);
      Rose.Boot.Console.Put (": lost ");
      Put_Kind (P.Queued_Kind);
      Rose.Boot.Console.Put (" ep ");
      Rose.Boot.Console.Put (Natural (P.Queued_Endpoint));
      if P.Queued_Endpoint in P.Endpoints'Range then
         Rose.Boot.Console.Put (" ");
         Rose.Boot.Console.Put (P.Endpoints (P.Queued_Endpoint).Endpoint);
      end if;
      if P.Queued_Kind = Call then
         Rose.Boot.Console.Put (" from ");
         Debug.Put (P.Queued_From);
      end if;
      Rose.Boot.Console.Put ("; replaced by ");
      Put_Kind (Kind);
      Rose.Boot.Console.Put (" ep ");
      Rose.Boot.Console.Put (Natural (Endpoint));
      Rose.Boot.Console.New_Line;
   end Put_Lost_Message;

   ------------------
   -- Raise_Signal --
   ------------------

   procedure Raise_Signal
     (Process : Process_Id;
      Bit     : Signal_Bit)
   is
      use type Rose.Objects.Endpoint_Index;
      use type Rose.Words.Word_32;
      P               : Kernel_Process_Entry renames Entry_Of (Process).all;
      Signal_Endpoint : constant Rose.Objects.Endpoint_Index :=
                          Find_Endpoint
                            (Process,
                             Rose.Interfaces.Processes.Signalled
                               .Signal_Endpoint);
   begin
      P.Signals := P.Signals or 2 ** Bit;

      --  A process in a pausable call is told now: its wait for the
      --  reply returns Signalled, and a call that no receiver has taken
      --  is withdrawn, and returns Not_Sent (ADR 0006, section 5; #2482).

      if Signal_Endpoint /= 0
        and then P.State = Blocked
        and then Process /= Current_Process_Id
      then
         if P.Flags (Paused_Wait) then
            Send_Paused_Signals (Process, Rose.Invocation.Signalled);
            return;
         elsif P.Flags (Sending_Open_Call)
           and then P.Open_Calls (Sending_Slot (Process)).Paused
         then
            Withdraw_Paused_Call (Process);
            return;
         end if;
      end if;

      --  A process that is waiting to receive is told now. One that is
      --  waiting for a reply is told when it next receives. So is a
      --  process that signals itself, which is in its own invocation,
      --  not receiving (#1229).

      if Signal_Endpoint /= 0
        and then not P.Flags (Wait_Reply)
        and then Is_Blocked_On_Endpoint (Process, Signal_Endpoint)
      then
         Send_Signals (Process);
      end if;
   end Raise_Signal;

   ---------------
   -- Read_Caps --
   ---------------

   procedure Read_Caps
     (Pid      : Process_Id;
      First    : Rose.Words.Word;
      Readings : out Rose.Cap_Readings.Cap_Reading_Array;
      Count    : out Natural;
      Next     : out Rose.Words.Word)
   is
      use Rose.Cap_Readings;
      use type Rose.Words.Word;
      package Layouts renames Rose.Capabilities.Layout;

      Table : Cap_Tables.Cap_Table renames Entry_Of (Pid).Caps;
      Last  : constant Rose.Capabilities.Capability :=
                Cap_Tables.Last_Cap (Table);
      Start : constant Rose.Capabilities.Capability :=
                (if First < 1 then 1
                 else Rose.Capabilities.Capability (First));

      function Reading_Of
        (Cap    : Rose.Capabilities.Capability;
         Layout : Layouts.Capability_Layout)
         return Cap_Reading;
      --  What Cap, whose layout is Layout, is.

      ----------------
      -- Reading_Of --
      ----------------

      function Reading_Of
        (Cap    : Rose.Capabilities.Capability;
         Layout : Layouts.Capability_Layout)
         return Cap_Reading
      is
         use type Layouts.Capability_Type;
         Kind     : constant Layouts.Capability_Type :=
                      Layout.Header.Cap_Type;
         Names    : constant Boolean := Layouts.Has_Identifier (Kind);
         Server   : constant Rose.Objects.Object_Id :=
                      (if Names then Layouts.Object_Of (Layout) else 0);
         Target   : constant Process_Id :=
                      (if Names then To_Process_Id (Server)
                       else Null_Process_Id);
         Endpoint : Rose.Objects.Endpoint_Id := 0;
         Valid    : Boolean := Is_Valid_Derivation (Layout);
         Flags    : Rose.Words.Word_16 := 0;

         procedure Set (Flag : Rose.Words.Word_16; On : Boolean);

         ---------
         -- Set --
         ---------

         procedure Set (Flag : Rose.Words.Word_16; On : Boolean) is
         begin
            if On then
               Flags := Flags or Flag;
            end if;
         end Set;

      begin
         if Names then
            Valid := Valid and then Target /= Null_Process_Id;
         end if;

         if Target /= Null_Process_Id
           and then Kind in Layouts.Endpoint_Cap | Layouts.Receive_Cap
         then
            declare
               To    : Kernel_Process_Entry renames Entry_Of (Target).all;
               Index : constant Rose.Objects.Endpoint_Index :=
                         Layout.Header.Endpoint;
            begin
               if Index in To.Endpoints'Range then
                  Endpoint := To.Endpoints (Index).Endpoint;
               end if;
            end;

            if Kind = Layouts.Endpoint_Cap then
               Valid := Valid and then Is_Valid_Entry (Layout, Target);
            end if;
         end if;

         Set (Read_Flag, Layout.Header.Read_Access);
         Set (Write_Flag, Layout.Header.Write_Access);
         Set (Execute_Flag, Layout.Header.Execution_Access);
         Set (Single_Use_Flag, Layout.Header.Single_Use);
         Set (Valid_Flag, Valid);

         return (Slot        => Rose.Words.Word_32 (Cap),
                 Cap_Type    =>
                   Rose.Words.Word_8 (Layouts.Capability_Type'Pos (Kind)),
                 Endpoint    => Rose.Words.Word_8 (Layout.Header.Endpoint),
                 Flags       => Flags,
                 Endpoint_Id => Rose.Words.Word_64 (Endpoint),
                 Server      => Rose.Words.Word_64 (Server),
                 Identifier  =>
                   Rose.Words.Word_32 (Layouts.Identifier_Of (Layout)),
                 Reserved    => 0);
      end Reading_Of;

   begin
      Count := 0;
      Next := 0;

      for Cap in Start .. Last loop
         if Cap_Tables.Is_Active (Table, Cap) then
            if Count = Readings'Length then
               Next := Rose.Words.Word (Cap);
               return;
            end if;

            Count := Count + 1;
            Readings (Readings'First + Count - 1) :=
              Reading_Of (Cap, Cap_Tables.Layout (Table, Cap));
         end if;
      end loop;
   end Read_Caps;

   --------------------
   -- Read_Processes --
   --------------------

   procedure Read_Processes
     (First    : Rose.Words.Word;
      Readings : out Rose.Process_Readings.Process_Reading_Array;
      Count    : out Natural;
      Next     : out Rose.Words.Word)
   is
      use Rose.Process_Readings;
      use type Rose.Words.Word;
      Now   : constant Rose.Words.Word_64 := Current_Tick;
      Start : constant Process_Id :=
                (if First < 1 then 1
                 elsif First > Rose.Words.Word (Last_Pid)
                 then Last_Pid + 1
                 else Process_Id (First));
   begin
      Count := 0;
      Next := 0;

      for Pid in Start .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames Entry_Of (Pid).all;
         begin
            if P.State /= Available then
               if Count = Readings'Length then
                  Next := Rose.Words.Word (Pid);
                  return;
               end if;

               Count := Count + 1;

               declare
                  R     : Process_Reading renames
                            Readings (Readings'First + Count - 1);
                  Flags : Rose.Words.Word_16 := 0;

                  procedure Set (Flag : Rose.Words.Word_16; On : Boolean);

                  ---------
                  -- Set --
                  ---------

                  procedure Set (Flag : Rose.Words.Word_16; On : Boolean) is
                  begin
                     if On then
                        Flags := Flags or Flag;
                     end if;
                  end Set;

               begin
                  Set (Persistent_Flag, P.Flags (Persistent));
                  Set (Boot_Module_Flag, P.Flags (Boot_Module));
                  Set (Receiving_Flag,
                       P.State = Blocked
                       and then (P.Flags (Receive_Any)
                                 or else P.Flags (Receive_Cap)));
                  Set (Waiting_Reply_Flag, P.Flags (Wait_Reply));
                  Set (Waiting_Page_Flag,
                       P.Flags (Fault_Pending)
                       or else P.Flags (Checkpoint_Page_Fault));

                  R := (Oid         => Rose.Words.Word_64 (P.Oid),
                        Name        => P.Name,
                        State       =>
                          Rose.Words.Word_8 (Process_State'Pos (P.State)),
                        Priority    =>
                          Rose.Words.Word_8 (Process_Priority'Pos
                                               (P.Priority)),
                        Flags       => Flags,
                        Faults      =>
                          Rose.Words.Word_32'Mod (P.Faults),
                        CPU_Ticks   => P.CPU_Ticks,
                        Invocations => P.Invocations,
                        Received    => P.Received,
                        Age_Ticks   => Now - P.Created_Tick);
               end;
            end if;
         end;
      end loop;
   end Read_Processes;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Receiver_Id : Process_Id;
      Params      : Rose.Invocation.Invocation_Record)
   is
      P : Kernel_Process_Entry renames Entry_Of (Receiver_Id).all;
   begin
      P.Flags (Receive_Any) := False;
      P.Current_Params := Params;
      P.Receive_Cap := Params.Cap;

      Set_Current_State (Receiver_Id, Blocked);

   end Receive;

   -----------------
   -- Receive_Any --
   -----------------

   procedure Receive_Any
     (Receiver_Id : Process_Id;
      Params      : Rose.Invocation.Invocation_Record)
   is
   begin
      Receive (Receiver_Id, Params);
      Entry_Of (Receiver_Id).Flags (Receive_Any) := True;
   end Receive_Any;

   --------------------------
   -- Refuse_Heap_Requests --
   --------------------------

   procedure Refuse_Heap_Requests is
   begin
      Heap_Refused := True;
   end Refuse_Heap_Requests;

   -------------------
   -- Release_Calls --
   -------------------

   procedure Release_Calls
     (Pid : Process_Id)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Handover_Of (Pid).Held := False;
      Handover_Of (Pid).Except := 0;
      Handover_Of (Pid).Caller := Null_Process_Id;

      --  A process that is not waiting to receive takes the calls that
      --  wait when it next receives, as it would after any busy spell.

      if Current_Activity (Pid) /= Receiving then
         return;
      end if;

      declare
         Endpoint : constant Rose.Objects.Endpoint_Index :=
                      (if P.Flags (Receive_Any) then 0
                       else Cap_Layout (Pid, P.Receive_Cap).Header.Endpoint);
         Sender   : constant Process_Id :=
                      Next_Blocked_Sender (Pid, Endpoint);
      begin
         if Sender /= Null_Process_Id then
            declare
               S : Kernel_Process_Entry renames Entry_Of (Sender).all;
            begin
               Send_To_Endpoint
                 (From_Process_Id => Sender,
                  To_Process_Id   => Pid,
                  Sender_Cap      => S.Current_Params.Cap,
                  Endpoint        => S.Waiting_Endpoint,
                  Identifier      => S.Waiting_Cap_Id,
                  Params          => S.Current_Params);
            end;
         end if;
      end;
   end Release_Calls;

   -------------------
   -- Release_Entry --
   -------------------

   procedure Release_Entry (Pid : Process_Id) is
      use System.Storage_Elements;
      P   : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Owed_Tables := Owed_Tables - P.Tables_Owed;

      Rose.Kernel.Processes.Queue.Remove_Process (Pid);
      Handover_Of (Pid).all := (others => <>);

      --  A process that went while it waited to send is still on its
      --  receiver's list.

      Leave_Waiting_Lists (Pid);

      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            Drop_Reference (Cap_Tables.Layout (P.Caps, Cap));
         end if;
      end loop;

      for Page in Cap_Tables.Capability_Page_Index loop
         if Cap_Tables.Has_Page (P.Caps, Page) then
            Rose.Kernel.Heap.Free_Page
              (Rose.Kernel.Heap.Address_Page
                 (Cap_Tables.Page_Address (P.Caps, Page)));
         end if;
      end loop;

      if P.Directory_Page /= 0 then
         declare
            Directory : constant Physical_Page_Address :=
              Physical_Address_To_Page (P.Directory_Page);
         begin
            Rose.Kernel.Page_Table.Free_Process_Page_Tables (Directory);
            Rose.Kernel.Heap.Free_Page (Directory);
         end;
      end if;

      if P.Invocation_Page /= 0 then
         Rose.Kernel.Heap.Free_Page (P.Invocation_Page);
      end if;

      if P.Member_Page /= 0 then
         Rose.Kernel.Heap.Free_Page (P.Member_Page);
      end if;

      --  The process table starts out zeroed, as the kernel heap gives
      --  it, and an entry is used as if it were new.

      declare
         Contents : Storage_Array
           (1 .. Storage_Offset (Kernel_Process_Entry'Size / 8))
           with Import, Address => P'Address;
      begin
         Contents := (others => 0);
      end;

      P.Pid := Pid;
      P.State := Available;
      P.Name := (others => ' ');
   end Release_Entry;

   --------------------
   -- Release_Memory --
   --------------------

   procedure Release_Held_Slots
     (Server : Process_Id;
      Reply  : Rose.Capabilities.Layout.Capability_Layout)
   is
      use type Rose.Objects.Call_Number;
      use type Rose.Objects.Object_Id;
      S : Kernel_Process_Entry renames Entry_Of (Server).all;
   begin
      for Rec of S.Shared_Pages loop
         if Rec.Held
           and then Rec.Call = Rose.Capabilities.Layout.Call_Of (Reply)
           and then Rec.Caller = Rose.Capabilities.Layout.Object_Of (Reply)
         then
            Rec := (Page => Rec.Page, Pid => Null_Process_Id, others => <>);
         end if;
      end loop;
   end Release_Held_Slots;

   --------------------
   -- Release_Memory --
   --------------------

   procedure Release_Memory is
   begin
      if Memory_Held then
         Memory_Held := False;
         Release_Calls (Mem_Process);
      end if;

      --  Exits that waited for the checkpoint go to mem now, if it is
      --  waiting to receive. Otherwise it takes them at its next
      --  receive.

      if Have_Process_Handlers
        and then Can_Send_To_Memory
        and then Has_Pending_Memory_Request (Mem_Process)
      then
         Send_Pending_Memory_Request;
      end if;
   end Release_Memory;

   ----------------------------
   -- Report_Current_Process --
   ----------------------------

   procedure Report_Current_Process is
   begin
      Rose.Kernel.Processes.Debug.Report_Process
        (Current_Process.Pid);
   end Report_Current_Process;

   ----------------------
   -- Require_Endpoint --
   ----------------------

   function Require_Endpoint
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index
   is
      use type Rose.Objects.Endpoint_Id;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Id in P.Endpoints'Range loop
         if P.Endpoints (Id).Endpoint = Endpoint then
            return Id;
         end if;
      end loop;
      return Create_Endpoint (Pid, Endpoint);
   end Require_Endpoint;

   -----------------
   -- Rescind_Cap --
   -----------------

   procedure Rescind_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
   is
   begin
      declare
         use Rose.Kernel.Derivations;
         use type Rose.Objects.Derivation_Id;
         use type Rose.Capabilities.Layout.Capability_Type;
         Layout : Rose.Capabilities.Layout.Capability_Layout :=
                    Cap_Tables.Layout (Entry_Of (Pid).Caps, Cap);
         Old_Id : constant Record_Id := Layout.Header.Derivation;
         New_Id : Record_Id := 0;
      begin

         --  A reply cap has its call's number where other caps have their
         --  rescinded count, and a rescind would make it a reply to no
         --  call (#1076). Nothing else is checked against it, so there
         --  is nothing to rescind.

         if Layout.Header.Cap_Type = Rose.Capabilities.Layout.Reply_Cap then
            return;
         end if;

         if Old_Id = 0
           or else not Cap_Tables.Is_Active (Entry_Of (Pid).Caps, Cap)
           or else not Is_Used (Derivation_Records, Old_Id)
         then
            Cap_Tables.Rescind (Entry_Of (Pid).Caps, Cap);
            return;
         end if;

         --  A derived capability is revoked by revoking its record, which
         --  makes it, what was copied from it, and what was derived from
         --  it invalid.  The capability itself goes on to a record of its
         --  own, below the same parent, if there is one to give it.

         Derive (Derivation_Records,
                 Parent (Derivation_Records, Old_Id), New_Id);
         Revoke (Derivation_Records, Old_Id);

         if New_Id /= 0 then
            Layout.Header.Derivation := New_Id;
            Set_Cap (Pid, Cap, Layout);
            Remove_Slot (Derivation_Records, New_Id);
         end if;
      end;
   end Rescind_Cap;

   ------------------
   -- Restart_Call --
   ------------------

   procedure Restart_Call (P : in out Kernel_Process_Entry) is
   begin
      Rose.Kernel.Arch.Restart_System_Call (P.Stack);
      P.Flags (Receive_Any) := False;
      P.Flags (Receive_Cap) := False;
      P.Flags (Invoke_Reply) := False;
      P.Flags (Wait_Reply) := False;
      P.Flags (Interrupt_Resume) := False;
      P.Lent_Buffer_Pages := 0;
      P.Pinned_Pages := 0;
   end Restart_Call;

   ------------------
   -- Return_Error --
   ------------------

   procedure Restore_Slot
     (Pid  : Process_Id;
      Page : Virtual_Page_Address)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.Invocation_Page /= 0 then
         Map_Page
           (Pid           => Pid,
            Virtual_Page  => Page,
            Physical_Page => P.Invocation_Page,
            Readable      => True,
            Writable      => True,
            Executable    => False,
            User          => True);
      else
         Unmap_Page (Pid, Page);
      end if;
   end Restore_Slot;

   ------------------
   -- Return_Error --
   ------------------

   procedure Return_Error
     (Params : Rose.Invocation.Invocation_Access;
      Error  : Rose.Invocation.Invocation_Error;
      Data   : Rose.Words.Word := 0)
   is
   begin
      Params.Control.Flags :=
        (Rose.Invocation.Error      => True,
         Rose.Invocation.Reply      => True,
         Rose.Invocation.Send_Words => True,
         others                     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Data (0) := Data;
      Params.Control.Error := Error;
      --  Params is the kernel's copy of the invocation, which the caller
      --  copies back over Current_Params when the invocation finishes, so
      --  the error has to be in both.
      Current_Process.Current_Params.Data (0) := Data;
      Current_Process.Current_Params.Control.Error := Error;
      Current_Process.Flags (Invoke_Reply) := True;
   end Return_Error;

   ------------------------
   -- Running_Checkpoint --
   ------------------------

   function Running_Checkpoint return Rose.Words.Word is
   begin
      return (if Active_Checkpoint then Checkpoint_Number else 0);
   end Running_Checkpoint;

   --------------------------
   -- Save_Owner_FPU_State --
   --------------------------

   procedure Save_Owner_FPU_State is
   begin
      if FPU_Owner /= null then
         --  TS is set while a process other than the owner runs, and
         --  FXSAVE would fault. The kernel sets it again as it returns
         --  to a process.
         Rose.Arch.Clear_Task_Switched;
         Rose.Arch.Save_FPU_State (FPU_Buffer'Address);
         FPU_Owner.FPU_State := FPU_Buffer;
         FPU_Owner.FPU_Valid := True;
      end if;
   end Save_Owner_FPU_State;

   --------------
   -- Send_Cap --
   --------------

   procedure Send_Cap
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Sender_Cap      : Rose.Capabilities.Capability;
      Receiver_Cap    : Rose.Capabilities.Capability;
      Params          : Rose.Invocation.Invocation_Record)
   is
      pragma Unreferenced (Sender_Cap);
      use Rose.Capabilities;
      use Rose.Invocation;
      use type System.Storage_Elements.Storage_Count;
      From : Kernel_Process_Entry renames Entry_Of (From_Process_Id).all;
      To   : Kernel_Process_Entry renames Entry_Of (To_Process_Id).all;

      Receiver_Expects_Buffer : constant Boolean :=
                                  To.Current_Params.Control.Flags
                                    (Rose.Invocation.Send_Buffer);
      --  A process that receives with Send_Buffer set expects a buffer;
      --  one that does not never sees the sender's (#2).

      function Buffer_Is_Mapped return Boolean;
      --  True if the buffer is in user memory, and each of its pages is a
      --  user page of the sender, writable if the buffer is.
      --  Rose.Kernel.Invocation made sure of this when the sender called,
      --  and Next_Blocked_Sender again if it waited. If it isn't so, the
      --  frames are not the sender's to share, and the buffer is not sent,
      --  rather than give the receiver another process's memory or the
      --  kernel's (#768).

      ----------------------
      -- Buffer_Is_Mapped --
      ----------------------

      function Buffer_Is_Mapped return Boolean is
         use type Rose.Words.Word;
         First  : constant Virtual_Address :=
                    To_Virtual_Address (Params.Buffer_Address);
         Length : constant Virtual_Address :=
                    Virtual_Address (Params.Buffer_Length);
         Write  : constant Boolean :=
                    Params.Control.Flags (Rose.Invocation.Writable_Buffer);
      begin
         if Length = 0 then
            return True;
         end if;

         if First < Virtual_Page_Bytes
           or else First >= User_Virtual_Bound
           or else Length > User_Virtual_Bound - First
         then
            Debug.Put (From_Process_Id);
            Rose.Boot.Console.Put (": buffer not sent: outside user memory");
            Rose.Boot.Console.New_Line;
            return False;
         end if;

         for Page in Rose.Addresses.Virtual_Address_To_Page (First)
           .. Rose.Addresses.Virtual_Address_To_Page (First + Length - 1)
         loop
            if not Is_User_Page (From_Process_Id, Page)
              or else (Write
                       and then not Is_Writable_User_Page
                         (From_Process_Id, Page))
            then
               Debug.Put (From_Process_Id);
               Rose.Boot.Console.Put (": buffer not sent: page ");
               Rose.Boot.Console.Put (Rose.Words.Word (Page) * 4096);
               Rose.Boot.Console.Put
                 (if Write then " is not writable" else " is not mapped");
               Rose.Boot.Console.New_Line;
               return False;
            end if;
         end loop;

         return True;
      end Buffer_Is_Mapped;

      Receiver_Params : constant Rose.Invocation.Invocation_Record :=
                          To.Current_Params;
      --  What the receiver asked for, put back if the message can't be
      --  delivered, so that it still waits for its next message as it
      --  asked to (#913).

   begin

      To.Current_Params := Params;
      To.Current_Params.Cap := Receiver_Cap;

      --  The server never sees the status Pausable (#2482).

      if not Params.Control.Flags (Rose.Invocation.Error) then
         To.Current_Params.Control.Error := Rose.Invocation.OK;
      end if;

      if Params.Control.Flags (Rose.Invocation.Send_Caps)
        and then From_Process_Id /= 1
      then
         for Cap_Index in 0 .. Params.Control.Last_Sent_Cap loop
            if Params.Caps (Cap_Index) /= Null_Capability
              and then Has_Cap (From_Process_Id, Params.Caps (Cap_Index))
              and then not Is_Repeated_Single_Use
                (From_Process_Id, Params, Cap_Index)
            then
               declare
                  From_Cap : constant Capability := Params.Caps (Cap_Index);
                  New_Cap  : constant Capability := Create_Cap (To_Process_Id);
               begin
                  if New_Cap = Null_Capability then
                     if Cap_Index > 0 then
                        for Deleted_Cap_Index in 0 .. Cap_Index - 1 loop
                           Delete_Cap
                             (To_Process_Id,
                              To.Current_Params.Caps (Deleted_Cap_Index));
                        end loop;
                     end if;

                     Rose.Boot.Console.Put ("warning: process ");
                     Debug.Put (To_Process_Id);
                     Rose.Boot.Console.Put (": out of capabilities");
                     Rose.Boot.Console.New_Line;

                     To.Current_Params := Receiver_Params;
                     Rose.Invocation.Set_Error
                       (Params => From.Current_Params,
                        Error  => Rose.Invocation.Out_Of_Capabilities);

                     --  An open call that wasn't delivered fails: the
                     --  caller that is calling now sees the error in its
                     --  invocation, and one that waited is woken with it
                     --  (#1068).

                     if From.Flags (Sending_Open_Call) then
                        if From_Process_Id = Current_Process_Id then
                           Cancel_Open_Call (From_Process_Id);
                        else
                           Wake_With_Error
                             (From_Process_Id,
                              Rose.Invocation.Out_Of_Capabilities);
                        end if;
                     end if;
                     return;
                  end if;

                  Set_Cap (To_Process_Id, New_Cap,
                           Cap_Layout (From_Process_Id, From_Cap));
                  To.Current_Params.Caps (Cap_Index) := New_Cap;
               end;
            else

               --  Nothing that the sender holds, so nothing arrives, and
               --  not the number that it named, which is another process's
               --  capability here.

               To.Current_Params.Caps (Cap_Index) := Null_Capability;
            end if;
         end loop;

         Move_Single_Use_Caps (From_Process_Id, Params);
      end if;

      --  A caller has one call at a time besides its open calls, so a
      --  call that lends no buffer ends any pin left from an earlier one
      --  (#972). An open call's pin is its own (#1068).

      if not From.Flags (Sending_Open_Call) then
         From.Pinned_Pages := 0;
      end if;

      if Params.Control.Flags (Rose.Invocation.Send_Buffer)
        and then (not Receiver_Expects_Buffer
                  or else not Buffer_Is_Mapped)
      then
         To.Current_Params.Control.Flags (Rose.Invocation.Send_Buffer) :=
           False;
         To.Current_Params.Control.Flags (Rose.Invocation.Writable_Buffer) :=
           False;
         To.Current_Params.Buffer_Address := System.Null_Address;
         To.Current_Params.Buffer_Length := 0;

      elsif Params.Control.Flags (Rose.Invocation.Send_Buffer)
        and then Params.Buffer_Length = 0
      then
         To.Current_Params.Buffer_Address := System.Null_Address;
         To.Current_Params.Buffer_Length := 0;

      elsif Params.Control.Flags (Rose.Invocation.Send_Buffer) then
         declare
            Virtual   : constant Virtual_Address :=
                          To_Virtual_Address (Params.Buffer_Address);
            Base      : constant Rose.Addresses.Virtual_Page_Address :=
                          Rose.Addresses.Virtual_Address_To_Page
                            (Virtual);
            Last      : constant Rose.Addresses.Virtual_Page_Address :=
                          Rose.Addresses.Virtual_Address_To_Page
                            (Virtual
                             + Virtual_Address (Params.Buffer_Length) - 1);
            Count     : constant Positive := Natural (Last - Base) + 1;
            --  The pages from the buffer's first byte to its last, which
            --  is one more than its length gives when it crosses a page
            --  boundary that its length doesn't account for (#1649).

            Writable  : constant Boolean :=
                          Params.Control.Flags
                            (Rose.Invocation.Writable_Buffer);
            Start     : constant Shared_Page_Count :=
                          Free_Shared_Run (To_Process_Id, Count);
            Shared    : Rose.Addresses.Virtual_Page_Address;
         begin

            --  A call that the receiver has no slots for fails before it
            --  is delivered (Can_Lend_Buffer), so there is always a run
            --  here. If there weren't, the buffer would not be sent, as
            --  for a buffer that isn't mapped, rather than stop the
            --  kernel (#1910).

            if Start = 0 then
               Debug.Put (From_Process_Id);
               Rose.Boot.Console.Put
                 (": buffer not sent: no free shared slots");
               Rose.Boot.Console.New_Line;
               To.Current_Params.Control.Flags
                 (Rose.Invocation.Send_Buffer) := False;
               To.Current_Params.Control.Flags
                 (Rose.Invocation.Writable_Buffer) := False;
               To.Current_Params.Buffer_Address := System.Null_Address;
               To.Current_Params.Buffer_Length := 0;
               Set_Current_State (To_Process_Id, Ready);
               return;
            end if;

            Share_Pages
              (From_Process_Id, To_Process_Id, Base, Count, Start,
               Writable, Shared);

            --  The server writes a writable buffer through its slot, which
            --  mem doesn't see, so a caller's pages are checked again
            --  before it is given the reply (#716).

            --  The server maps these pages until it replies, so mem must
            --  not unmap them (#972). An open call keeps both in its slot
            --  (#1068).

            if From.Flags (Sending_Open_Call) then
               declare
                  Call : Open_Call_Record renames
                           From.Open_Calls (Sending_Slot (From_Process_Id));
               begin
                  if Writable then
                     Call.Lent_Page := Base;
                     Call.Lent_Pages := Count;
                  end if;
                  Call.Pinned_Page := Base;
                  Call.Pinned_Pages := Count;
               end;
            else
               if Writable and then From.Flags (Wait_Reply) then
                  From.Lent_Buffer_Page := Base;
                  From.Lent_Buffer_Pages := Count;
               end if;

               From.Pinned_Page := Base;
               From.Pinned_Pages := Count;
            end if;

            --  The buffer is where its first page was mapped, which is
            --  not the first slot if the server holds another buffered
            --  request (#529), and as far into that page as it is into
            --  its own (#1649).

            To.Current_Params.Buffer_Address :=
              To_System_Address
                (Virtual_Page_To_Address (Shared)
                 + Virtual mod Virtual_Page_Bytes);
         end;

      end if;

      Set_Current_State (To_Process_Id, Ready);

      if Traces (To_Process_Id, Rose.Trace_Flags.Calls)
        or else Traces (From_Process_Id, Rose.Trace_Flags.Calls)
      then
         Debug.Put (From_Process_Id);
         Rose.Boot.Console.Put (" -> ");
         Debug.Put (To_Process_Id);
         Rose.Boot.Console.Put (": sending message");
         Rose.Boot.Console.Put (": cap=");
         Rose.Boot.Console.Put (Natural (To.Current_Params.Cap));
         Rose.Boot.Console.New_Line;
         Rose.Invocation.Trace.Put (To.Current_Params, True);
      end if;

   end Send_Cap;

   ---------------
   -- Send_Exit --
   ---------------

   procedure Send_Exit (Pid : Process_Id) is
      use Rose.Invocation;
      Proc   : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Params : Invocation_Record;
   begin
      Proc.Flags (Exit_Pending) := False;

      Params.Control.Flags := (Send => True,
                               others => False);

      Params.Cap := Mem_Page_Fault_Cap;
      Params.Endpoint := Rose.Interfaces.Processes.Process
        .Exit_Process_Endpoint;
      Params.Identifier := Rose.Objects.Process_Identifier (Proc.Oid);

      Send_Word (Params, 0);

      Send_Cap
        (From_Process_Id => Pid,
         To_Process_Id   => Mem_Process,
         Sender_Cap      => 0,
         Receiver_Cap    => Mem_Page_Fault_Cap,
         Params          => Params);
   end Send_Exit;

   -----------------------
   -- Send_Heap_Request --
   -----------------------

   procedure Send_Heap_Request is
      use Rose.Invocation;
      Amount : constant Rose.Addresses.Physical_Bytes := Heap_Request_Amount;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Heap_Request_Pending := False;

      Params.Control.Flags := (Send   => True,
                               Recv_Words => True,
                               others => False);

      Params.Cap := Mem_Page_Fault_Cap;
      Params.Endpoint :=
        Rose.Interfaces.Processes.Memory.Take_Physical_Memory_Endpoint;
      Params.Identifier := 0;

      Send_Word (Params, Rose.Words.Word (Amount));
      Params.Control.Last_Recv_Word := 1;

      Params.Reply_Cap :=
        New_Cap
          (Mem_Process,
           Rose.Capabilities.Layout.Capability_Layout'
             (Header  => Rose.Capabilities.Layout.Capability_Header'
                (Cap_Type         => Rose.Capabilities.Layout.Kernel_Cap,
                 Single_Use       => True,
                 Endpoint         => 5,
                 others           => <>),
              Payload => 0));

      Rose.Boot.Console.Put ("kernel: expanding heap by ");
      Rose.Boot.Console.Put (Natural (Amount) / 1024);
      Rose.Boot.Console.Put ("K");
      Rose.Boot.Console.New_Line;

      Send_Cap
        (From_Process_Id => 1,
         To_Process_Id   => Mem_Process,
         Sender_Cap      => 0,
         Receiver_Cap    => Mem_Page_Fault_Cap,
         Params          => Params);
   end Send_Heap_Request;

   ---------------------
   -- Send_Held_Reply --
   ---------------------

   procedure Send_Held_Reply (Pid : Process_Id) is
      use type Rose.Words.Word_32;
      P     : Kernel_Process_Entry renames Entry_Of (Pid).all;
      First : Open_Call_Index := Open_Call_Index'First;
      Found : Boolean := False;
   begin
      for Index in Open_Call_Index loop
         if P.Open_Calls (Index).State = Replied
           and then not P.Open_Calls (Index).Paused
           and then (not Found
                     or else P.Open_Calls (Index).Order
                       < P.Open_Calls (First).Order)
         then
            First := Index;
            Found := True;
         end if;
      end loop;

      declare
         Call : Open_Call_Record renames P.Open_Calls (First);
      begin
         P.Current_Params := Call.Reply;
         P.Current_Params.Cap := P.Receive_Cap;
         P.Current_Params.Control.Flags (Rose.Invocation.Reply) := True;
         P.Current_Params.Identifier :=
           Rose.Objects.Capability_Identifier (Call.Number);

         --  The server wrote a writable buffer through its own slot, so
         --  its pages are checked before the reply is written, as for a
         --  call that the process waited on (#716).

         P.Lent_Buffer_Page := Call.Lent_Page;
         P.Lent_Buffer_Pages := Call.Lent_Pages;
         Call.State := Free;
         Call.Lent_Pages := 0;
         Call.Pinned_Pages := 0;
      end;

      P.Received := P.Received + 1;
      Set_Current_State (Pid, Ready);
   end Send_Held_Reply;

   -----------------
   -- Send_Layout --
   -----------------

   function Send_Layout
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Capabilities.Layout.Capability_Layout
   is
   begin
      if Has_Send_Cap (Pid, Index) then
         return Cap_Layout (Pid, Entry_Of (Pid).Endpoints (Index).Send_Cap);
      else
         return Rose.Capabilities.Layout.Endpoint_Capability
           (Entry_Of (Pid).Oid, Index, 0);
      end if;
   end Send_Layout;

   ---------------------
   -- Send_Page_Fault --
   ---------------------

   procedure Send_Page_Fault (Pid : Process_Id) is
      use Rose.Invocation;
      Params : Invocation_Record renames Page_Fault_Params;
   begin
      Params.Control.Flags := (Send => True,
                               others => False);

      Params.Cap := Mem_Page_Fault_Cap;
      Params.Endpoint := Rose.Interfaces.Processes.Memory.Page_Fault_Endpoint;
      Params.Identifier := 0;

      Put_Fault (Params, Pid);

      Send_Cap
        (From_Process_Id => Pid,
         To_Process_Id   => Mem_Process,
         Sender_Cap      => 0,
         Receiver_Cap    => Mem_Page_Fault_Cap,
         Params          => Params);

      --  A fault is a call to mem from the faulting process (ADR 0081,
      --  section 3).

      Serve (Mem_Process, Charging_Account (Pid), Params.Endpoint,
             Caller => Pid, Fault => True);
   end Send_Page_Fault;

   -----------------------
   -- Send_Paused_Reply --
   -----------------------

   procedure Send_Paused_Reply (Pid : Process_Id) is
      P    : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Call : Open_Call_Record renames P.Open_Calls (Paused_Slot (Pid));
   begin
      P.Current_Params := Call.Reply;
      P.Current_Params.Control.Flags (Rose.Invocation.Reply) := True;

      --  The server wrote a writable buffer through its own slot, so its
      --  pages are checked before the reply is written, as for a held
      --  reply (Send_Held_Reply).

      P.Lent_Buffer_Page := Call.Lent_Page;
      P.Lent_Buffer_Pages := Call.Lent_Pages;
      Call.State := Free;
      Call.Paused := False;
      Call.Lent_Pages := 0;
      Call.Pinned_Pages := 0;
      P.Flags (Paused_Wait) := False;
      Set_Current_State (Pid, Ready);
   end Send_Paused_Reply;

   -------------------------
   -- Send_Paused_Signals --
   -------------------------

   procedure Send_Paused_Signals
     (Pid    : Process_Id;
      Status : Rose.Invocation.Invocation_Status)
   is
      use type Rose.Invocation.Invocation_Error;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if Traces (Pid, Rose.Trace_Flags.Calls) then
         Debug.Put (Pid);
         Rose.Boot.Console.Put_Line
           (if Status = Rose.Invocation.Not_Sent
            then ": pausable call withdrawn"
            else ": pausable call paused");
      end if;

      P.Current_Params := Signal_Message (Pid);
      P.Current_Params.Control.Flags (Rose.Invocation.Send) := False;
      P.Current_Params.Control.Flags (Rose.Invocation.Reply) := True;
      Rose.Invocation.Set_Status (P.Current_Params, Status);
      P.Current_Params.Cap := P.Receive_Cap;
      P.Flags (Paused_Wait) := False;
      Set_Current_State (Pid, Ready);
   end Send_Paused_Signals;

   ---------------------------------
   -- Send_Pending_Memory_Request --
   ---------------------------------

   procedure Send_Pending_Memory_Request is
      Pid : Process_Id := Last_Fault_Pid;
   begin
      if Heap_Request_Pending then
         Send_Heap_Request;
         return;
      end if;

      --  Start after the process served last, so that none waits for
      --  ever behind others.

      for Count in 1 .. Last_Pid loop
         Pid := (if Pid >= Last_Pid then 1 else Pid + 1);
         if Entry_Of (Pid).Flags (Fault_Pending) then
            Last_Fault_Pid := Pid;
            Send_Page_Fault (Pid);
            return;
         elsif Entry_Of (Pid).Flags (Exit_Pending)
           and then not Active_Checkpoint
         then
            Last_Fault_Pid := Pid;
            Send_Exit (Pid);
            return;
         end if;
      end loop;
   end Send_Pending_Memory_Request;

   -------------------------
   -- Send_Queued_Message --
   -------------------------

   procedure Send_Queued_Message
     (Process : Process_Id)
   is
      To   : Kernel_Process_Entry renames Entry_Of (Process).all;
   begin
      if Traces (Process, Rose.Trace_Flags.Calls) then
         Debug.Put (Process);
         Rose.Boot.Console.Put (": sending queued message");
         Rose.Boot.Console.Put (": cap=");
         Rose.Boot.Console.Put (Natural (To.Queued_Params.Cap));
         Rose.Boot.Console.Put ("; ep=");
         Rose.Boot.Console.Put (Rose.Words.Word_32 (To.Queued_Endpoint));
         Rose.Boot.Console.Put ("; id=");
         Rose.Boot.Console.Put (Natural (To.Queued_Cap_Id));
         Rose.Boot.Console.New_Line;
         Rose.Invocation.Trace.Put (To.Queued_Params, True);
      end if;

      To.Flags (Message_Queued) := False;

      declare
         Account : constant Rose.Kernel.Accounts.Account_Reference :=
                     To.Queued_Account;
         Caller  : constant Process_Id := To.Queued_From;
      begin
         To.Queued_Account := Rose.Kernel.Accounts.No_Account;

         Send_To_Endpoint
           (From_Process_Id => 1,
            To_Process_Id   => Process,
            Sender_Cap      => To.Queued_Params.Cap,
            Endpoint        => To.Queued_Endpoint,
            Identifier      => To.Queued_Cap_Id,
            Params          => To.Queued_Params,
            Kind            => To.Queued_Kind);

         --  The message comes from the kernel now, but the call is its
         --  caller's, and carries the caller's account (#2364).

         Serve (Process, Account, To.Current_Params.Endpoint, Caller);
      end;

   end Send_Queued_Message;

   ----------------
   -- Send_Reply --
   ----------------

   procedure Send_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Number          : Rose.Objects.Call_Number;
      Params          : Rose.Invocation.Invocation_Record)
   is
      use Rose.Invocation;
      To   : Kernel_Process_Entry renames Entry_Of (To_Process_Id).all;
   begin
      if To_Process_Id = 0 then
         return;
      end if;

      if To.State /= Blocked then
         return;
      end if;

      if not To.Flags (Wait_Reply) then
         return;
      end if;

      --  A reply to an earlier call would arrive as the answer to this
      --  one (#1076).

      if not Is_Current_Call (To_Process_Id, Number) then
         return;
      end if;

      To.Flags (Wait_Reply) := False;

      --  The caller gets at most the caps it asked for, and none if it
      --  asked for none, so that a server cannot fill its cap table with
      --  caps that it never looks at. The server keeps any caps that are
      --  not delivered, as it keeps any words (#895).

      declare
         Wants_Caps  : constant Boolean :=
                         To.Current_Params.Control.Flags (Recv_Caps);
         Last_Wanted : constant Capability_Index :=
                         To.Current_Params.Control.Last_Recv_Cap;
         Reply       : Invocation_Record;
      begin
         Make_Reply (From_Process_Id, To_Process_Id, Params,
                     Wants_Caps, Last_Wanted, Reply);
         To.Current_Params := Reply;
         To.Current_Params.Cap := To.Receive_Cap;
      end;

      Set_Current_State (To_Process_Id, Ready);

   end Send_Reply;

   -----------------
   -- Send_Signal --
   -----------------

   procedure Send_Signal
     (Process : Process_Id;
      Bit     : Signal_Bit)
   is
      use type Rose.Words.Word_32;
   begin
      if Entry_Of (Process).State in Available | Killed then
         return;
      end if;

      --  An ignored named signal is dropped before anything else: no call
      --  is cancelled, no flag or bit is set, and its default action
      --  isn't taken (#1663).

      if Bit in Named_Signal
        and then (Entry_Of (Process).Ignored_Signals and 2 ** Bit) /= 0
      then
         return;
      end if;

      if Bit in Own_Signal or else Handles_Signal (Process, Bit) then

         --  A handled Interrupt cuts short the process's call or receive
         --  first, so that a receive that takes the Signalled message
         --  gets it from Raise_Signal (#1076).

         if Bit = Rose.Signals.Interrupt_Signal then
            Interrupt_Process (Process);
         end if;

         Raise_Signal (Process, Bit);

      elsif Bit in Rose.Signals.Interrupt_Signal
                 | Rose.Signals.Terminate_Signal
      then

         --  The default action ends the process (ADR 0006, section 2).
         --  If it was waiting to send a call, its server mustn't take
         --  the call after it has gone: the exit below leaves it on the
         --  list until mem kills it.

         if Process /= Current_Process_Id then
            Leave_Waiting_Lists (Process);
         end if;

         if Bit = Rose.Signals.Interrupt_Signal then
            Entry_Of (Process).Flags (Ended_By_Interrupt) := True;
         end if;

         Exit_Process (Process);

      elsif Bit = Rose.Signals.Stop_Signal
        and then Process /= Idle_Process_Id
      then

         --  The default action suspends the process (ADR 0006, section
         --  3; #1622). It keeps its state, and goes on from there when
         --  it is continued.

         Set_Suspended (Process, True);
      end if;
   end Send_Signal;

   ------------------
   -- Send_Signals --
   ------------------

   procedure Send_Signals
     (Process : Process_Id)
   is
   begin
      if Traces (Process, Rose.Trace_Flags.Calls) then
         Debug.Put (Process);
         Rose.Boot.Console.Put_Line (": sending signals");
      end if;

      Send_To_Endpoint
        (From_Process_Id => 1,
         To_Process_Id   => Process,
         Sender_Cap      => 0,
         Endpoint        =>
           Find_Endpoint
             (Process, Rose.Interfaces.Processes.Signalled.Signal_Endpoint),
         Identifier      => 0,
         Params          => Signal_Message (Process),
         Kind            => Signals);
   end Send_Signals;

   ----------------------
   -- Send_To_Endpoint --
   ----------------------

   procedure Send_To_Endpoint
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Sender_Cap      : Rose.Capabilities.Capability;
      Endpoint        : Rose.Objects.Endpoint_Index;
      Identifier      : Rose.Objects.Capability_Identifier;
      Params          : Rose.Invocation.Invocation_Record;
      Kind            : Message_Kind := Call)
   is
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      To   : Kernel_Process_Entry renames Entry_Of (To_Process_Id).all;
   begin
      if Kind = Call then
         Checkpoint_Waits.Called (From_Process_Id, To_Process_Id);
      end if;

      if (Traces (To_Process_Id, Rose.Trace_Flags.Events)
          or else Traces (From_Process_Id, Rose.Trace_Flags.Events))
        and then Endpoint /= 0
        and then Endpoint = To.Command_Endpoint
      then
         Debug.Put (To_Process_Id);
         Rose.Boot.Console.Put (": trace: launch call received from ");
         Debug.Put (From_Process_Id);
         Rose.Boot.Console.New_Line;
      end if;

      if Endpoint in To.Endpoints'Range
        and then To.Endpoints (Endpoint).Endpoint /= 0
      then
         declare
            Send_Params : constant Rose.Invocation.Invocation_Record :=
                            (Params with delta
                               Endpoint   => To.Endpoints (Endpoint).Endpoint,
                               Identifier => Identifier);

            Call_Account : constant Rose.Kernel.Accounts.Account_Reference :=
                             (if Kind = Call
                                and then From_Process_Id /= 1
                                and then not Rose.Capabilities.Is_Null
                                  (Params.Reply_Cap)
                              then Charging_Account (From_Process_Id)
                              else Rose.Kernel.Accounts.No_Account);
            --  A call with a reply cap carries its caller's account; a send
            --  without a reply carries none (ADR 0081, section 3). A
            --  message from the kernel carries none either, but a queued
            --  call keeps its account for Send_Queued_Message.

            procedure Queue_Message;
            --  Keep the message until the process next receives.

            -------------------
            -- Queue_Message --
            -------------------

            procedure Queue_Message is
            begin
               --  A second timeout for the same endpoint takes the place
               --  of the first, and nothing is lost: the timer server
               --  fires every timer that is due, so one is enough
               --  (#1014). Signals never wait here, since they stay in
               --  the process's Signals until it receives, and nor do
               --  interrupts, which wait with their handlers: a process's
               --  handlers share an endpoint, so one line's interrupt
               --  would take the place of another's (#2016).

               if To.Flags (Message_Queued)
                 and then not (Kind = Timeout
                               and then To.Queued_Kind = Kind
                               and then To.Queued_Endpoint = Endpoint)
               then
                  Put_Lost_Message (To_Process_Id, Kind, Endpoint);
               end if;

               To.Queued_Params := Send_Params;
               To.Queued_Endpoint := Endpoint;
               To.Queued_Cap_Id := Identifier;
               To.Queued_Kind := Kind;
               To.Queued_From := From_Process_Id;
               To.Queued_Account := Call_Account;
               To.Flags (Message_Queued) := True;

               if Traces (To_Process_Id, Rose.Trace_Flags.Calls)
                 or else Traces (From_Process_Id, Rose.Trace_Flags.Calls)
               then
                  Debug.Put (To_Process_Id);
                  Rose.Boot.Console.Put_Line (": message queued");
                  Rose.Invocation.Trace.Put (To.Queued_Params, True);
               end if;
            end Queue_Message;

         begin
            case Current_State (To_Process_Id) is
               when Blocked =>

                  --  A process that is waiting for the reply to a call
                  --  would get the message as the result of its call, and
                  --  the reply when it arrives as a message: a timeout
                  --  that arrives while a process waits for a server
                  --  would do this.  So the message waits for its next
                  --  receive (Takes_Message_Now).

                  if not Takes_Message_Now (To_Process_Id) then
                     Queue_Message;
                  else
                     To.Received := To.Received + 1;
                     Send_Cap (From_Process_Id, To_Process_Id,
                               Sender_Cap, Sender_Cap, Send_Params);
                     Serve (To_Process_Id, Call_Account,
                            Send_Params.Endpoint, From_Process_Id);

                     --  An open call goes on once its receiver has it
                     --  (#1068).

                     if Kind = Call
                       and then From_Process_Id in 1 .. Last_Pid
                       and then Entry_Of (From_Process_Id).Flags
                                  (Sending_Open_Call)
                     then
                        Open_Call_Sent (From_Process_Id);
                     end if;
                  end if;
               when Available | Faulted | Killed =>
                  Debug.Put (From_Process_Id);
                  Rose.Boot.Console.Put ("->");
                  Debug.Put (To_Process_Id);
                  Rose.Boot.Console.Put (": to cannot accept messages");
                  Rose.Boot.Console.New_Line;
               when Starting | Ready | Running | Interrupted =>
                  Queue_Message;
            end case;
         end;
         return;
      else
         Rose.Boot.Console.Put ("bad endpoint: ");
         Rose.Boot.Console.Put (Rose.Words.Word_32 (Endpoint));
         Rose.Boot.Console.New_Line;
      end if;
   end Send_To_Endpoint;

   ------------------
   -- Sending_Slot --
   ------------------

   function Sending_Slot (Pid : Process_Id) return Open_Call_Index is
   begin
      for Index in Open_Call_Index loop
         if Entry_Of (Pid).Open_Calls (Index).State = Sending then
            return Index;
         end if;
      end loop;

      --  The precondition says that there is one.

      return Open_Call_Index'First;
   end Sending_Slot;

   -----------
   -- Serve --
   -----------

   procedure Serve
     (Pid      : Process_Id;
      Account  : Rose.Kernel.Accounts.Account_Reference;
      Endpoint : Rose.Objects.Endpoint_Id;
      Caller   : Process_Id := Null_Process_Id;
      Fault    : Boolean := False)
   is
      use type Rose.Kernel.Accounts.Account_Reference;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin

      --  A server replies, or receives again, before the switch away
      --  from it, so its cycles until now are charged first: they were
      --  spent on what it served until now (#2413).

      if Pid = Current_Process_Id then
         Rose.Kernel.Processes.Queue.Charge_Running;
      end if;

      Rose.Kernel.Accounts.Trace_End
        (P.Serving_Account, Rose.Words.Word (Pid));

      P.Serving_Account := Account;
      P.Serving_Endpoint :=
        (if Account = Rose.Kernel.Accounts.No_Account then 0 else Endpoint);

      --  A process that it creates while it serves the call is traced as
      --  the caller's children are (ADR 0083, section 1).

      P.Serving_Trace :=
        (if Caller /= Null_Process_Id and then Is_Valid_Process_Id (Caller)
         then Child_Trace (Caller)
         else 0);

      Rose.Kernel.Accounts.Trace_Serve
        (Account  => Account,
         Server   => Rose.Words.Word (Pid),
         Caller   => Rose.Words.Word (Caller),
         Endpoint => Endpoint,
         Fault    => Fault);
   end Serve;

   -------------
   -- Set_Cap --
   -------------

   procedure Set_Cap
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
   is
   begin
      declare
         Old : constant Rose.Capabilities.Layout.Capability_Layout :=
                 Cap_Tables.Layout (Entry_Of (Pid).Caps, Cap);
         Held : constant Boolean :=
                  Cap_Tables.Is_Active (Entry_Of (Pid).Caps, Cap);
      begin
         Cap_Tables.Set (Entry_Of (Pid).Caps, Cap, Layout);

         if Held then
            Add_Reference (Layout);
            Drop_Reference (Old);
         end if;
      end;
   end Set_Cap;

   ----------------
   -- Set_Cap_Id --
   ----------------

   procedure Set_Cap_Id
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Cap_Id : Rose.Objects.Capability_Identifier)
   is
   begin
      Cap_Tables.Set_Identifier (Entry_Of (Pid).Caps, Cap, Cap_Id);
   end Set_Cap_Id;

   ------------------------
   -- Set_Checked_Record --
   ------------------------

   procedure Set_Checked_Record
     (Pid     : Process_Id;
      Address : Rose.Addresses.Virtual_Address)
   is
   begin
      Checked_Of (Pid).all :=
        (Address => Address,
         Changes => Rose.Kernel.Page_Table.Changes,
         Valid   => True);
   end Set_Checked_Record;

   --------------------------
   -- Set_Command_Endpoint --
   --------------------------

   procedure Set_Command_Endpoint
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
   is
   begin
      Entry_Of (Pid).Command_Endpoint := Endpoint;
   end Set_Command_Endpoint;

   ----------------------------
   -- Set_Current_Invocation --
   ----------------------------

   procedure Set_Current_Invocation
     (Invocation : Rose.Invocation.Invocation_Record)
   is
   begin
      Current_Process.Current_Params := Invocation;
   end Set_Current_Invocation;

   -----------------------
   -- Set_Current_State --
   -----------------------

   procedure Set_Current_State
     (Pid : Process_Id;
      State   : Process_State)
   is
      Current_Process : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if Current_Process.State = State then
         return;
      end if;

      if Log_State_Changes then
         Debug.Put (Pid);
         Rose.Boot.Console.Put (": state: ");
         Rose.Boot.Console.Put
           (case Current_Process.State is
               when Ready       => "ready",
               when Starting    => "starting",
               when Blocked     => "blocked",
               when Interrupted => "interrupted",
               when Available   => "available",
               when Running     => "running",
               when Faulted     => "faulted",
               when Killed      => "killed");
         Rose.Boot.Console.Put (" -> ");
         Rose.Boot.Console.Put
           (case State is
               when Ready       => "ready",
               when Starting    => "starting",
               when Blocked     => "blocked",
               when Interrupted => "interrupted",
               when Available   => "available",
               when Running     => "running",
               when Faulted     => "faulted",
               when Killed      => "killed");
         Rose.Boot.Console.New_Line;
      end if;

      if Current_Process.State = Killed then
         null;
      else
         --  A reply held for a page of the invocation record stays
         --  until the process resumes (#715).
         --
         --  During a checkpoint, a reply to a persistent process is not
         --  held. Check_Reply_Record has the record's pages copied before
         --  the reply is written, so the checkpoint still saves the call,
         --  not the reply (ADR 0030, section 2; #543).

         Current_Process.Flags (Invoke_Reply) :=
           (Current_Process.State = Blocked and then State = Ready)
           or else Current_Process.Flags (Reply_Fault);
         Current_Process.Flags (Interrupt_Resume) :=
           Current_Process.State = Interrupted and then State = Ready
           and then not Current_Process.Flags (Call_Restart)
           and then not Current_Process.Flags (Reply_Fault);
         if State = Ready then
            Current_Process.Flags (Call_Restart) := False;
            Current_Process.Flags (Reply_Fault) := False;
         end if;

         Current_Process.State := State;
      end if;

   end Set_Current_State;

   --------------------------
   -- Set_Process_Handlers --
   --------------------------

   procedure Set_Process_Handlers
     (On_Launch     : Rose.Capabilities.Capability;
      On_Page_Fault : Rose.Capabilities.Capability)
   is
   begin
      Mem_Process := Current_Process_Id;
      Mem_Launch_Cap := On_Launch;
      Mem_Page_Fault_Cap := On_Page_Fault;
      Rose.Kernel.Interrupts.Set_Handler
        (Interrupt => Rose.Arch.Interrupts.Page_Fault,
         Handler   => Handle_Page_Fault'Access);

   end Set_Process_Handlers;

   ---------------------
   -- Set_Receive_Cap --
   ---------------------

   procedure Set_Receive_Cap
     (Pid         : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index;
      Receive_Cap : Rose.Capabilities.Capability)
   is
      Current_Process : Kernel_Process_Entry renames
                          Entry_Of (Pid).all;
   begin
      --  The kernel has no range checks, and an index outside the array
      --  writes into the fields around it (#861).

      if Endpoint in Registered_Endpoint_Index then
         Current_Process.Endpoints (Endpoint).Receive_Cap := Receive_Cap;
      end if;
   end Set_Receive_Cap;

   -------------------
   -- Set_Suspended --
   -------------------

   procedure Set_Suspended
     (Process   : Process_Id;
      Suspended : Boolean)
   is
   begin
      Entry_Of (Process).Flags (Processes.Suspended) := Suspended;
   end Set_Suspended;

   ---------------------
   -- Set_Trace_Flags --
   ---------------------

   procedure Set_Trace_Flags
     (Process : Process_Id;
      Flags   : Rose.Words.Word)
   is
      use type Rose.Words.Word;
   begin
      Entry_Of (Process).Trace_Flags :=
        Rose.Words.Word_8 (Flags and Rose.Trace_Flags.All_Flags);
   end Set_Trace_Flags;

   -----------------
   -- Share_Pages --
   -----------------

   procedure Share_Pages
     (From_Process : Rose.Kernel.Processes.Process_Id;
      To_Process   : Rose.Kernel.Processes.Process_Id;
      Address      : Rose.Addresses.Virtual_Page_Address;
      Count        : Positive;
      Start        : Shared_Page_Index;
      Writable     : Boolean;
      Shared       : out Rose.Addresses.Virtual_Page_Address)
   is
      use Rose.Words;
      P     : constant Kernel_Process_Access := Entry_Of (To_Process);
   begin
      Shared := P.Shared_Pages (1).Page + Virtual_Page_Address (Start) - 1;

      for Offset in 0 .. Count - 1 loop
         declare
            Slot          : constant Shared_Page_Index :=
                              Start + Shared_Page_Count (Offset);
            From_Page     : constant Virtual_Page_Address :=
                              Address + Virtual_Page_Address (Offset);
            Virtual_Page  : constant Virtual_Page_Address :=
                              Shared + Virtual_Page_Address (Offset);
            Physical_Page : constant Physical_Page_Address :=
                              Mapped_Physical_Page
                                (Pid          => From_Process,
                                 Virtual_Page => From_Page);
         begin
            P.Shared_Pages (Slot) := Shared_Page_Record'
              (Page   => Virtual_Page,
               Pid    => From_Process,
               Call   => Entry_Of (From_Process).Call_Number,
               others => <>);

            Map_Page
              (Pid           => To_Process,
               Virtual_Page  => Virtual_Page,
               Physical_Page => Physical_Page,
               Readable      => True,
               Writable      => Writable,
               Executable    => False,
               User          => True);

            if Log_Shared_Buffers
              or else (Traces (From_Process, Rose.Trace_Flags.Calls)
                       and then Traces (To_Process, Rose.Trace_Flags.Calls))
            then
               Debug.Put (From_Process);
               Rose.Boot.Console.Put (": share page with ");
               Debug.Put (To_Process);
               Rose.Boot.Console.New_Line;

               Rose.Boot.Console.Put (" from ");
               Rose.Boot.Console.Put (Rose.Words.Word (From_Page) * 4096);
               Rose.Boot.Console.Put (" [");
               Rose.Boot.Console.Put
                 (Rose.Words.Word (Physical_Page) * 4096);
               Rose.Boot.Console.Put ("] to ");
               Rose.Boot.Console.Put (Rose.Words.Word (Virtual_Page) * 4096);
               Rose.Boot.Console.New_Line;
            end if;
         end;
      end loop;
   end Share_Pages;

   ------------------
   -- Show_Address --
   ------------------

   procedure Show_Address
     (Addr : Rose.Words.Word)
   is
   begin
      Rose.Boot.Console.Put ("Address: ");
      Rose.Boot.Console.Put (Addr);
      Rose.Boot.Console.New_Line;
   end Show_Address;

   --------------------
   -- Signal_Message --
   --------------------

   function Signal_Message
     (Process : Process_Id)
      return Rose.Invocation.Invocation_Record
   is
      use Rose.Invocation;
      use type Rose.Words.Word_32;
      To     : Kernel_Process_Entry renames Entry_Of (Process).all;
      Params : Invocation_Record :=
                 Invocation_Record'
                   (Control =>
                      Control_Word'
                        (Flags  => (Send       => True,
                                    Send_Words => True,
                                    others     => False),
                         others => <>),
                    others  => <>);
   begin
      Params.Data (0) := Rose.Words.Word (To.Signals);
      Params.Control.Last_Sent_Word := 0;

      --  The Restored bit names the reply caps that the restore deleted,
      --  so that Rose.Server forgets the deferred calls they belonged to
      --  before any new call can be given one of those numbers (#1114).

      if (To.Signals and 2 ** Rose.Signals.Restored_Signal) /= 0 then
         for I in 1 .. To.Orphan_Reply_Count loop
            Params.Data (Parameter_Word_Index (I)) :=
              Rose.Words.Word (To.Orphan_Replies (I));
         end loop;
         Params.Control.Last_Sent_Word :=
           Parameter_Word_Index (To.Orphan_Reply_Count);
         To.Orphan_Reply_Count := 0;
      end if;

      To.Signals := 0;
      return Params;
   end Signal_Message;

   ----------------
   -- Start_Call --
   ----------------

   procedure Start_Call
     (Pid    : Process_Id;
      Number : out Rose.Objects.Call_Number)
   is
      use type Rose.Objects.Call_Number;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      P.Call_Number := P.Call_Number + 1;
      Number := P.Call_Number;
   end Start_Call;

   ----------------------
   -- Start_Invocation --
   ----------------------

   procedure Start_Invocation (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      P.Invocations := P.Invocations + 1;
      Rose.Kernel.Accounts.Count_Call (P.Account);

      --  Receive sets both again if this invocation receives. Until then
      --  the process's state may say Blocked, and its last receive cap is
      --  still there, but it isn't receiving: a message or signal sent to
      --  it now would be lost under this invocation's reply (#1229).

      P.Current_Params.Cap := Rose.Capabilities.Null_Capability;
      P.Flags (Receive_Any) := False;
   end Start_Invocation;

   ---------------------
   -- Start_Open_Call --
   ---------------------

   procedure Start_Open_Call
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record;
      Number : out Rose.Objects.Call_Number)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Start_Call (Pid, Number);
      for Call of P.Open_Calls loop
         if Call.State = Free then
            Call.State := Sending;
            Call.Number := Number;
            Call.Wants_Caps :=
              Params.Control.Flags (Rose.Invocation.Recv_Caps);
            Call.Last_Wanted := Params.Control.Last_Recv_Cap;
            Call.Lent_Pages := 0;
            Call.Pinned_Pages := 0;
            Call.Paused := False;
            P.Flags (Sending_Open_Call) := True;
            return;
         end if;
      end loop;
   end Start_Open_Call;

   -------------------
   -- Start_Process --
   -------------------

   procedure Start_Process
     (Process : Process_Id;
      Address : Rose.Words.Word)
   is
      Proc : constant Kernel_Process_Access :=
               Entry_Of (Process);
   begin
      Proc.Stack :=
        Rose.Kernel.Arch.Process_Stack_Frame
          (Start_IP => Address);
      Set_Current_State (Process, Ready);
      Rose.Kernel.Processes.Queue.Queue_Process (Process);
   end Start_Process;

   -------------------
   -- Stop_Charging --
   -------------------

   procedure Stop_Charging (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if P.Charging then
         P.Account := P.Charged_Before;
         P.Charged_Before := Rose.Kernel.Accounts.No_Account;
         P.Charging := False;
      end if;
   end Stop_Charging;

   ------------------
   -- Stop_Serving --
   ------------------

   procedure Stop_Serving (Pid : Process_Id) is
   begin
      Serve (Pid, Rose.Kernel.Accounts.No_Account, 0);
   end Stop_Serving;

   --------------------
   -- Swap_Processes --
   --------------------

   procedure Swap_Processes
     (Old_Pid : Process_Id;
      New_Pid : Process_Id;
      Success : out Boolean)
   is
      use Rose.Capabilities.Layout;
      use type Rose.Capabilities.Capability;
      use type Rose.Objects.Capability_Identifier;
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Rescinded_Count;
      use type Rose.Words.Word_32;

      Old_Entry : Kernel_Process_Entry renames Entry_Of (Old_Pid).all;
      New_Entry : Kernel_Process_Entry renames Entry_Of (New_Pid).all;
      Old_Oid   : constant Rose.Objects.Object_Id := Old_Entry.Oid;
      New_Oid   : constant Rose.Objects.Object_Id := New_Entry.Oid;

      Map    : array (Registered_Endpoint_Index)
        of Rose.Objects.Endpoint_Index := (others => 0);
      --  Where each of New_Pid's endpoints goes in its new table.

      Source : array (Registered_Endpoint_Index)
        of Rose.Objects.Endpoint_Index := (others => 0);
      --  Which of New_Pid's endpoints each index of the new table holds.

      Table  : Registered_Endpoint_Array;
      --  New_Pid's new endpoint table: Old_Pid's endpoints at their own
      --  indices, then those that only New_Pid has, in the free ones.

      Needed : Natural := 0;
      --  The caps New_Pid needs: one for each reply cap of a call that
      --  waits for Old_Pid, and one for each of Old_Pid's endpoint caps
      --  where New_Pid has none.

      function Old_Has (Index : Rose.Objects.Endpoint_Index) return Boolean
      is (Old_Entry.Endpoints (Index).Endpoint /= 0
          and then Old_Entry.Endpoints (Index).Send_Cap
            /= Rose.Capabilities.Null_Capability);
      --  True if Index is one of Old_Pid's endpoints, with a send cap that
      --  the calls through its clients' caps are checked against.

      procedure Fail (Reason : String);

      function Mem_Identifier
        (Oid : Rose.Objects.Object_Id)
         return Rose.Objects.Capability_Identifier;
      --  Rose.Objects.Process_Identifier (Oid): the object id itself,
      --  which fits, since a process's object id is at most 32 bits
      --  (#1228).

      ----------
      -- Fail --
      ----------

      procedure Fail (Reason : String) is
      begin
         Debug.Put (Old_Pid);
         Rose.Boot.Console.Put (" -> ");
         Debug.Put (New_Pid);
         Rose.Boot.Console.Put (": cannot swap: ");
         Rose.Boot.Console.Put_Line (Reason);
         Success := False;
      end Fail;

      --------------------
      -- Mem_Identifier --
      --------------------

      function Mem_Identifier
        (Oid : Rose.Objects.Object_Id)
         return Rose.Objects.Capability_Identifier
      is (Rose.Objects.Capability_Identifier (Oid and 16#FFFF_FFFF#));

   begin
      Success := False;

      if Old_Pid = New_Pid
        or else not Handover_Of (Old_Pid).Held
        or else Handover_Of (Old_Pid).Retired
        or else Handover_Of (New_Pid).Held
        or else Handover_Of (New_Pid).Retired
      then
         Fail ("not a handover");
         return;
      end if;

      if Current_Activity (Old_Pid) in Calling | Pausing
        or else Current_Activity (New_Pid) in Calling | Pausing
      then

         --  The reply to the call would go to the other process, which
         --  has its object id by then.

         Fail ("a process is in a call");
         return;
      end if;

      if Old_Entry.State = Interrupted
        or else New_Entry.State = Interrupted
      then

         --  The process waits for mem to resume it after a fault. Mem
         --  knows a process by its object id, so its resume would reach
         --  the other process, which has that object id by then, and
         --  this one would wait for ever (#2116).

         Fail ("a process waits for mem to answer a fault");
         return;
      end if;

      if Old_Entry.Flags (Message_Queued) then
         Fail ("a message is queued");
         return;
      end if;

      --  The buffers of Old_Pid's deferred calls move to New_Pid's slots
      --  of the same index (#878), which have to be free. New_Pid's only
      --  call so far was its launch, which it has answered.

      for Slot in Shared_Page_Index loop
         if (Old_Entry.Shared_Pages (Slot).Pid /= Null_Process_Id
             or else Old_Entry.Shared_Pages (Slot).Held)
           and then (New_Entry.Shared_Pages (Slot).Pid /= Null_Process_Id
                     or else New_Entry.Shared_Pages (Slot).Held)
         then
            Fail ("the new process's shared slots are in use");
            return;
         end if;
      end loop;

      for I in Registered_Endpoint_Index loop
         if Old_Entry.Endpoints (I).Endpoint /= 0 then
            declare
               J : constant Rose.Objects.Endpoint_Index :=
                     Find_Endpoint (New_Pid, Old_Entry.Endpoints (I).Endpoint);
            begin
               if J = 0 then
                  Rose.Boot.Console.Put ("swap: missing endpoint ");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_32
                       (Old_Entry.Endpoints (I).Endpoint / 2 ** 32));
                  Rose.Boot.Console.Put ("_");
                  Rose.Boot.Console.Put
                    (Rose.Words.Word_32
                       (Old_Entry.Endpoints (I).Endpoint mod 2 ** 32));
                  Rose.Boot.Console.New_Line;
                  Fail ("the new process lacks an endpoint");
                  return;
               end if;
               Table (I).Endpoint := Old_Entry.Endpoints (I).Endpoint;
               Map (J) := I;
               Source (I) := J;
            end;
         end if;
      end loop;

      for J in Registered_Endpoint_Index loop
         if New_Entry.Endpoints (J).Endpoint /= 0 and then Map (J) = 0 then
            declare
               K : Rose.Objects.Endpoint_Index := 0;
            begin
               for I in Registered_Endpoint_Index loop
                  if Table (I).Endpoint = 0 then
                     K := I;
                     exit;
                  end if;
               end loop;

               if K = 0 then
                  Fail ("no room for the new process's endpoints");
                  return;
               end if;

               Table (K).Endpoint := New_Entry.Endpoints (J).Endpoint;
               Map (J) := K;
               Source (K) := J;
            end;
         end if;
      end loop;

      declare
         It : Kernel_Process_Access := Old_Entry.Waiting_First;
      begin
         while It /= null loop
            if It.Current_Params.Control.Flags
              (Rose.Invocation.Create_Reply_Cap)
            then
               Needed := Needed + 1;
            end if;
            It := It.Waiting_Next;
         end loop;
      end;

      for I in Registered_Endpoint_Index loop
         if Old_Has (I)
           and then not Has_Send_Cap (New_Pid, Source (I))
         then
            Needed := Needed + 1;
         end if;
      end loop;

      --  One for each interrupt that Old_Pid handles (#1094).

      declare
         procedure Count
           (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
            Object    : Rose.Objects.Object_Id;
            Cap       : Rose.Capabilities.Capability);

         -----------
         -- Count --
         -----------

         procedure Count
           (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
            Object    : Rose.Objects.Object_Id;
            Cap       : Rose.Capabilities.Capability)
         is
            pragma Unreferenced (Interrupt, Cap);
         begin
            if Object = Old_Oid then
               Needed := Needed + 1;
            end if;
         end Count;

      begin
         Rose.Kernel.Interrupts.Iterate_Cap_Handlers (Count'Access);
      end;

      --  Old_Pid's member sets go to New_Pid with its endpoints (ADR
      --  0075, section 2), so New_Pid needs a member page if Old_Pid has
      --  one. One that the swap then fails to finish leaves New_Pid with
      --  a page of empty sets, which is harmless.

      if Old_Entry.Member_Page /= 0 and then New_Entry.Member_Page = 0 then
         if Rose.Kernel.Heap.Available_Heap < Physical_Page_Bytes then
            Expand_Heap (128 * 1024);
            Fail ("no heap for a member page");
            return;
         end if;

         New_Entry.Member_Page := Rose.Kernel.Heap.Allocate_Page;

         declare
            Page : Rose.Checkpoints.Member_Page
              with Import,
              Address => Rose.Kernel.Heap.Page_Address (New_Entry.Member_Page);
         begin
            Page.Magic := Rose.Checkpoints.Member_Page_Magic;
         end;
      end if;

      declare
         Spare      : Rose.Capabilities.Capability_Array (1 .. Needed);
         Next_Spare : Positive := 1;

         New_Send   : array (Registered_Endpoint_Index)
           of Capability_Layout;
         New_Has    : array (Registered_Endpoint_Index) of Boolean;
         --  The layouts of New_Pid's endpoint caps before they change, and
         --  whether it still has each (Has_Send_Cap), which it can't tell
         --  once its caps name Old_Oid.

         function Take_Spare return Rose.Capabilities.Capability;

         ----------------
         -- Take_Spare --
         ----------------

         function Take_Spare return Rose.Capabilities.Capability is
         begin
            Next_Spare := Next_Spare + 1;
            return Spare (Next_Spare - 1);
         end Take_Spare;

      begin
         if Needed > 0 then
            Create_Caps (New_Pid, Spare);
            if Spare (1) = Rose.Capabilities.Null_Capability then
               Fail ("the new process is out of caps");
               return;
            end if;
         end if;

         --  Nothing fails from here on.

         for J in Registered_Endpoint_Index loop
            New_Send (J) := Send_Layout (New_Pid, J);
            New_Has (J) := Has_Send_Cap (New_Pid, J);
         end loop;

         --  New_Pid's caps to its own endpoints follow them to their new
         --  indices, and name the object id that it takes. An endpoint
         --  cap to one of Old_Pid's endpoints takes the count of
         --  Old_Pid's, so that its clients' caps stay valid, unless it was
         --  rescinded already.

         for Cap in 1 .. Cap_Tables.Last_Cap (New_Entry.Caps) loop
            if Cap_Tables.Is_Active (New_Entry.Caps, Cap) then
               declare
                  Layout : Capability_Layout := Cap_Layout (New_Pid, Cap);
                  J      : constant Rose.Objects.Endpoint_Index :=
                             Layout.Header.Endpoint;
               begin
                  if Object_Of (Layout) = New_Oid
                    and then (Layout.Header.Cap_Type = Endpoint_Cap
                              or else Layout.Header.Cap_Type = Receive_Cap)
                  then
                     if J in Registered_Endpoint_Index
                       and then Map (J) /= 0
                     then
                        if Layout.Header.Cap_Type = Endpoint_Cap
                          and then Old_Has (Map (J))
                        then
                           declare
                              Old_Send : constant Capability_Layout :=
                                Send_Layout (Old_Pid, Map (J));
                           begin
                              Layout.Header.Rescinded_Count :=
                                (if Cap_Tables.Same_Count
                                   (Layout, New_Send (J))
                                 then Old_Send.Header.Rescinded_Count
                                 else Old_Send.Header.Rescinded_Count + 1);
                           end;
                        end if;
                        Layout.Header.Endpoint := Map (J);
                     end if;
                     Layout.Payload :=
                       Process_Payload (Old_Oid, Identifier_Of (Layout));
                     Set_Cap (New_Pid, Cap, Layout);

                  --  New_Pid's signal caps name its object id too, and
                  --  follow it to the one that it takes, or the signals
                  --  that it asked for, such as a timer's, would go to
                  --  Old_Pid once its caps are rebuilt from the object id,
                  --  as after a restore (#1262).

                  elsif Layout.Header.Cap_Type = Process_Cap
                    and then Layout.Header.Endpoint
                      = Rose.Kernel.Capabilities.Processes
                          .Signal_Process_Endpoint
                    and then Object_Of (Layout) = New_Oid
                  then
                     Layout.Payload :=
                       Process_Payload (Old_Oid, Identifier_Of (Layout));
                     Set_Cap (New_Pid, Cap, Layout);

                  --  Mem's caps for a process have an identifier from the
                  --  process's object id (#616). New_Pid's, which mem made
                  --  at its launch, follow it to the object id that it
                  --  takes, as mem's records of the two do (#866).

                  elsif Mem_Process /= Null_Process_Id
                    and then Layout.Header.Cap_Type = Endpoint_Cap
                    and then Object_Of (Layout)
                      = Entry_Of (Mem_Process).Oid
                    and then Identifier_Of (Layout) = Mem_Identifier (New_Oid)
                  then
                     Layout :=
                       With_Identifier (Layout, Mem_Identifier (Old_Oid));
                     Set_Cap (New_Pid, Cap, Layout);
                  end if;
               end;
            end if;
         end loop;

         for I in Registered_Endpoint_Index loop
            if Table (I).Endpoint /= 0 then
               declare
                  J : constant Rose.Objects.Endpoint_Index := Source (I);
               begin
                  Table (I).Receive_Cap := New_Entry.Endpoints (J).Receive_Cap;
                  Table (I).Send_Cap :=
                    (if New_Has (J)
                     then New_Entry.Endpoints (J).Send_Cap
                     else Rose.Capabilities.Null_Capability);

                  if Old_Has (I) then
                     if Table (I).Send_Cap = Rose.Capabilities.Null_Capability
                     then
                        Table (I).Send_Cap := Take_Spare;
                     end if;
                     Set_Cap
                       (New_Pid, Table (I).Send_Cap,
                        Send_Layout (Old_Pid, I));
                  end if;
               end;
            end if;
         end loop;

         if New_Entry.Command_Endpoint in Registered_Endpoint_Index then
            New_Entry.Command_Endpoint := Map (New_Entry.Command_Endpoint);
         end if;

         --  The member sets follow the endpoints: each entry of the new
         --  table has Old_Pid's set at the same index, with New_Pid's own
         --  set for the endpoint it came from, moved to the new indices.
         --  A new version can add members, and never takes any away.

         if New_Entry.Member_Page /= 0 then
            declare
               use Rose.Checkpoints;
               New_Page : Member_Page
                 with Import,
                 Address =>
                   Rose.Kernel.Heap.Page_Address (New_Entry.Member_Page);
               Sets     : Member_Set_Array renames Swap_Member_Sets;
            begin
               Sets := (others => (others => False));
               if Old_Entry.Member_Page /= 0 then
                  declare
                     Old_Page : Member_Page
                       with Import,
                       Address =>
                         Rose.Kernel.Heap.Page_Address
                           (Old_Entry.Member_Page);
                  begin
                     for I in Registered_Endpoint_Index loop
                        if Table (I).Endpoint /= 0 then
                           Sets (Positive (I)) := Old_Page.Sets (Positive (I));
                        end if;
                     end loop;
                  end;
               end if;

               for I in Registered_Endpoint_Index loop
                  if Table (I).Endpoint /= 0 and then Source (I) /= 0 then
                     for J in Registered_Endpoint_Index loop
                        if New_Page.Sets (Positive (Source (I))) (Positive (J))
                          and then Map (J) /= 0
                        then
                           Sets (Positive (I)) (Positive (Map (J))) := True;
                        end if;
                     end loop;
                  end if;
               end loop;

               New_Page.Sets := Sets;
            end;
         end if;

         New_Entry.Endpoints := Table;

         --  Calls that wait for New_Pid were made to its launch-time
         --  object id, which Old_Pid takes, and fail as calls to Old_Pid
         --  will. Those that wait for Old_Pid wait for New_Pid, with their
         --  reply caps in its table.

         declare
            It : Kernel_Process_Access := New_Entry.Waiting_First;
         begin
            New_Entry.Waiting_First := null;
            while It /= null loop
               declare
                  Sender : constant Kernel_Process_Access := It;
               begin
                  It := It.Waiting_Next;
                  Sender.Waiting_Next := null;
                  if Sender.Current_Params.Control.Flags
                    (Rose.Invocation.Create_Reply_Cap)
                  then
                     Delete_Cap (New_Pid, Sender.Current_Params.Reply_Cap);
                  end if;
                  Wake_With_Error (Sender.Pid, Rose.Invocation.Closed);
               end;
            end loop;
         end;

         New_Entry.Waiting_First := Old_Entry.Waiting_First;
         Old_Entry.Waiting_First := null;

         declare
            It : Kernel_Process_Access := New_Entry.Waiting_First;
         begin
            while It /= null loop
               if It.Current_Params.Control.Flags
                 (Rose.Invocation.Create_Reply_Cap)
               then
                  declare
                     Reply_Cap : constant Rose.Capabilities.Capability :=
                                   It.Current_Params.Reply_Cap;
                     New_Cap   : constant Rose.Capabilities.Capability :=
                                   Take_Spare;
                  begin
                     Set_Cap (New_Pid, New_Cap,
                              Cap_Layout (Old_Pid, Reply_Cap));
                     Delete_Cap (Old_Pid, Reply_Cap);
                     It.Current_Params.Reply_Cap := New_Cap;
                  end;
               end if;
               It := It.Waiting_Next;
            end loop;
         end;

         --  An interrupt that Old_Pid handles names its object id, which
         --  New_Pid takes, and one of its caps, which New_Pid gets a copy
         --  of. The cap names an endpoint of Old_Pid's at the index that
         --  New_Pid now has it at, so the copy is right as it is. New_Pid
         --  can't register the interrupt itself: it has a handler (#1094).

         declare
            function Move
              (Cap : Rose.Capabilities.Capability)
               return Rose.Capabilities.Capability;

            ----------
            -- Move --
            ----------

            function Move
              (Cap : Rose.Capabilities.Capability)
               return Rose.Capabilities.Capability
            is
               New_Cap : constant Rose.Capabilities.Capability :=
                           Take_Spare;
            begin
               Set_Cap (New_Pid, New_Cap, Cap_Layout (Old_Pid, Cap));
               return New_Cap;
            end Move;

         begin
            Rose.Kernel.Interrupts.Move_Cap_Handlers (Old_Oid, Move'Access);
         end;
      end;

      --  Each buffer that Old_Pid maps for a call it hasn't answered is
      --  mapped at the same page in New_Pid, which answers the call now,
      --  and the slot there is recorded against the same caller. Every
      --  process's slots are at the same pages, so the buffer address in
      --  the call's record is right in New_Pid too. A held slot (#1076)
      --  maps the process's own page, which New_Pid's slot does already,
      --  and moves with the reply cap that will free it (ADR 0032, #878).

      for Slot in Shared_Page_Index loop
         declare
            Rec : constant Shared_Page_Record :=
                    Old_Entry.Shared_Pages (Slot);
            Page : constant Virtual_Page_Address :=
                     New_Entry.Page_Ranges (Invocation_Range_Index).Base
                     + Virtual_Page_Address (Slot) - 1;
         begin
            if Rec.Held then
               New_Entry.Shared_Pages (Slot) := Rec;
               New_Entry.Shared_Pages (Slot).Page := Page;
               Old_Entry.Shared_Pages (Slot) :=
                 (Page => Rec.Page, Pid => Null_Process_Id, others => <>);
            elsif Rec.Pid /= Null_Process_Id then
               Map_Page
                 (Pid           => New_Pid,
                  Virtual_Page  => Page,
                  Physical_Page => Mapped_Physical_Page (Old_Pid, Rec.Page),
                  Readable      => True,
                  Writable      =>
                    Entry_Of (Rec.Pid).Current_Params.Control.Flags
                      (Rose.Invocation.Writable_Buffer),
                  Executable    => False,
                  User          => True);
               New_Entry.Shared_Pages (Slot) :=
                 (Page => Page, Pid => Rec.Pid, Call => Rec.Call,
                  others => <>);
               Restore_Slot (Old_Pid, Rec.Page);
               Old_Entry.Shared_Pages (Slot) :=
                 (Page => Rec.Page, Pid => Null_Process_Id, others => <>);
            end if;
         end;
      end loop;

      New_Entry.Signals := New_Entry.Signals or Old_Entry.Signals;
      Old_Entry.Signals := 0;

      Old_Entry.Oid := New_Oid;
      New_Entry.Oid := Old_Oid;

      --  Reply caps name a process by its object id, so the call numbers
      --  go with the ids, and a cap means the same call that it did.

      declare
         Old_Number : constant Rose.Objects.Call_Number :=
                        Old_Entry.Call_Number;
      begin
         Old_Entry.Call_Number := New_Entry.Call_Number;
         New_Entry.Call_Number := Old_Number;
      end;

      --  So do the open calls that those numbers name (#1068), a slot at
      --  a time, to keep the kernel's stack small.

      for Index in Open_Call_Index loop
         declare
            Old_Call : constant Open_Call_Record :=
                         Old_Entry.Open_Calls (Index);
         begin
            Old_Entry.Open_Calls (Index) := New_Entry.Open_Calls (Index);
            New_Entry.Open_Calls (Index) := Old_Call;
         end;
      end loop;

      declare
         Old_Order : constant Rose.Words.Word_32 := Old_Entry.Reply_Order;
      begin
         Old_Entry.Reply_Order := New_Entry.Reply_Order;
         New_Entry.Reply_Order := Old_Order;
      end;

      --  The new version's own calls needed no exception, so its hold
      --  takes none: until Release_Calls, every call to it waits.

      Handover_Of (New_Pid).all :=
        (Held    => True,
         Except  => Handover_Of (Old_Pid).Except,
         Caller  => Null_Process_Id,
         Retired => False);
      Handover_Of (Old_Pid).all :=
        (Held    => False,
         Except  => 0,
         Caller  => Null_Process_Id,
         Retired => True);

      Debug.Put (New_Pid);
      Rose.Boot.Console.Put (": takes over from ");
      Debug.Put (Old_Pid);
      Rose.Boot.Console.New_Line;

      Success := True;
   end Swap_Processes;

   ----------------------
   -- Switch_FPU_State --
   ----------------------

   procedure Switch_FPU_State is
   begin
      Rose.Arch.Clear_Task_Switched;

      if FPU_Owner = Current_Process then
         return;
      end if;

      if FPU_Owner /= null then
         Rose.Arch.Save_FPU_State (FPU_Buffer'Address);
         FPU_Owner.FPU_State := FPU_Buffer;
         FPU_Owner.FPU_Valid := True;
      end if;

      if Current_Process.FPU_Valid then
         FPU_Buffer := Current_Process.FPU_State;
         Rose.Arch.Restore_FPU_State (FPU_Buffer'Address);
      else
         Rose.Arch.Initialize_FPU_State;
      end if;

      FPU_Owner := Current_Process;
   end Switch_FPU_State;

   --------------------
   -- Take_Interrupt --
   --------------------

   function Take_Interrupt
     (Process : Process_Id)
      return Boolean
   is
      use type Rose.Words.Word_32;
      P   : Kernel_Process_Entry renames Entry_Of (Process).all;
      Bit : constant Rose.Words.Word_32 := 2 ** Rose.Signals.Interrupt_Signal;
      Had : constant Boolean :=
              P.Flags (Interrupt_Pending) or else (P.Signals and Bit) /= 0;
   begin
      P.Flags (Interrupt_Pending) := False;
      P.Signals := P.Signals and not Bit;
      return Had;
   end Take_Interrupt;

   ------------------------
   -- Take_Pending_Fault --
   ------------------------

   procedure Take_Pending_Fault
     (Params : in out Rose.Invocation.Invocation_Record)
   is
      Pid : Process_Id := Last_Fault_Pid;
   begin

      --  In turn, from the process after the one served last, as
      --  Send_Pending_Memory_Request does, so that none waits for ever.

      for Count in 1 .. Last_Pid loop
         Pid := (if Pid >= Last_Pid then 1 else Pid + 1);
         if Entry_Of (Pid).Flags (Fault_Pending) then
            Last_Fault_Pid := Pid;
            Rose.Invocation.Send_Word (Params, 1);
            Put_Fault (Params, Pid);
            Serve (Mem_Process, Charging_Account (Pid),
                   Rose.Interfaces.Processes.Memory.Page_Fault_Endpoint,
                   Caller => Pid, Fault => True);
            return;
         end if;
      end loop;

      Rose.Invocation.Send_Word (Params, 0);
   end Take_Pending_Fault;

   -----------------------
   -- Takes_Message_Now --
   -----------------------

   function Takes_Message_Now
     (Pid : Process_Id)
      return Boolean
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      return P.State = Blocked
        and then not P.Flags (Paused_Wait)
        and then (P.Flags (Receive_Any)
                  or else not (P.Flags (Wait_Reply)
                               or else P.Flags (Sending_Open_Call)));
   end Takes_Message_Now;

   -------------------
   -- To_Process_Id --
   -------------------

   function To_Process_Id
     (Oid : Rose.Objects.Object_Id)
      return Process_Id
   is
      use type Rose.Objects.Object_Id;
   begin
      if not Rose.Objects.Is_Process_Object_Id (Oid) then
         return Null_Process_Id;
      end if;

      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if P.Oid = Oid and then P.State /= Available then
               return P.Pid;
            end if;
         end;
      end loop;

      return Null_Process_Id;
   end To_Process_Id;

   -----------------
   -- Trace_Flags --
   -----------------

   function Trace_Flags (Process : Process_Id) return Rose.Words.Word is
   begin
      return Rose.Words.Word (Entry_Of (Process).Trace_Flags);
   end Trace_Flags;

   ------------
   -- Traces --
   ------------

   function Traces
     (Process : Process_Id;
      Flag    : Rose.Words.Word)
      return Boolean
   is
      use type Rose.Words.Word;
      Global : constant Boolean :=
                 (case Flag is
                     when Rose.Trace_Flags.Calls       => Log_Invocation,
                     when Rose.Trace_Flags.Replies     => Log_Reply,
                     when Rose.Trace_Flags.Page_Faults => Log_Page_Faults,
                     when Rose.Trace_Flags.Port_IO     => Log_Port_IO,
                     when Rose.Trace_Flags.Events      => Trace_Launch,
                     when others                       => False);
   begin
      return Global
        or else (Is_Valid_Process_Id (Process)
                 and then (Rose.Words.Word (Entry_Of (Process).Trace_Flags)
                           and Flag) /= 0);
   end Traces;

   ----------------------
   -- Unblock_And_Send --
   ----------------------

   procedure Unblock_And_Send
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Receiver_Params : Rose.Invocation.Invocation_Access)
   is
      P : constant Kernel_Process_Access :=
            Entry_Of (From_Process_Id);
   begin
      Send_To_Endpoint
        (From_Process_Id => From_Process_Id,
         To_Process_Id   => To_Process_Id,
         Sender_Cap      => P.Current_Params.Cap,
         Endpoint        => P.Waiting_Endpoint,
         Identifier      => P.Waiting_Cap_Id,
         Params          => P.Current_Params);
      Receiver_Params.all := Entry_Of (To_Process_Id).Current_Params;
   end Unblock_And_Send;

   -----------------------------
   -- Unmap_Invocation_Buffer --
   -----------------------------

   procedure Unmap_Invocation_Buffer
     (From_Pid, To_Pid : Process_Id;
      Number           : Rose.Objects.Call_Number)
   is
      use type Rose.Objects.Call_Number;
      P        : Kernel_Process_Entry renames Entry_Of (From_Pid).all;
      For_Open : constant Boolean := Is_Open_Call (To_Pid, Number);
   begin
      for Rec of P.Shared_Pages loop

         --  A slot held for an interrupted call of To_Pid stays held
         --  until that call's reply cap goes (#1076). An open call's
         --  slots are its own, and another call's aren't an open call's
         --  (#1068).

         if Rec.Pid = To_Pid and then not Rec.Held
           and then (if For_Open then Rec.Call = Number
                     else not Is_Open_Call (To_Pid, Rec.Call))
         then
            if Log_Shared_Buffers
              or else Traces (From_Pid, Rose.Trace_Flags.Calls)
            then
               Debug.Put (From_Pid);
               Rose.Boot.Console.Put (" -> ");
               Debug.Put (To_Pid);
               Rose.Boot.Console.Put (": unmap buffer page");
               Rose.Boot.Console.New_Line;
            end if;

            --  The slot goes back to the process's own page, not to
            --  nothing, so that a stale call that answers into it later
            --  can't fault (#1114).

            Restore_Slot (From_Pid, Rec.Page);
            Rec.Pid := 0;
         end if;
      end loop;

      --  Every other slot that named To_Pid was for its one call (#972).

      if For_Open then
         for Call of Entry_Of (To_Pid).Open_Calls loop
            if Call.State = Open and then Call.Number = Number then
               Call.Pinned_Pages := 0;
            end if;
         end loop;
      else
         Entry_Of (To_Pid).Pinned_Pages := 0;
      end if;

   end Unmap_Invocation_Buffer;

   ----------------
   -- Unmap_Page --
   ----------------

   procedure Unmap_Page
     (Pid           : Process_Id;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address)
   is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      Rose.Kernel.Page_Table.Unmap_Page
        (Directory_Page =>
           Physical_Address_To_Page (P.Directory_Page),
         Virtual_Page   => Virtual_Page);
   end Unmap_Page;

   -----------------
   -- Unowed_Heap --
   -----------------

   function Unowed_Heap return Rose.Addresses.Physical_Bytes is
      Available : constant Rose.Addresses.Physical_Bytes :=
                    Rose.Kernel.Heap.Available_Heap;
      Owed      : constant Rose.Addresses.Physical_Bytes :=
                    Rose.Addresses.Physical_Bytes (Owed_Tables)
                    * Physical_Page_Bytes;
   begin
      return (if Available > Owed then Available - Owed else 0);
   end Unowed_Heap;

   --------------
   -- Use_Tick --
   --------------

   function Use_Tick return Boolean is
      use Rose.Words;
   begin
      if Current_Process = null then
         return False;
      else
         if Current_Process.Remaining_Ticks > 0 then
            Current_Process.Remaining_Ticks :=
              Current_Process.Remaining_Ticks - 1;
         end if;
         if Current_Process.Remaining_Ticks = 0 then
            Current_Process.Remaining_Ticks :=
              Current_Process.Quantum_Ticks;
            return True;
         else
            return False;
         end if;
      end if;
   end Use_Tick;

   -------------------
   -- Wait_For_Heap --
   -------------------

   procedure Wait_For_Heap (Caller : Process_Id) is
   begin
      Entry_Of (Caller).Heap_Waiting := True;
      Set_Current_State (Caller, Blocked);
   end Wait_For_Heap;

   ---------------------
   -- Wait_For_Memory --
   ---------------------

   procedure Wait_For_Memory (Caller : Process_Id) is
   begin
      Hold_Memory (Caller);
      Memory_Waiter := Caller;
      Set_Current_State (Caller, Blocked);
   end Wait_For_Memory;

   -----------------------
   -- Wait_For_Receiver --
   -----------------------

   procedure Wait_For_Receiver
     (Waiting_Process_Id   : Process_Id;
      Receiving_Process_Id : Process_Id;
      Endpoint             : Rose.Objects.Endpoint_Index;
      Identifier           : Rose.Objects.Capability_Identifier;
      Params               : Rose.Invocation.Invocation_Record)
   is
      P : constant Kernel_Process_Access :=
            Entry_Of (Waiting_Process_Id);
      Q : constant Kernel_Process_Access :=
            Entry_Of (Receiving_Process_Id);
   begin
      Set_Current_State (Waiting_Process_Id, Blocked);
      P.Current_Params := Params;
      P.Waiting_Endpoint := Endpoint;
      P.Waiting_Cap_Id := Identifier;
      P.Waiting_Next := null;
      if Q.Waiting_First = null then
         Q.Waiting_First := P;
      else
         declare
            R : Kernel_Process_Access := Q.Waiting_First;
         begin
            while R.Waiting_Next /= null loop
               R := R.Waiting_Next;
            end loop;
            R.Waiting_Next := P;
         end;
      end if;
   end Wait_For_Receiver;

   --------------------
   -- Wait_For_Reply --
   --------------------

   procedure Wait_For_Reply (Pid : Process_Id) is
   begin
      Entry_Of (Pid).Flags (Wait_Reply) := True;
   end Wait_For_Reply;

   -----------------
   -- Wait_Paused --
   -----------------

   procedure Wait_Paused (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      P.Flags (Receive_Any) := False;
      P.Flags (Wait_Reply) := False;
      P.Flags (Paused_Wait) := True;
      Set_Current_State (Pid, Blocked);
      Deliver_Paused (Pid);
   end Wait_Paused;

   --------------------
   -- Waiting_Caller --
   --------------------

   function Waiting_Caller
     (Pid    : Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Process_Id
   is
      Caller : constant Process_Id :=
                 To_Process_Id (Rose.Capabilities.Layout.Object_Of (Layout));
   begin
      if Caller /= Null_Process_Id
        and then Caller /= Pid
        and then Entry_Of (Caller).State = Blocked
        and then Entry_Of (Caller).Flags (Wait_Reply)
        and then Is_Current_Call
                   (Caller, Rose.Capabilities.Layout.Call_Of (Layout))
      then
         return Caller;
      else
         return Null_Process_Id;
      end if;
   end Waiting_Caller;

   ----------------------------
   -- Wake_Waiting_Processes --
   ----------------------------

   procedure Wake_Waiting_Processes (Pid : Process_Id) is
      use type Rose.Capabilities.Layout.Capability_Type;
      P     : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Next  : Kernel_Process_Access := P.Waiting_First;
      Error : constant Rose.Invocation.Invocation_Error :=
        (if P.Flags (Ended_By_Interrupt)
         then Rose.Invocation.Interrupted
         else Rose.Invocation.Closed);
      --  A process that Interrupt ended was interrupted, not closed: its
      --  callers can tell (#1076).
   begin
      P.Waiting_First := null;
      while Next /= null loop
         declare
            Sender : constant Kernel_Process_Access := Next;
         begin
            Next := Sender.Waiting_Next;
            Sender.Waiting_Next := null;
            Wake_With_Error (Sender.Pid, Error);
         end;
      end loop;

      --  A caller waiting for the reply is named by the payload of the
      --  reply cap that the dead process holds for it.

      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            declare
               Layout : constant Rose.Capabilities.Layout.Capability_Layout :=
                 Cap_Layout (Pid, Cap);
            begin
               if Layout.Header.Cap_Type = Rose.Capabilities.Layout.Reply_Cap
               then
                  declare
                     Caller : constant Process_Id :=
                       Waiting_Caller (Pid, Layout);
                     Opener : constant Process_Id :=
                       Open_Caller (Pid, Layout);
                  begin
                     if Caller /= Null_Process_Id then
                        Wake_With_Error (Caller, Error);
                     end if;

                     --  An open call that it held ends too (#1068).

                     if Opener /= Null_Process_Id then
                        Fail_Open_Call
                          (Opener, Rose.Capabilities.Layout.Call_Of (Layout),
                           Error);
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;
   end Wake_Waiting_Processes;

   ---------------------
   -- Wake_With_Error --
   ---------------------

   procedure Wake_With_Error
     (Pid   : Process_Id;
      Error : Rose.Invocation.Invocation_Error)
   is
      use type Rose.Invocation.Invocation_Error;
      W : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      if Traces (Pid, Rose.Trace_Flags.Events)
        or else Traces (Pid, Rose.Trace_Flags.Calls)
      then
         Debug.Put (Pid);
         Rose.Boot.Console.Put_Line
           (if Error = Rose.Invocation.Interrupted
            then ": woken: interrupted"
            elsif Error = Rose.Invocation.Request_Would_Block
            then ": woken: no shared slots for its buffer"
            else ": woken: the process it waited on has gone");
      end if;

      W.Flags (Wait_Reply) := False;

      --  An open call that a receiver never took fails as a call does,
      --  and its slot is free (#1068).

      if W.Flags (Sending_Open_Call) then
         Cancel_Open_Call (Pid);
      end if;

      W.Current_Params.Control.Flags :=
        (Rose.Invocation.Error => True,
         Rose.Invocation.Reply => True,
         others                => False);
      W.Current_Params.Control.Last_Sent_Word := 0;
      W.Current_Params.Control.Error := Error;
      W.Current_Params.Cap := W.Receive_Cap;
      Set_Current_State (Pid, Ready);
   end Wake_With_Error;

   --------------------------
   -- Withdraw_Paused_Call --
   --------------------------

   procedure Withdraw_Paused_Call (Process : Process_Id) is
      Queued : Boolean;
   begin
      Leave_Waiting_Lists (Process, Queued);

      --  A call that isn't on a list is being given to its receiver by
      --  the kernel, and the signals wait for Wait_Paused.

      if Queued then
         Cancel_Open_Call (Process);
         Send_Paused_Signals (Process, Rose.Invocation.Not_Sent);
      end if;
   end Withdraw_Paused_Call;

end Rose.Kernel.Processes;
