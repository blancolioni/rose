
with Rose.Addresses;
with Rose.Capabilities;
with Rose.Invocation;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Rose.Console_IO;
with Rose.Trace;

with Rose.Interfaces.Processes.Heap.Server;
with Rose.Interfaces.Processes.Heap_Growth.Server;
with Rose.Interfaces.Processes.Memory.Server;
with Rose.Interfaces.Processes.Signalled.Server;
with Rose.Interfaces.Processes.Memory_Observer.Server;
with Rose.Interfaces.Checkpoints.Memory_Restore.Server;

with Rose.Interfaces.Processes.Process.Server;
with Rose.Interfaces.Processes.Process_Control.Server;
with Rose.Interfaces.Caps.Receiver.Server;
with Rose.Interfaces.Processes.Replacement.Server;
with Rose.Interfaces.Processes.Replacer.Server;
with Rose.Interfaces.Processes.Record_Swapper.Server;
with Rose.Interfaces.Processes.Segment;


with Rose.Server;
with Rose.System_Calls;
with Rose.System_Calls.Client;
with Rose.System_Calls.Server;

with Mem.Calls;
with Mem.Change_Table;
with Mem.Checkpoints;
with Mem.Cleaning;
with Mem.Log_Index;
with Mem.Page_Cache;
with Mem.Page_Log;
with Mem.Page_Table;
with Mem.Physical_Map;
with Mem.Processes;
with Mem.Shared_Pages;
with Mem.Virtual_Map;

package body Mem.Server is

   Server : Rose.Server.Server_Context;

   --  Replacing a running process (ADR 0032, #866). The caller drives
   --  the replacement, since mem can't wait for the new version while it
   --  has page faults to serve: mem holds the old version's calls, lets
   --  the new version's through, and makes the switch.

   Hold_Calls_Cap     : Rose.Capabilities.Capability := 0;
   Release_Calls_Cap  : Rose.Capabilities.Capability := 0;
   Swap_Processes_Cap : Rose.Capabilities.Capability := 0;
   Process_State_Cap  : Rose.Capabilities.Capability := 0;
   --  The kernel's handover caps (#862), which init gives mem.

   Kernel_Log_Cap     : Rose.Capabilities.Capability := 0;
   --  Where mem's messages go once it serves (#997).


   Request_Checkpoint_Cap : Rose.Capabilities.Capability := 0;
   --  The checkpoint server's Checkpointer.Request_Checkpoint, from the
   --  last checkpoint, for asking for a checkpoint sooner than the timer
   --  would (ADR 0028, section 6).

   Checkpoint_Requested : Boolean := False;
   --  mem has asked for a checkpoint, and it hasn't happened yet.

   Awaiting_Commit : Boolean := False;
   Commit_Sequence : Rose.Words.Word_32 := 0;
   --  mem has written its part of the checkpoint that commits as
   --  Commit_Sequence, and hasn't yet done what follows a commit. The log
   --  tells mem with Log_Committed, a send that doesn't wait, which is
   --  lost if mem isn't receiving then. So mem also looks at the log's
   --  last committed entry before it next waits (Ask_For_Checkpoint).
   --  Without that, a lost message left mem cleaning nothing, and asking
   --  at each checkpoint to free segments that the log had freed and
   --  used again (#2122).

   procedure Note_Commit;
   --  The log has committed the checkpoint that mem wrote its part of:
   --  mem can page out again, and cleans the log.

   Saved_Checkpoint : Rose.Words.Word := 0;
   --  The kernel's number of the last checkpoint that mem saved its part
   --  of (Mem.Calls.Running_Checkpoint).

   function Unsaved_Checkpoint return Boolean;
   --  True between the kernel's snapshot and mem's save of its part: a
   --  checkpoint is running that mem hasn't saved yet. Mem then ends no
   --  queued process and drops no released region. The kernel's snapshot
   --  has those processes, and the store saves its queue of them and its
   --  regions after this; mem's Checkpoint drops the regions' segments
   --  and ends the processes once its part is saved (#1959).

   --  Heaps that grow by signal (Processes.Heap_Growth, #1534): the
   --  store's, whose server mem calls, so that it must never wait on mem.
   --  Each has a signal bit of mem's own, from First_Growth_Bit.

   First_Growth_Bit : constant := 8;
   Max_Growers      : constant := 4;

   Released_Bit : constant := First_Growth_Bit + Max_Growers;
   --  The signal bit that the store raises when it releases a region
   --  (Process_Banks.Set_Released, #1297).

   type Grower_Record is
      record
         Process : Process_Id := 0;
         Step    : Natural := 0;
         Grown   : Rose.Capabilities.Capability := 0;
         Refused : Rose.Capabilities.Capability := 0;
      end record;

   Growers      : array (1 .. Max_Growers) of Grower_Record;
   Grower_Count : Natural := 0;

   function Signal_Growth
     (Id      : Rose.Objects.Capability_Identifier;
      Step    : Rose.Words.Word;
      Grown   : Rose.Capabilities.Capability;
      Refused : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Heap_Growth.Signal_Growth.

   function Map_Heap
     (Id        : Rose.Objects.Capability_Identifier;
      New_Bound : Rose.Words.Word)
      return Rose.Words.Word;
   --  Heap_Growth.Map_Heap: grow the heap Max_Grow_Pages at a time with
   --  Grow_Heap_Now, until it reaches New_Bound or a step is refused.

   procedure On_Signal
     (Id   : Rose.Objects.Capability_Identifier;
      Bits : Rose.Words.Word_32);
   --  Signalled.Signal: grow the heap of each grower whose bit is set,
   --  and raise its Grown or Refused.

   Held_Count  : Natural := 0;
   --  How many faults are held: faults that found no page, with a
   --  checkpoint on the way that will let mem free pages again, and
   --  faults that came while mem wrote a checkpoint and that it doesn't
   --  serve then (#1336). A process has one fault at a time, and its
   --  entry holds it (Mem.Processes.Hold_Fault), so there is always room
   --  for one (#1466). They are handled again when mem's part of the
   --  checkpoint is done (ADR 0028, section 6; #974), with the frame that
   --  the kernel reported, so that a mapped page is not taken for one
   --  that is absent.

   procedure Hold_Fault
     (Process  : Process_Id;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type);
   --  Hold the fault of Process, and count it.

   procedure Wait_For_Kernel_Heap
     (Process  : Process_Id;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait : Boolean);
   --  The kernel refused to map a page for the fault of Process, because
   --  it has too little heap for a page table (#1540). It has asked mem
   --  for more, which mem can give from the pages that a checkpoint
   --  makes clean, so the fault is held for the next checkpoint, as when
   --  mem has no free page. A fault that can't wait fails its process.

   procedure Ask_For_Checkpoint;
   --  If mem needs a checkpoint, to empty its table of changes or to
   --  page out again, or for its held faults, and hasn't asked for one,
   --  ask now, without waiting for a reply. The checkpoint can start at
   --  once, so this is the last thing mem does before it waits for its
   --  next message (#950).

   procedure Handle_Fault
     (Object        : Rose.Objects.Object_Id;
      Virtual       : Rose.Words.Word;
      Physical      : Rose.Words.Word;
      Action        : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait      : Boolean;
      In_Checkpoint : Boolean := False);
   --  Page_Fault, or a held fault handled again. A fault that finds no
   --  page is held if May_Wait and a checkpoint will free pages, and
   --  otherwise fails its process. In_Checkpoint says that mem is
   --  writing a checkpoint: then only a fault on an absent page that is
   --  not shared is served, and any other is held until mem's part is
   --  done (ADR 0030, section 7, as amended by #1336).

   procedure Serve_Pending_Faults;
   --  While mem writes a checkpoint, take the page faults that wait for
   --  it, and serve or hold each one (#1336).

   procedure Serve_Waiting_Faults (In_Checkpoint : Boolean);
   --  Take the page faults that wait for mem, and serve or hold each one:
   --  while mem writes a checkpoint, or before a replacement swaps its
   --  two processes (#2116).

   procedure Retry_Held_Fault (Pid : Process_Id);
   --  Handle Pid's held fault again, if it has one, holding it again if
   --  it still finds no page.

   procedure Replay_Held_Faults;
   --  Handle the held faults again, after mem's part of a checkpoint.

   Max_Launched : constant := 4;
   type Launched_Array is
     array (1 .. Max_Launched) of Rose.Objects.Object_Id;

   type Replacement_Record is
      record
         Launched        : Launched_Array := (others => 0);
         Launched_Count  : Natural := 0;
         Active          : Boolean := False;
         Committed       : Boolean := False;
         Identifier      : Rose.Objects.Capability_Identifier := 0;
         Replacement_Cap : Rose.Capabilities.Capability := 0;
         Old_Cap         : Rose.Capabilities.Capability := 0;
         Old_Pid         : Process_Id := 0;
         New_Cap         : Rose.Capabilities.Capability := 0;
         New_Oid         : Rose.Objects.Object_Id := 0;
         Bank_Cap        : Rose.Capabilities.Capability := 0;
      end record;
   --  The one replacement in progress. Old_Cap and New_Cap name the two
   --  processes to the kernel: caps to their objects, which the caller
   --  gave. Mem's slot of the new version is found by New_Oid, since
   --  the process can end before the replacement does. Bank_Cap is the
   --  bank that Bank returns: the reply sends a copy, and mem keeps its
   --  own until the replacement ends (#1131). Launched has the object
   --  ids of the processes launched while it is in progress: the new
   --  version, from before Allow names it, and any other, up to
   --  Max_Launched (#2122).

   Current_Replacement  : Replacement_Record;
   Last_Replacement_Id  : Rose.Objects.Capability_Identifier := 0;

   procedure Kernel_Activity
     (Cap      : Rose.Capabilities.Capability;
      Activity : out Rose.Words.Word;
      Oid      : out Rose.Objects.Object_Id);
   --  What the process that Cap names is doing (the kernel's
   --  Process_State: 1 receiving, 2 in a call, 0 otherwise), and its
   --  object id, or 0 for both if Cap names no process.

   function Kernel_Handover
     (Op     : Rose.Capabilities.Capability;
      First  : Rose.Capabilities.Capability;
      Second : Rose.Capabilities.Capability := 0)
      return Boolean;
   --  Invoke the kernel's handover cap Op on the processes that First
   --  and, if it isn't null, Second name. False if the kernel refused.

   function Is_Current
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean
   is (Current_Replacement.Active
       and then Rose.Objects."=" (Id, Current_Replacement.Identifier));

   function In_Handover (Pid : Process_Id) return Boolean;
   --  Pid is the old version of the replacement in progress, or a
   --  process launched since it began, such as the new version.

   function Within_Handover_Margin (Pid : Process_Id) return Boolean
   is (Current_Replacement.Active
       and then In_Handover (Pid)
       and then Mem.Page_Table.Dirty_Page_Count
         < Mem.Page_Table.Dirty_Limit + Rose.Limits.Handover_Written_Pages);
   --  A write fault of Pid may change a page past the dirty limit without
   --  waiting for a checkpoint: Pid takes part in the replacement in
   --  progress, during which the kernel takes none (ADR 0032, section 5),
   --  and the pages changed past the limit are still within
   --  Handover_Written_Pages, which the log's reserve has room for. The
   --  faults of the other processes wait, as at any time: the handover
   --  doesn't wait for them, and they would use up the margin (#2122).

   Room_For_Replacement_Wanted : Boolean := False;
   --  Replace_Process refused a replacement until a checkpoint has made
   --  room (Has_Room_For_Replacement), so mem asks for one. The end of a
   --  checkpoint clears it.

   function Has_Room_For_Replacement return Boolean
   is (Mem.Page_Table.Dirty_Page_Count + Rose.Limits.Handover_Written_Pages
       <= Mem.Page_Table.Dirty_Limit);
   --  A replacement can start: a handover can change
   --  Handover_Written_Pages before the limit. Otherwise its processes
   --  would soon have only Within_Handover_Margin to go on with, since
   --  the kernel takes no checkpoint until it ends (#2122). Whether mem
   --  can page out doesn't matter: with the log below its reserve, it
   --  can't again soon after each checkpoint, but each checkpoint makes
   --  the changed pages clean.

   procedure End_Replacement;
   --  Forget the current replacement, and delete its caps.

   function Replace_Process
     (Id  : Rose.Objects.Capability_Identifier;
      Old : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;

   function Replacement_Ready
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean;

   function Replacement_Bank
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   procedure Allow_New_Version
     (Id          : Rose.Objects.Capability_Identifier;
      New_Version : Rose.Capabilities.Capability);

   function Commit_Replacement
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean;

   procedure Release_Replacement
     (Id : Rose.Objects.Capability_Identifier);

   function Swap_Records
     (Id     : Rose.Objects.Capability_Identifier;
      First  : Rose.Capabilities.Capability;
      Second : Rose.Capabilities.Capability)
      return Boolean;
   --  Record_Swapper.Swap_Records, for init's swap test (#2116).

   function New_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Process     : Rose.Capabilities.Capability;
      Bank        : Rose.Capabilities.Capability;
      Transient   : Boolean)
      return Rose.Capabilities.Capability;

   procedure Set_Process_Banks
     (Id    : Rose.Objects.Capability_Identifier;
      Banks : Rose.Capabilities.Capability);

   procedure Set_Page_Log
     (Id  : Rose.Objects.Capability_Identifier;
      Log : Rose.Capabilities.Capability);

   procedure Set_Checkpointer
     (Id                 : Rose.Objects.Capability_Identifier;
      Request_Checkpoint : Rose.Capabilities.Capability);

   procedure Keep_Request_Checkpoint
     (Request_Checkpoint : Rose.Capabilities.Capability);
   --  Keep Request_Checkpoint as the cap that Ask_For_Checkpoint sends
   --  to, in place of the one kept before, if it differs.

   procedure Processes_Ended (Id : Rose.Objects.Capability_Identifier);

   procedure Log_Committed (Id : Rose.Objects.Capability_Identifier);

   function Process_Bank
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   procedure End_Process
     (Pid       : Process_Id;
      Bank_Gone : Boolean);

   procedure Drain_Ended;
   --  End every process that the store has queued, because their banks
   --  were destroyed.
   --  End process Pid, and unless its bank is gone already, tell the store
   --  to destroy it (ADR 0015, #750).

   procedure Drain_Released (End_Queued : Boolean := True);
   --  Drop the segments of every region that the store has released
   --  since mem last asked (#1297). If End_Queued, the processes that
   --  the store has queued to end are ended first (#1898).

   procedure Exit_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Exit_Status : Natural);

   procedure Register_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Process     : Rose.Capabilities.Capability;
      Exec_Base   : Rose.Words.Word;
      Exec_Bound  : Rose.Words.Word;
      Text_Base   : Rose.Words.Word;
      Text_Bound  : Rose.Words.Word;
      Data_Base   : Rose.Words.Word;
      Data_Bound  : Rose.Words.Word;
      Stack_Base  : Rose.Words.Word;
      Stack_Bound : Rose.Words.Word);

   procedure Take_Physical_Memory
     (Id     : in     Rose.Objects.Capability_Identifier;
      Size   : in     Rose.Words.Word;
      Start  :    out Rose.Words.Word;
      Amount :    out Rose.Words.Word);

   procedure Add_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : Rose.Capabilities.Capability;
      Offset        : Rose.Words.Word;
      Flags         : Rose.Words.Word);

   procedure Add_Private_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : Rose.Capabilities.Capability;
      Flags         : Rose.Words.Word);
   --  The process's own region, which it is handed: mem releases it when
   --  the segment goes, or the process is gone (#403).

   procedure Add_Nonpersistent_Segment
     (Id            : in     Rose.Objects.Capability_Identifier;
      Virtual_Base  : in     Rose.Words.Word;
      Virtual_Bound : in     Rose.Words.Word;
      Flags         : in     Rose.Words.Word);

   procedure Checkpoint
     (Id                 : Rose.Objects.Capability_Identifier;
      Request_Checkpoint : Rose.Capabilities.Capability);

   function Published_Interface
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Control_Cap
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;
   --  The cap that the process's launcher holds (#99).

   function Signal_Cap
     (Id     : Rose.Objects.Capability_Identifier;
      Signal : Rose.Words.Word_32)
      return Rose.Capabilities.Capability;
   --  Process_Control.Signal_Cap: a signal cap for the process's named
   --  signal Signal, Interrupt or Terminate (#1075). It fails for any
   --  other signal.

   function Heap_Interface
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Current_Bound
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word;

   procedure Request_New_Bound
     (Id        : Rose.Objects.Capability_Identifier;
      New_Bound : Rose.Words.Word);

   procedure Publish_Interface
     (Id            : Rose.Objects.Capability_Identifier;
      Interface_Cap : Rose.Capabilities.Capability);

   procedure Send_Cap
     (Id  : Rose.Objects.Capability_Identifier;
      Cap : Rose.Capabilities.Capability)
      renames Publish_Interface;

   procedure Page_Fault
     (Id       : Rose.Objects.Capability_Identifier;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type);

   procedure Destroy (Id : Rose.Objects.Capability_Identifier);

   procedure Suspend (Id : Rose.Objects.Capability_Identifier);
   procedure Continue (Id : Rose.Objects.Capability_Identifier);
   --  Process_Control.Suspend and Continue (ADR 0006, section 3; #1074).

   procedure Remove_Segment
     (Id           : Rose.Objects.Capability_Identifier;
      Virtual_Base : Rose.Words.Word);

   procedure Shared_Page_Fault
     (Object        : Rose.Objects.Object_Id;
      Pid           : Process_Id;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
      Store_Page    : Rose.Objects.Object_Id;
      Readable      : Boolean;
      Writable      : Boolean;
      Executable    : Boolean;
      Start         : Natural;
      Virtual       : Rose.Words.Word;
      Physical      : Rose.Words.Word;
      Action        : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait      : Boolean);
   --  A fault on a page of a shared segment that isn't mapped: map the
   --  physical page that holds Store_Page, reading it from the region if
   --  no process has it (ADR 0025). Virtual, Physical, Action and
   --  May_Wait are the fault's, for holding it if the kernel refuses the
   --  page (#1540).

   procedure Protection_Fault
     (Process : Rose.Objects.Object_Id;
      Address : Rose.Addresses.Virtual_Page_Address;
      Message : String);

   -------------------------------
   -- Add_Nonpersistent_Segment --
   -------------------------------

   procedure Add_Nonpersistent_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Flags         : Rose.Words.Word)
   is
      use Rose.Interfaces.Processes.Segment;
      use type Rose.Words.Word;

      Pid   : constant Process_Id := Mem.Processes.Find_Process (Id);
      Added : Boolean;
   begin
      if Pid = 0 then
         Rose.Server.Fail;
         return;
      end if;

      Mem.Processes.Add_Nonpersistent_Segment
        (Process      => Pid,
         Virtual_Base => Rose.Addresses.Virtual_Page_Address (Virtual_Base),
         Virtual_Bound => Rose.Addresses.Virtual_Page_Address (Virtual_Bound),
         Readable     => (Flags and Segment_Readable) /= 0,
         Writable     => (Flags and Segment_Writable) /= 0,
         Executable   => (Flags and Segment_Executable) /= 0,
         Resizable    => (Flags and Segment_Resizable) /= 0,
         Success      => Added);

      if not Added then
         Rose.Server.Fail;
      end if;
   end Add_Nonpersistent_Segment;

   -------------------------
   -- Add_Private_Segment --
   -------------------------

   procedure Add_Private_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : Rose.Capabilities.Capability;
      Flags         : Rose.Words.Word)
   is
      use Rose.Interfaces.Processes.Segment;
      use type Rose.Words.Word;

      Pid    : constant Process_Id := Mem.Processes.Find_Process (Id);
      Added  : Boolean;
   begin
      if Pid = 0 then
         Rose.System_Calls.Delete_Cap (Region);
         Rose.Server.Fail;
         return;
      end if;

      Mem.Processes.Add_Segment
        (Process       => Pid,
         Virtual_Base  => Rose.Addresses.Virtual_Page_Address (Virtual_Base),
         Virtual_Bound => Rose.Addresses.Virtual_Page_Address (Virtual_Bound),
         Region        => Region,
         Region_Offset => 0,
         Readable      => (Flags and Segment_Readable) /= 0,
         Writable      => (Flags and Segment_Writable) /= 0,
         Executable    => (Flags and Segment_Executable) /= 0,
         Resizable    => (Flags and Segment_Resizable) /= 0,
         Success       => Added,
         Private_Region => True,
         Shared        => (Flags and Segment_Shared) /= 0);

      if not Added then
         Rose.Server.Fail;
      end if;
   end Add_Private_Segment;

   -----------------
   -- Add_Segment --
   -----------------

   procedure Add_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Virtual_Base  : Rose.Words.Word;
      Virtual_Bound : Rose.Words.Word;
      Region        : Rose.Capabilities.Capability;
      Offset        : Rose.Words.Word;
      Flags         : Rose.Words.Word)
   is
      use Rose.Interfaces.Processes.Segment;
      use type Rose.Words.Word;

      Pid    : constant Process_Id := Mem.Processes.Find_Process (Id);
      Added  : Boolean;
   begin
      if Pid = 0 then
         Rose.System_Calls.Delete_Cap (Region);
         Rose.Server.Fail;
         return;
      end if;

      Mem.Processes.Add_Segment
        (Process       => Pid,
         Virtual_Base  => Rose.Addresses.Virtual_Page_Address (Virtual_Base),
         Virtual_Bound => Rose.Addresses.Virtual_Page_Address (Virtual_Bound),
         Region        => Region,
         Region_Offset => Offset,
         Readable      => (Flags and Segment_Readable) /= 0,
         Writable      => (Flags and Segment_Writable) /= 0,
         Executable    => (Flags and Segment_Executable) /= 0,
         Resizable    => (Flags and Segment_Resizable) /= 0,
         Success       => Added,
         Private_Region => False,
         Shared        => (Flags and Segment_Shared) /= 0);

      if not Added then
         Rose.Server.Fail;
      end if;
   end Add_Segment;

   -----------------------
   -- Allow_New_Version --
   -----------------------

   procedure Allow_New_Version
     (Id          : Rose.Objects.Capability_Identifier;
      New_Version : Rose.Capabilities.Capability)
   is
      use type Rose.Objects.Object_Id;
      R        : Replacement_Record renames Current_Replacement;
      Activity : Rose.Words.Word;
      Oid      : Rose.Objects.Object_Id;
   begin
      if not Is_Current (Id) or else R.Committed then
         Rose.System_Calls.Delete_Cap (New_Version);
         return;
      end if;

      Kernel_Activity (New_Version, Activity, Oid);
      if Oid = 0
        or else not Mem.Processes.Is_Launched
          (Mem.Processes.Get_Process_Id (Oid))
        or else Oid = Mem.Processes.Process_Object_Id (R.Old_Pid)
        or else not Kernel_Handover (Hold_Calls_Cap, R.Old_Cap, New_Version)
      then
         Rose.System_Calls.Delete_Cap (New_Version);
         return;
      end if;

      Rose.System_Calls.Delete_Cap (R.New_Cap);
      R.New_Cap := New_Version;
      R.New_Oid := Oid;
   end Allow_New_Version;

   ------------------------
   -- Ask_For_Checkpoint --
   ------------------------

   procedure Ask_For_Checkpoint is
      use type Rose.Capabilities.Capability;
      use type Rose.Invocation.Invocation_Error;
      use type Rose.Words.Word_32;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Awaiting_Commit
        and then Mem.Page_Log.Space.Last_Sequence >= Commit_Sequence
      then
         Note_Commit;
      end if;

      --  Changes that can't be paged out don't ask by themselves: a fault
      --  that needs a page or passes the dirty limit is held, and asks
      --  then. Asking whenever they were stopped ran checkpoints back to
      --  back while the log was below its reserve, each writing its
      --  tables and freeing nothing (#2142).

      if Checkpoint_Requested
        or else Request_Checkpoint_Cap = 0
        or else not (Held_Count > 0
                     or else Mem.Change_Table.Wants_Checkpoint
                     or else Room_For_Replacement_Wanted)
      then
         return;
      end if;

      Params.Control.Flags := (Rose.Invocation.Send => True,
                               others              => False);
      Params.Cap := Request_Checkpoint_Cap;
      Rose.System_Calls.Invoke_Capability (Params);

      --  A send that doesn't wait is refused while the checkpoint server
      --  is in a call of its own, such as waiting for the log to commit
      --  (#984). mem asks again at its next fault or commit, rather than
      --  waiting for a checkpoint that nobody is taking.

      if Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Error = Rose.Invocation.Request_Would_Block
      then
         return;
      end if;

      Checkpoint_Requested := True;
   end Ask_For_Checkpoint;

   ----------------
   -- Checkpoint --
   ----------------

   procedure Checkpoint
     (Id                 : Rose.Objects.Capability_Identifier;
      Request_Checkpoint : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Id);
      use type Rose.Words.Word_32;
   begin
      Keep_Request_Checkpoint (Request_Checkpoint);

      --  The kernel saved its tables before this call, so mem saves its
      --  own as they were then, and ends no process first: the processes
      --  whose banks the store has destroyed are in the kernel's tables,
      --  and the store saves its queue of them, which a restore ends
      --  before any process runs (#1174). They end once mem's part is
      --  saved.
      --
      --  The store saved its tables before this call too, without the
      --  regions released since. Mem drops their segments first, so that
      --  its tables name no region that the store's don't have (#1297).
      --  The signal that tells mem of them may not have come yet.

      --  The queued processes are not ended here, which would take them
      --  out of mem's tables but not the kernel's (#1959). Their segments
      --  can go: a fault on one is held (Handle_Fault), and the processes
      --  end in Drain_Ended below.

      declare
         Saving : constant Rose.Words.Word := Mem.Calls.Running_Checkpoint;
      begin
         Drain_Released (End_Queued => False);
         Mem.Cleaning.Prepare_Checkpoint;
         Mem.Virtual_Map.Start_Checkpoint;
         Commit_Sequence := Mem.Page_Log.Space.Last_Sequence + 1;
         Mem.Checkpoints.Checkpoint (Serve_Pending_Faults'Access);
         Awaiting_Commit := True;
         Saved_Checkpoint := Saving;
      end;
      Drain_Ended;

      --  Whether it asked for this one or not, mem can page out again,
      --  and the held faults can find pages: the changed pages are clean,
      --  and the table of changes is empty, unless the checkpoint failed.

      Checkpoint_Requested := False;
      Room_For_Replacement_Wanted := False;
      Mem.Virtual_Map.End_Checkpoint;
      Replay_Held_Faults;
   end Checkpoint;

   ------------------------
   -- Commit_Replacement --
   ------------------------

   function Commit_Replacement
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean
   is
      use type Rose.Objects.Object_Id;
      use type Rose.Words.Word;
      R        : Replacement_Record renames Current_Replacement;
      New_Pid  : Process_Id;
      Old_Oid  : Rose.Objects.Object_Id;
      Activity : Rose.Words.Word;
      Unused   : Rose.Objects.Object_Id;
   begin
      if not Is_Current (Id) or else R.Committed or else R.New_Oid = 0 then
         return False;
      end if;

      New_Pid := Mem.Processes.Get_Process_Id (R.New_Oid);
      if New_Pid = 0 then
         return False;
      end if;

      --  The old version must be between calls (ADR 0032, section 4).
      --  The kernel checks the rest, and changes nothing if it refuses.

      Kernel_Activity (R.Old_Cap, Activity, Unused);
      if Activity /= 1 then
         return False;
      end if;

      Old_Oid := Mem.Processes.Process_Object_Id (R.Old_Pid);

      --  The kernel refuses the swap while either process waits for mem
      --  to answer a fault, since mem's answer, by object id, would reach
      --  the other one (#2116). The old version is receiving, so it has
      --  none. The new version may: one that the kernel hasn't sent yet,
      --  because mem is in this call, is served now, and one that mem
      --  holds for the next checkpoint is tried again. A fault that still
      --  waits would wait for ever, since no checkpoint runs during a
      --  handover (section 5), so the swap is refused, and the caller's
      --  Release fails the replacement, as for any refused swap: it ends
      --  the new version and gives the old one back its calls.

      Serve_Waiting_Faults (In_Checkpoint => False);
      Retry_Held_Fault (New_Pid);

      if not Kernel_Handover (Swap_Processes_Cap, R.Old_Cap, R.New_Cap) then
         return False;
      end if;

      --  Committed: nothing from here on can be refused (section 7).
      --  The new version answers the old one's object id now, and the old
      --  version has the new one's launch-time id, so mem's records and
      --  the store's bank owners follow them. Old_Cap names the old
      --  object id, which is the new version's now, so releasing its
      --  calls releases the new version's.

      Mem.Processes.Swap_Records (R.Old_Pid, New_Pid);
      Mem.Processes.Hand_Over_Banks (Old_Oid, R.New_Oid);

      if not Kernel_Handover (Release_Calls_Cap, R.Old_Cap) then
         Rose.Console_IO.Put_Line ("mem: replacement: cannot release calls");
      end if;

      --  The old version, in its own slot, ends with its own bank, which
      --  now holds only its own storage.

      End_Process (R.Old_Pid, Bank_Gone => False);

      R.Committed := True;
      return True;
   end Commit_Replacement;

   --------------
   -- Continue --
   --------------

   procedure Continue (Id : Rose.Objects.Capability_Identifier) is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid /= 0 then
         Mem.Processes.Set_Suspended (Pid, False);
      end if;
   end Continue;

   -----------------
   -- Control_Cap --
   -----------------

   function Control_Cap
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Mem.Processes.Get_Control_Cap (Pid);
   end Control_Cap;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is

      function Get_Cap (Index : Positive) return Rose.Capabilities.Capability
      is (Rose.System_Calls.Client.Get_Capability
          (Get_Cap_From_Set, (1 => Rose.Words.Word (Index))));

   begin

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Get_Cap (16));
      Rose.Trace.Set_Trace_Cap (Get_Cap (5));

      Console_Cap      := Get_Cap (1);
      Region_Count_Cap := Get_Cap (2);
      Region_Range_Cap := Get_Cap (3);
      Start_Paging_Cap := Get_Cap (4);

      Hold_Calls_Cap     := Get_Cap (6);
      Release_Calls_Cap  := Get_Cap (7);
      Swap_Processes_Cap := Get_Cap (8);
      Process_State_Cap  := Get_Cap (9);
      Kernel_Log_Cap     := Get_Cap (10);
      Free_Caps_Cap      := Get_Cap (11);
      Add_Copy_Frames_Cap := Get_Cap (12);
      Copy_Saved_Page_Cap := Get_Cap (13);
      End_Page_Copies_Cap := Get_Cap (14);
      Next_Pending_Fault_Cap := Get_Cap (15);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Rose.Console_IO.Open (Console_Cap);

      Mem.Calls.Load_Memory_Map;
      Mem.Page_Table.Initialize;
      Mem.Page_Cache.Initialize;
      Mem.Shared_Pages.Initialize;
      Mem.Processes.Initialize;

      --  Before any checkpoint, which can start as soon as processes run
      --  (ADR 0030, section 6).

      Mem.Calls.Add_Copy_Frames (Rose.Limits.Checkpoint_Copy_Frames);

      --  From here on, mem writes to the kernel's log, never the console.
      --  The console calls its driver, a launched process, and if mem has
      --  dropped one of that process's pages, the driver faults to mem,
      --  which waits on the console: a deadlock (#997, ADR 0028 section
      --  8). The kernel's log is serial, and needs no other process.

      Rose.Console_IO.Open_Kernel_Log (Kernel_Log_Cap);

      Rose.Interfaces.Processes.Memory.Server.Create_Server
        (Server_Context => Server,
         New_Process    => New_Process'Access,
         Register_Process => Register_Process'Access,
         Page_Fault     => Page_Fault'Access,
         Take_Physical_Memory => Take_Physical_Memory'Access,
         Checkpoint => Checkpoint'Access,
         Set_Process_Banks => Set_Process_Banks'Access,
         Processes_Ended => Processes_Ended'Access,
         Set_Page_Log => Set_Page_Log'Access,
         Log_Committed => Log_Committed'Access,
         Set_Checkpointer => Set_Checkpointer'Access);

      Rose.Interfaces.Processes.Process.Server.Attach_Interface
        (Server_Context => Server,
         Destroy => Destroy'Access,
         Add_Segment    => Add_Segment'Access,
         Add_Private_Segment => Add_Private_Segment'Access,
         Add_Nonpersistent_Segment => Add_Nonpersistent_Segment'Access,
         Remove_Segment => Remove_Segment'Access,
         Published_Interface => Published_Interface'Access,
         Get_Object_Id  => Mem.Processes.Get_Object_Id'Access,
         Exit_Process   => Exit_Process'Access,
         Heap_Interface => Heap_Interface'Access,
         Bank           => Process_Bank'Access,
         Control_Cap    => Control_Cap'Access,
         Publish_Interface => Publish_Interface'Access,
         Instanced      => True);

      Rose.Interfaces.Processes.Heap.Server.Attach_Interface
        (Server_Context    => Server,
         Current_Bound     => Current_Bound'Access,
         Request_New_Bound => Request_New_Bound'Access,
         Instanced         => True);

      Rose.Interfaces.Caps.Receiver.Server.Attach_Interface
        (Server_Context => Server,
         Send_Cap       => Send_Cap'Access,
         Instanced      => True);

      --  Attached last, so that the endpoints of the interfaces above
      --  are where they were.

      Rose.Interfaces.Checkpoints.Memory_Restore.Server.Attach_Interface
        (Server_Context       => Server,
         Restore_Process      => Mem.Processes.Restore_Process'Access,
         Restore_Segment      => Mem.Processes.Restore_Segment'Access,
         Restore_Zero_Segment => Mem.Processes.Restore_Zero_Segment'Access,
         Restore_Page         => Mem.Processes.Restore_Page'Access,
         Load_Page            => Mem.Processes.Load_Page'Access,
         Restore_Shared_Page  => Mem.Processes.Restore_Shared_Page'Access);

      --  Attached after Memory_Restore, for the same reason (#866).

      Rose.Interfaces.Processes.Replacer.Server.Attach_Interface
        (Server_Context  => Server,
         Replace_Process => Replace_Process'Access);

      Rose.Interfaces.Processes.Replacement.Server.Attach_Interface
        (Server_Context => Server,
         Release        => Release_Replacement'Access,
         Ready          => Replacement_Ready'Access,
         Bank           => Replacement_Bank'Access,
         Allow          => Allow_New_Version'Access,
         Commit         => Commit_Replacement'Access,
         Instanced      => True);

      --  Attached last, for the same reason (#99). The launcher's cap
      --  answers only these, so it can't change the process's segments
      --  or act as the process.

      Rose.Interfaces.Processes.Process_Control.Server.Attach_Interface
        (Server_Context      => Server,
         Published_Interface => Published_Interface'Access,
         Destroy             => Destroy'Access,
         Get_Object_Id       => Mem.Processes.Get_Object_Id'Access,
         Signal_Cap          => Signal_Cap'Access,
         Suspend             => Suspend'Access,
         Continue            => Continue'Access,
         Instanced           => True);


      --  Attached last, so that the endpoints of the interfaces above
      --  are where they were. Only init has it, for the observe server
      --  (ADR 0054).

      Rose.Interfaces.Processes.Memory_Observer.Server.Attach_Interface
        (Server_Context      => Server,
         Resident_Pages      => Mem.Processes.Resident_Pages'Access,
         Get_Physical_Memory => Mem.Processes.Get_Physical_Memory'Access);

      --  Attached last, for the same reason (#1534). Only the store and
      --  the checkpoint server have Heap_Growth, and the signals come
      --  from the kernel.

      Rose.Interfaces.Processes.Heap_Growth.Server.Attach_Interface
        (Server_Context => Server,
         Signal_Growth  => Signal_Growth'Access,
         Map_Heap       => Map_Heap'Access,
         Instanced      => True);

      Rose.Interfaces.Processes.Signalled.Server.Attach_Interface
        (Server_Context => Server,
         Signal         => On_Signal'Access);

      --  Attached last, for the same reason (#2116). Only init has it,
      --  for its swap test.

      Rose.Interfaces.Processes.Record_Swapper.Server.Attach_Interface
        (Server_Context => Server,
         Swap_Records   => Swap_Records'Access);
   end Create_Server;

   ----------------------
   -- Current_Heap_Top --
   ----------------------

   function Current_Bound
     (Id : Rose.Objects.Capability_Identifier)
     return Rose.Words.Word
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return 0;
      end if;

      return Rose.Words.Word
        (Mem.Processes.Get_Process_Heap_Bound (Process => Pid));
   end Current_Bound;

   -------------
   -- Destroy --
   -------------

   procedure Destroy (Id : Rose.Objects.Capability_Identifier) is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid /= 0 then
         End_Process (Pid, Bank_Gone => False);
      end if;
   end Destroy;

   -----------------
   -- Drain_Ended --
   -----------------

   procedure Drain_Ended is
      use type Rose.Objects.Object_Id;
   begin
      --  The store has destroyed the banks of these processes, so they
      --  end, and their caps stop working.

      loop
         declare
            Oid : constant Rose.Objects.Object_Id :=
                    Mem.Processes.Take_Ended;
            Pid : Process_Id;
         begin
            exit when Oid = 0;
            Pid := Mem.Processes.Find_By_Oid (Oid);
            if Pid /= 0 then
               End_Process (Pid, Bank_Gone => True);
            end if;
         end;
      end loop;
   end Drain_Ended;

   --------------------
   -- Drain_Released --
   --------------------

   procedure Drain_Released (End_Queued : Boolean := True) is
      use type Rose.Objects.Object_Id;

      Max_Taken : constant := 16;

      type Taken_Region is
         record
            Base, Bound : Rose.Objects.Object_Id := 0;
         end record;

      Taken : array (1 .. Max_Taken) of Taken_Region;
      Count : Natural;
   begin
      loop
         Count := 0;
         while Count < Max_Taken loop
            declare
               Base, Bound : Rose.Objects.Object_Id;
            begin
               Mem.Processes.Take_Released (Base, Bound);
               exit when Base = 0 and then Bound = 0;
               Count := Count + 1;
               Taken (Count) := (Base, Bound);
            end;
         end loop;

         exit when Count = 0;

         --  A destroyed bank's regions are released before the store
         --  queues the processes that it owned, and the store rings mem
         --  for those by a send that doesn't wait, which is lost if mem
         --  is waiting in Take_Released then. Once the store has answered
         --  Take_Released, it has finished destroying the bank, so its
         --  processes are queued: they end here, before their segments
         --  are dropped, which would leave each one running with no
         --  stack, and faulted for good when it touched it (#1898).
         --  During a checkpoint, they end once mem's part is saved.

         if End_Queued then
            Drain_Ended;
         end if;

         for Region of Taken (1 .. Count) loop
            Mem.Processes.Drop_Region_Segments (Region.Base, Region.Bound);
            Mem.Page_Cache.Forget_Range (Region.Base, Region.Bound);
         end loop;
      end loop;
   end Drain_Released;

   -----------------
   -- End_Process --
   -----------------

   procedure End_Process
     (Pid       : Process_Id;
      Bank_Gone : Boolean)
   is
      Oid : constant Rose.Objects.Object_Id :=
              Mem.Processes.Process_Object_Id (Pid);
   begin
      Mem.Processes.Release_Shared_Segments (Pid);
      Mem.Page_Table.Delete_All (Pid);

      --  Its pages paged out since the last checkpoint are not added to
      --  any index (ADR 0028, section 4), and its index is not written
      --  again: cleaning would otherwise find its index pages still
      --  named, and the next checkpoint would write them again for a
      --  process that isn't in its tables (#2122).

      Mem.Log_Index.Forget (Pid);
      Mem.Processes.Kill_Process (Pid, Bank_Gone);
      if not Bank_Gone then
         Mem.Processes.End_Bank (Oid);

         --  The store queued the processes below, and sent to
         --  Processes_Ended while mem was waiting for it, which mem
         --  doesn't see then.  So mem ends them now, unless the kernel
         --  has taken a snapshot that mem hasn't saved yet (#1959).

         if not Unsaved_Checkpoint then
            Drain_Ended;
         end if;
      end if;
   end End_Process;

   ---------------------
   -- End_Replacement --
   ---------------------

   procedure End_Replacement is
      use type Rose.Capabilities.Capability;
      R : Replacement_Record renames Current_Replacement;
   begin
      Rose.System_Calls.Delete_Cap (R.Old_Cap);
      Rose.System_Calls.Delete_Cap (R.New_Cap);
      Rose.System_Calls.Delete_Cap (R.Replacement_Cap);
      if R.Bank_Cap /= 0 then
         Rose.System_Calls.Delete_Cap (R.Bank_Cap);
      end if;
      R := (others => <>);
   end End_Replacement;

   ------------------
   -- Exit_Process --
   ------------------

   procedure Exit_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Exit_Status : Natural)
   is
      pragma Unreferenced (Exit_Status);
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid /= 0 then
         End_Process (Pid, Bank_Gone => False);
      end if;
   end Exit_Process;

   ------------------
   -- Handle_Fault --
   ------------------

   procedure Handle_Fault
     (Object        : Rose.Objects.Object_Id;
      Virtual       : Rose.Words.Word;
      Physical      : Rose.Words.Word;
      Action        : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait      : Boolean;
      In_Checkpoint : Boolean := False)
   is
      use type Rose.Capabilities.Capability;
      use Rose.Addresses;
      use all type Rose.Interfaces.Processes.Memory.Page_Access_Type;
      Absent : Boolean;
      --  No page is mapped there, as far as mem knows.
      Valid,
      Readable,
      Writable,
      Executable,
      Persistent : Boolean := False;
      Virtual_Page : constant Virtual_Page_Address :=
                       Virtual_Page_Address (Virtual);
      Physical_Page : constant Physical_Page_Address :=
                        Physical_Page_Address (Physical);
      Pid    : constant Process_Id :=
                        Mem.Processes.Get_Process_Id (Object);
      Page_Object : Rose.Objects.Object_Id;
      Start  : constant Natural := Rose.Trace.Ticks;
      use type Rose.Objects.Object_Id;
      --  When the fault arrived, for timing it (#195).
   begin

      if not Mem.Processes.Is_Valid_Process_Id (Pid) then
         Protection_Fault (Object, Virtual_Page, "invalid process id");
         return;
      end if;

      Mem.Processes.Get_Process_Segment
        (Pid, Virtual_Page, Page_Object,
         Valid, Readable, Writable, Executable, Persistent);

      --  While mem writes a checkpoint, a process queued to end can have
      --  lost its segments already (Checkpoint). Its fault waits, and is
      --  dropped when the process ends after mem's part; any other fails
      --  its process then, outside the checkpoint (#1959).

      if not Valid and then In_Checkpoint then
         Hold_Fault (Pid, Object, Virtual, Physical, Action);
         return;
      end if;

      if not Valid then
         Mem.Processes.Count_Fault (Pid, Mem.Processes.Invalid_Fault, 0);
         Protection_Fault (Object, Virtual_Page, "invalid page reference");
         return;
      end if;

      case Action is
         when Read =>
            if not Readable then
               Protection_Fault (Object, Virtual_Page,
                                 "attempt to read non-readable page");
               return;
            end if;
         when Write =>
            if not Writable then
               Protection_Fault (Object, Virtual_Page,
                                 "attempt to write non-writable page");
               return;
            end if;
         when Execute =>
            if not Executable then
               Protection_Fault (Object, Virtual_Page,
                                 "attempt to execute non-executable page");
               return;
            end if;
      end case;

      --  A page can be dropped while a write fault on it waits here,
      --  for a fault from another process may need its frame (#973).
      --  The kernel reported a frame, but it has gone, so the page is
      --  brought back as if it had never been mapped.

      Absent := Physical_Page = 0
        or else not Mem.Page_Table.Has_Element
          (Mem.Page_Table.Find (Pid, Virtual_Page));

      --  While mem writes a checkpoint, a page that it maps is clean, so
      --  the checkpoint, which goes through the dirty pages, doesn't
      --  see it. A page of a shared segment, or a first write, which
      --  makes a page dirty, waits until mem's part is done (ADR 0030,
      --  section 7, as amended by #1336). Serve_Pending_Faults keeps room
      --  for it.

      if In_Checkpoint
        and then (not Absent
                  or else Mem.Processes.Shared_Page (Pid, Virtual_Page) /= 0)
      then
         Hold_Fault (Pid, Object, Virtual, Physical, Action);
         return;
      end if;

      if Absent
        and then Mem.Processes.Shared_Page (Pid, Virtual_Page) /= 0
      then
         Shared_Page_Fault
           (Object       => Object,
            Pid          => Pid,
            Virtual_Page => Virtual_Page,
            Store_Page   => Mem.Processes.Shared_Page (Pid, Virtual_Page),
            Readable     => Readable,
            Writable     => Writable,
            Executable   => Executable,
            Start        => Start,
            Virtual      => Virtual,
            Physical     => Physical,
            Action       => Action,
            May_Wait     => May_Wait);
      elsif Absent then
         declare
            Shared     : constant Boolean := Persistent and then not Writable;
            --  Pages of read-only segments are cached, and shared by the
            --  processes that map them (#200).
            Store_Page : constant Rose.Objects.Object_Id :=
                           (if Shared
                            then Mem.Processes.Region_Page (Pid, Virtual_Page)
                            else 0);
            Cached     : constant Physical_Page_Address :=
                           (if Store_Page /= 0
                            then Mem.Page_Cache.Find (Store_Page)
                            else 0);
            Have_Page  : Boolean;
            Page       : Rose.Addresses.Physical_Page_Address;
            From_Log   : Boolean;
            Mapped     : Boolean;
         begin
            if Cached /= 0 then
               Mem.Virtual_Map.Map
                 (Process       => Object,
                  Virtual_Page  => Virtual_Page,
                  Physical_Page => Cached,
                  Readable      => Readable,
                  Writable      => Writable,
                  Executable    => Executable,
                  Persistent    => Persistent,
                  Success       => Mapped);
               if not Mapped then
                  Wait_For_Kernel_Heap
                    (Pid, Object, Virtual, Physical, Action, May_Wait);
                  return;
               end if;
               Mem.Page_Cache.Acquire (Cached);
               Mem.Processes.Resume_Process (Pid);
               Mem.Processes.Count_Fault
                 (Pid, Mem.Processes.Cached_Fault, Rose.Trace.Ticks - Start);
               return;
            end if;

            Mem.Virtual_Map.Allocate_Page (Page, Have_Page);

            if not Have_Page
              and then May_Wait
              and then Request_Checkpoint_Cap /= 0
              and then
                (Checkpoint_Requested
                 or else Mem.Change_Table.Count > 0
                 or else Mem.Page_Table.Dirty_Page_Count > 0)
            then

               --  A checkpoint makes the changed pages clean, and empties
               --  the table of changes, so pages can be freed again. The
               --  process waits for it (ADR 0028, section 6).

               Hold_Fault (Pid, Object, Virtual, Physical, Action);

            elsif not Have_Page then
               Mem.Processes.Fault_Process (Pid, "out of memory");
            else

               --  A page of a read-only segment brings the pages after it
               --  in one request, as long as they aren't in memory, the
               --  cache has free entries for them, and memory is to spare
               --  without reclaiming any: a program's start touches pages
               --  that are next to each other, and each request costs far
               --  more than its bytes (#1835). The pages after the fault's
               --  go into the cache, which a later fault maps.

               declare
                  Ahead : Mem.Processes.Physical_Page_Array
                            (1 .. Mem.Processes.Read_Ahead_Pages);
                  Count : Natural := 1;
                  Read  : Natural;
                  Limit : constant Natural :=
                            (if Store_Page = 0 then 1
                             else Natural'Max
                               (1,
                                Mem.Processes.Read_Ahead_Limit
                                  (Pid, Virtual_Page)));
                  Free  : Natural := Mem.Page_Cache.Free_Entries;
               begin
                  Ahead (1) := Page;

                  while Count < Limit loop
                     declare
                        Next  : constant Rose.Objects.Object_Id :=
                                  Store_Page + Rose.Objects.Object_Id (Count);
                        Extra : Physical_Page_Address;
                        Got   : Boolean;
                     begin
                        exit when Mem.Page_Cache.Find (Next) /= 0
                          or else Mem.Page_Table.Has_Element
                            (Mem.Page_Table.Find
                               (Pid,
                                Virtual_Page + Virtual_Page_Address (Count)));

                        exit when Free = 0
                          or else Natural (Mem.Physical_Map.Available_Pages)
                                    <= Rose.Limits.Reserve_High_Pages
                                         + Mem.Processes.Read_Ahead_Free_Pages;
                        Mem.Physical_Map.Allocate_Page (Extra, Got);
                        exit when not Got;
                        Free := Free - 1;
                        Count := Count + 1;
                        Ahead (Count) := Extra;
                     end;
                  end loop;

                  if Count = 1 then
                     Mem.Processes.Initialize_Page
                       (Process       => Pid,
                        Physical_Page => Page,
                        Virtual_Page  => Virtual_Page,
                        From_Log      => From_Log);
                  else
                     From_Log := False;
                     Mem.Processes.Initialize_Pages
                       (Pid, Ahead (1 .. Count), Virtual_Page, Read);

                     for I in 2 .. Count loop
                        declare
                           Added : Boolean := False;
                        begin
                           if I <= Read then
                              Mem.Page_Cache.Add_Unmapped
                                (Store_Page + Rose.Objects.Object_Id (I - 1),
                                 Ahead (I), Added);
                           end if;
                           if not Added then
                              Mem.Physical_Map.Deallocate_Page (Ahead (I));
                           end if;
                        end;
                     end loop;
                  end if;
               end;

               Mem.Virtual_Map.Map
                 (Process       => Object,
                  Virtual_Page  => Virtual_Page,
                  Physical_Page => Page,
                  Readable      => Readable,
                  Writable      => Writable,
                  Executable    => Executable,
                  Persistent    => Persistent,
                  Success       => Mapped);

               --  Filling the frame changed nothing in mem's tables, so
               --  a refused page is freed, and read again when the fault
               --  is replayed (#1540).

               if not Mapped then
                  Mem.Physical_Map.Deallocate_Page (Page);
                  Wait_For_Kernel_Heap
                    (Pid, Object, Virtual, Physical, Action, May_Wait);
                  return;
               end if;

               if Store_Page /= 0 then
                  declare
                     Replaced : Physical_Page_Address;
                  begin
                     Mem.Page_Cache.Add (Store_Page, Page, Replaced);
                     if Replaced /= 0 then
                        Mem.Physical_Map.Deallocate_Page (Replaced);
                     end if;
                  end;
               end if;

               Mem.Processes.Resume_Process (Pid);
               Mem.Processes.Count_Fault
                 (Pid,
                  (if From_Log then Mem.Processes.Log_Fault
                   elsif Persistent then Mem.Processes.Region_Fault
                   else Mem.Processes.Zero_Fault),
                  Rose.Trace.Ticks - Start);

            end if;
         end;
      else
         declare
            Position : constant Mem.Page_Table.Cursor :=
              Mem.Page_Table.Find (Pid, Virtual_Page);
         begin
            if not Mem.Page_Table.Has_Element (Position) then
               Protection_Fault (Object, Virtual_Page,
                                 "virtual address not found");
            else

               case Action is
                  when Read =>
                     Mem.Processes.Fault_Process (Pid, "read not allowed");
                  when Execute =>
                     Mem.Processes.Fault_Process (Pid, "execute not allowed");
                  when Write =>
                     if Mem.Page_Table.Is_Writable (Position)
                       and then not Mem.Page_Table.Is_Persistent (Position)
                     then

                        --  A checkpoint makes every page of a persistent
                        --  process read-only, and only clears the flag
                        --  that says so afterwards. A page it saves is
                        --  made read-only in this table too, so its next
                        --  write is a first write, but a page it doesn't
                        --  save, of a segment that isn't persistent
                        --  (Rose.Unsaved_Memory, #1132), is still marked
                        --  writable here. It is made writable again.

                        Mem.Page_Table.Set_Writable (Position);
                        Mem.Processes.Resume_Process (Pid);

                     elsif Mem.Page_Table.Is_Writable (Position) then
                        --  page was already writable
                        Rose.Console_IO.Put_Line
                          ("mem: second fault on writable page");
                        Rose.Console_IO.Put (Object);
                        Rose.Console_IO.New_Line;

                        Rose.Console_IO.Put ("mem: page fault: pid=");
                        Rose.Console_IO.Put (Natural (Pid));
                        Rose.Console_IO.Put ("; virtual=");
                        Rose.Console_IO.Put (Virtual);
                        Rose.Console_IO.Put ("; physical=");
                        Rose.Console_IO.Put (Physical);
                        Rose.Console_IO.Put ("; action=");
                        Rose.Console_IO.Put (case Action is
                                                when Read    => "read",
                                                when Write   => "write",
                                                when Execute => "execute");
                        Rose.Console_IO.New_Line;

                        Mem.Processes.Fault_Process
                          (Pid, "second fault on writable page");
                     else
                        declare
                           Room : Boolean := True;
                        begin
                           --  A persistent page past the limit of
                           --  changed pages waits until some are paged
                           --  out, or else for a checkpoint, so that a
                           --  checkpoint always fits in the log's
                           --  reserve (#998). A replayed fault can't
                           --  wait, and goes past it. Nor can one
                           --  during a replacement, up to a margin:
                           --  the kernel takes no checkpoint then, so
                           --  the fault would never be released
                           --  (#2122).

                           if Mem.Page_Table.Would_Pass_Dirty_Limit
                             (Position)
                           then
                              Mem.Virtual_Map.Make_Room_For_Change (Room);
                           end if;

                           if not Room
                             and then May_Wait
                             and then Request_Checkpoint_Cap /= 0
                             and then not Within_Handover_Margin (Pid)
                           then
                              Hold_Fault
                                (Pid, Object, Virtual, Physical, Action);
                           else
                              --  page should be made writable, and
                              --  dirty flag should be set (since this
                              --  is the first write)
                              Mem.Page_Table.Set_Writable (Position);
                              Mem.Shared_Pages.Set_Modified
                                (Physical_Page);
                              Mem.Processes.Resume_Process (Pid);
                              Mem.Processes.Count_Fault
                                (Pid, Mem.Processes.Write_Fault,
                                 Rose.Trace.Ticks - Start);
                           end if;
                        end;
                     end if;
               end case;
            end if;
         end;
      end if;

   end Handle_Fault;

   --------------------
   -- Heap_Interface --
   --------------------

   function Heap_Interface
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Mem.Processes.Get_Heap_Cap (Pid);
   end Heap_Interface;

   ----------------
   -- Hold_Fault --
   ----------------

   procedure Hold_Fault
     (Process  : Process_Id;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type)
   is
   begin
      Mem.Processes.Hold_Fault (Process, Object, Virtual, Physical, Action);
      Held_Count := Held_Count + 1;
   end Hold_Fault;

   -----------------
   -- In_Handover --
   -----------------

   function In_Handover (Pid : Process_Id) return Boolean is
      use type Rose.Objects.Object_Id;
      R   : Replacement_Record renames Current_Replacement;
      Oid : Rose.Objects.Object_Id;
   begin
      if not R.Active or else Pid = 0 then
         return False;
      elsif Pid = R.Old_Pid then
         return True;
      end if;

      Oid := Mem.Processes.Process_Object_Id (Pid);
      for I in 1 .. R.Launched_Count loop
         if R.Launched (I) = Oid then
            return True;
         end if;
      end loop;
      return False;
   end In_Handover;

   -----------------------------
   -- Keep_Request_Checkpoint --
   -----------------------------

   procedure Keep_Request_Checkpoint
     (Request_Checkpoint : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Request_Checkpoint /= Request_Checkpoint_Cap then
         if Request_Checkpoint_Cap /= 0 then
            Rose.System_Calls.Delete_Cap (Request_Checkpoint_Cap);
         end if;
         Request_Checkpoint_Cap := Request_Checkpoint;
      end if;
   end Keep_Request_Checkpoint;

   ---------------------
   -- Kernel_Activity --
   ---------------------

   procedure Kernel_Activity
     (Cap      : Rose.Capabilities.Capability;
      Activity : out Rose.Words.Word;
      Oid      : out Rose.Objects.Object_Id)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Activity := 0;
      Oid := 0;

      if Process_State_Cap = 0 or else Cap = 0 then
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Process_State_Cap);
      Rose.System_Calls.Send_Cap (Params, Cap);
      Rose.System_Calls.Receive_Words
        (Params, 1 + Rose.Invocation.Object_Id_Words);
      Rose.System_Calls.Invoke_Capability (Params);

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
        and then Natural (Params.Control.Last_Sent_Word)
          >= Rose.Invocation.Object_Id_Words
      then
         Activity := Params.Data (0);
         Oid := Rose.Invocation.Get_Object_Id (Params, 1);
      end if;
   end Kernel_Activity;

   ---------------------
   -- Kernel_Handover --
   ---------------------

   function Kernel_Handover
     (Op     : Rose.Capabilities.Capability;
      First  : Rose.Capabilities.Capability;
      Second : Rose.Capabilities.Capability := 0)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Op = 0 or else First = 0 then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Op);
      Rose.System_Calls.Send_Cap (Params, First);
      if Second /= 0 then
         Rose.System_Calls.Send_Cap (Params, Second);
      end if;
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error);
   end Kernel_Handover;

   -------------------
   -- Log_Committed --
   -------------------

   procedure Log_Committed (Id : Rose.Objects.Capability_Identifier) is
      pragma Unreferenced (Id);
   begin
      Note_Commit;
      Ask_For_Checkpoint;
   end Log_Committed;

   --------------
   -- Map_Heap --
   --------------

   function Map_Heap
     (Id        : Rose.Objects.Capability_Identifier;
      New_Bound : Rose.Words.Word)
      return Rose.Words.Word
   is
      use type Rose.Words.Word;
      Pid   : constant Process_Id := Mem.Processes.Find_Process (Id);
      Bound : Rose.Words.Word;
   begin
      if Pid = 0 then
         Rose.Server.Fail;
         return 0;
      end if;

      Bound :=
        Rose.Words.Word (Mem.Processes.Get_Process_Heap_Bound (Pid));

      while Bound < New_Bound loop
         declare
            Step  : constant Natural :=
                      Natural
                        (Rose.Words.Word'Min
                           (New_Bound - Bound,
                            Mem.Processes.Max_Grow_Pages));
            Grown : Boolean;
         begin
            Mem.Processes.Grow_Heap_Now (Pid, Step, Grown);
            exit when not Grown;
            Bound := Bound + Rose.Words.Word (Step);
         end;
      end loop;

      return Bound;
   end Map_Heap;

   -----------------
   -- New_Process --
   -----------------

   function New_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Process     : Rose.Capabilities.Capability;
      Bank        : Rose.Capabilities.Capability;
      Transient   : Boolean)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Id);
      R : Replacement_Record renames Current_Replacement;
   begin
      --  A process launched during a replacement may be its new version,
      --  which can fault before Allow names it (#2122).

      if R.Active and then R.Launched_Count < Max_Launched then
         declare
            use type Rose.Objects.Object_Id;
            Activity : Rose.Words.Word;
            Oid      : Rose.Objects.Object_Id;
         begin
            Kernel_Activity (Process, Activity, Oid);
            if Oid /= 0 then
               R.Launched_Count := R.Launched_Count + 1;
               R.Launched (R.Launched_Count) := Oid;
            end if;
         end;
      end if;

      return Mem.Processes.New_Process (Process, Bank, Transient);
   end New_Process;

   -----------------
   -- Note_Commit --
   -----------------

   procedure Note_Commit is
   begin
      Awaiting_Commit := False;

      --  The log takes batches again, even if it refused one between
      --  mem's part of the checkpoint and the commit.

      Mem.Virtual_Map.End_Checkpoint;
      Mem.Cleaning.Clean;
   end Note_Commit;

   ---------------
   -- On_Signal --
   ---------------

   procedure On_Signal
     (Id   : Rose.Objects.Capability_Identifier;
      Bits : Rose.Words.Word_32)
   is
      pragma Unreferenced (Id);
      use type Rose.Words.Word_32;
   begin
      if (Bits and 2 ** Released_Bit) /= 0 and then not Unsaved_Checkpoint
      then
         Drain_Released;
      end if;

      for Index in 1 .. Grower_Count loop
         if (Bits and 2 ** (First_Growth_Bit + Index - 1)) /= 0 then
            declare
               Item   : Grower_Record renames Growers (Index);
               Grown  : Boolean;
               Params : aliased Rose.Invocation.Invocation_Record;
            begin

               --  The grower isn't waiting on mem, so mem can page out
               --  here to find the frames, though that calls the store.

               Mem.Processes.Grow_Heap_Now (Item.Process, Item.Step, Grown);
               Rose.System_Calls.Initialize_Send
                 (Params, (if Grown then Item.Grown else Item.Refused));
               Rose.System_Calls.Invoke_Capability (Params);
            end;
         end if;
      end loop;
   end On_Signal;

   ----------------
   -- Page_Fault --
   ----------------

   procedure Page_Fault
     (Id       : Rose.Objects.Capability_Identifier;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type)
   is
      pragma Unreferenced (Id);
   begin
      Handle_Fault (Object, Virtual, Physical, Action, May_Wait => True);
      Ask_For_Checkpoint;
   end Page_Fault;

   ------------------
   -- Process_Bank --
   ------------------

   function Process_Bank
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
   begin
      return Mem.Processes.Get_Bank_Cap (Mem.Processes.Find_Process (Id));
   end Process_Bank;

   ---------------------
   -- Processes_Ended --
   ---------------------

   procedure Processes_Ended (Id : Rose.Objects.Capability_Identifier) is
      pragma Unreferenced (Id);
   begin
      if not Unsaved_Checkpoint then
         Drain_Ended;
      end if;
   end Processes_Ended;

   ----------------------
   -- Protection_Fault --
   ----------------------

   procedure Protection_Fault
     (Process : Rose.Objects.Object_Id;
      Address : Rose.Addresses.Virtual_Page_Address;
      Message : String)
   is
      use Rose.Words;
   begin
      Rose.Console_IO.New_Line;
      Rose.Console_IO.Put_Line ("*** mem: protection fault ***");
      Rose.Console_IO.Put ("mem: error pid ");
      Rose.Console_IO.Put (Rose.Words.Word_64 (Process));
      Rose.Console_IO.Put ("; page ");
      Rose.Console_IO.Put (Word (Address) * 4096);
      Rose.Console_IO.Put (": ");
      Rose.Console_IO.Put (Message);
      Rose.Console_IO.New_Line;
      Mem.Processes.Fault_Process
        (Mem.Processes.Get_Process_Id (Process), "protection fault");
   end Protection_Fault;

   -----------------------
   -- Publish_Interface --
   -----------------------

   procedure Publish_Interface
     (Id            : Rose.Objects.Capability_Identifier;
      Interface_Cap : Rose.Capabilities.Capability)
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return;
      end if;

      Mem.Processes.Set_Published_Interface_Cap (Pid, Interface_Cap);
      Rose.Server.Unblock_Endpoint
        (Server, Rose.Interfaces.Processes.Process
          .Published_Interface_Endpoint);
   end Publish_Interface;

   -------------------------
   -- Published_Interface --
   -------------------------

   function Published_Interface
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         Rose.Console_IO.Put_Line
           ("mem: published interface: no such process");
         return 0;
      end if;

      return Cap : constant Rose.Capabilities.Capability :=
        Mem.Processes.Published_Interface_Cap (Pid)
      do
         if Cap = Rose.Capabilities.Null_Capability then
            Rose.Server.Block_Current_Request (Server);
         end if;
      end return;
   end Published_Interface;

   ----------------------
   -- Register_Process --
   ----------------------

   procedure Register_Process
     (Id          : Rose.Objects.Capability_Identifier;
      Process     : Rose.Capabilities.Capability;
      Exec_Base   : Rose.Words.Word;
      Exec_Bound  : Rose.Words.Word;
      Text_Base   : Rose.Words.Word;
      Text_Bound  : Rose.Words.Word;
      Data_Base   : Rose.Words.Word;
      Data_Bound  : Rose.Words.Word;
      Stack_Base  : Rose.Words.Word;
      Stack_Bound : Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      Pid : constant Process_Id :=
                     Mem.Processes.Register_Process
                       (Process, Boot_Module => True);
      function A
        (Value : Rose.Words.Word)
         return Rose.Addresses.Virtual_Page_Address
      is (Rose.Addresses.Virtual_Page_Address (Value));

      Added     : Boolean;
      All_Added : Boolean := True;
      --  mem lays out a boot module's segments itself, so one that is
      --  left out is a bug in mem, and there is no caller to fail.

      Boot_Heap_Bound : constant Rose.Addresses.Virtual_Page_Address :=
                          Rose.Addresses.Virtual_Page_Address
                            (16#4000_0000# / Rose.Limits.Page_Size);
      --  Where a launched program's heap starts (Elf.Loader.Heap_Base):
      --  a boot module's heap can have the address space from the end
      --  of its data up to here, far below its stack (#1511). Until
      --  #1511 it ended where it started, and couldn't grow.

   begin
      Mem.Processes.Add_Nonpersistent_Segment
        (Process       => Pid,
         Virtual_Base  => A (Exec_Base),
         Virtual_Bound => A (Exec_Bound),
         Readable      => True,
         Writable      => False,
         Executable    => True,
         Resizable     => False,
         Success       => Added);
      All_Added := All_Added and then Added;
      Mem.Processes.Add_Nonpersistent_Segment
        (Process       => Pid,
         Virtual_Base  => A (Text_Base),
         Virtual_Bound => A (Text_Bound),
         Readable      => True,
         Writable      => False,
         Executable    => False,
         Resizable     => False,
         Success       => Added);
      All_Added := All_Added and then Added;
      Mem.Processes.Add_Nonpersistent_Segment
        (Process       => Pid,
         Virtual_Base  => A (Data_Base),
         Virtual_Bound => A (Data_Bound),
         Readable      => True,
         Writable      => True,
         Executable    => False,
         Resizable     => False,
         Success       => Added);
      All_Added := All_Added and then Added;

      --  The heap starts empty at the end of the data, and grows when the
      --  module asks through its heap cap, which init copies from mem's
      --  Heap interface with the module's object id as the identifier
      --  (#1511). It can grow up to Boot_Heap_Bound.

      Mem.Processes.Add_Nonpersistent_Segment
        (Process       => Pid,
         Virtual_Base  => A (Data_Bound),
         Virtual_Bound => Boot_Heap_Bound,
         Readable      => True,
         Writable      => True,
         Executable    => False,
         Resizable     => True,
         Success       => Added);
      All_Added := All_Added and then Added;
      Mem.Processes.Add_Nonpersistent_Segment
        (Process       => Pid,
         Virtual_Base  => A (Stack_Base),
         Virtual_Bound => A (Stack_Bound),
         Readable      => True,
         Writable      => True,
         Executable    => False,
         Resizable     => False,
         Success       => Added);
      All_Added := All_Added and then Added;

      if not All_Added then
         Rose.Console_IO.Put_Line
           ("mem: register boot module: a segment was left out");
      end if;
   end Register_Process;

   -------------------------
   -- Release_Replacement --
   -------------------------

   procedure Release_Replacement
     (Id : Rose.Objects.Capability_Identifier)
   is
      use type Rose.Objects.Object_Id;
      R : Replacement_Record renames Current_Replacement;
   begin
      if not Is_Current (Id) then
         return;
      end if;

      --  A replacement that didn't commit fails: the new version ends,
      --  with its fresh bank, and the old one gets its calls (section 7).
      --  The old version takes back its deferred calls' reply caps when
      --  it next serves a call (#879).

      if not R.Committed then
         if R.New_Oid /= 0 then
            declare
               New_Pid : constant Process_Id :=
                 Mem.Processes.Get_Process_Id (R.New_Oid);
            begin
               if New_Pid /= 0 then
                  End_Process (New_Pid, Bank_Gone => False);
               end if;
            end;
         end if;

         if not Kernel_Handover (Release_Calls_Cap, R.Old_Cap) then
            Rose.Console_IO.Put_Line
              ("mem: replacement: cannot release calls");
         end if;
      end if;

      End_Replacement;
   end Release_Replacement;

   --------------------
   -- Remove_Segment --
   --------------------

   procedure Remove_Segment
     (Id           : Rose.Objects.Capability_Identifier;
      Virtual_Base : Rose.Words.Word)
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return;
      end if;

      Mem.Processes.Remove_Segment
        (Process      => Pid,
         Virtual_Base => Rose.Addresses.Virtual_Page_Address (Virtual_Base));
   end Remove_Segment;

   ---------------------
   -- Replace_Process --
   ---------------------

   function Replace_Process
     (Id  : Rose.Objects.Capability_Identifier;
      Old : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Id);
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Capability_Identifier;
      use type Rose.Words.Word_32;
      Activity : Rose.Words.Word;
      Oid      : Rose.Objects.Object_Id;
      Pid      : Process_Id;
   begin
      if Current_Replacement.Active then
         Rose.System_Calls.Delete_Cap (Old);
         return 0;
      end if;

      --  The dirty limit follows the log only once the last checkpoint
      --  has committed, so until then the room is judged against the
      --  limit from before it, which its commit can take to 0 during the
      --  handover. Another process's write would then wait for ever, as
      --  exec's did while it launched the new version (#2233). The
      --  caller tries again, as for room; that checkpoint needs no
      --  asking for.

      if Awaiting_Commit
        and then Mem.Page_Log.Space.Last_Sequence >= Commit_Sequence
      then
         Note_Commit;
      end if;

      if Awaiting_Commit then
         Rose.System_Calls.Delete_Cap (Old);
         Rose.Server.Fail (Rose.Invocation.Request_Would_Block);
         return 0;
      end if;

      --  A handover that needed a checkpoint would never end, since the
      --  kernel takes none until it does, so mem first asks for one if it
      --  hasn't room, and the caller tries again after it (#2122). Mem
      --  can't hold the call until then: it would answer it during the
      --  checkpoint, when the kernel refuses to hold calls.

      if not Has_Room_For_Replacement then
         Room_For_Replacement_Wanted := True;
         Rose.System_Calls.Delete_Cap (Old);
         Rose.Server.Fail (Rose.Invocation.Request_Would_Block);
         return 0;
      end if;

      Kernel_Activity (Old, Activity, Oid);
      Pid := (if Oid = 0 then 0 else Mem.Processes.Get_Process_Id (Oid));

      --  Holding fails during a checkpoint (ADR 0032, section 5).

      if not Mem.Processes.Is_Launched (Pid)
        or else not Kernel_Handover (Hold_Calls_Cap, Old)
      then
         Rose.System_Calls.Delete_Cap (Old);
         return 0;
      end if;

      Last_Replacement_Id := Last_Replacement_Id + 1;
      Current_Replacement :=
        (Launched        => (others => 0),
         Launched_Count  => 0,
         Active          => True,
         Committed       => False,
         Identifier      => Last_Replacement_Id,
         Replacement_Cap =>
           Rose.System_Calls.Server.Create_Endpoint
             (Create_Cap  => Create_Endpoint_Cap,
              Endpoint_Id =>
                Rose.Interfaces.Processes.Replacement.Replacement_Interface,
              Identifier  => Last_Replacement_Id),
         Old_Cap         => Old,
         Old_Pid         => Pid,
         New_Cap         => 0,
         New_Oid         => 0,
         Bank_Cap        => 0);

      return Current_Replacement.Replacement_Cap;
   end Replace_Process;

   ----------------------
   -- Replacement_Bank --
   ----------------------

   function Replacement_Bank
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
   begin
      if not Is_Current (Id) then
         return 0;
      end if;

      if Current_Replacement.Bank_Cap = 0 then
         Current_Replacement.Bank_Cap :=
           Mem.Processes.Parent_Bank (Current_Replacement.Old_Pid);
      end if;
      return Current_Replacement.Bank_Cap;
   end Replacement_Bank;

   -----------------------
   -- Replacement_Ready --
   -----------------------

   function Replacement_Ready
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean
   is
      use type Rose.Words.Word;
      Activity : Rose.Words.Word;
      Unused   : Rose.Objects.Object_Id;
   begin
      if not Is_Current (Id) or else Current_Replacement.Committed then
         return False;
      end if;
      Kernel_Activity (Current_Replacement.Old_Cap, Activity, Unused);
      return Activity = 1;
   end Replacement_Ready;

   ------------------------
   -- Replay_Held_Faults --
   ------------------------

   procedure Replay_Held_Faults is
   begin
      --  A fault that still finds no page fails its process now, rather
      --  than wait for another checkpoint, so nothing is added to the
      --  held faults while they are handled. They are handled in the
      --  order of the processes' entries, not the order they came in.

      if Held_Count = 0 then
         return;
      end if;

      for Pid in 1 .. Mem.Processes.Last_Process loop
         declare
            Found    : Boolean;
            Object   : Rose.Objects.Object_Id;
            Virtual  : Rose.Words.Word;
            Physical : Rose.Words.Word;
            Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type;
         begin
            Mem.Processes.Take_Held_Fault
              (Pid, Found, Object, Virtual, Physical, Action);
            if Found then
               Handle_Fault
                 (Object, Virtual, Physical, Action, May_Wait => False);
            end if;
         end;
      end loop;
      Held_Count := 0;
   end Replay_Held_Faults;

   ----------------------
   -- Request_Heap_Top --
   ----------------------

   procedure Request_New_Bound
     (Id        : Rose.Objects.Capability_Identifier;
      New_Bound : Rose.Words.Word)
   is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         return;
      end if;

      Mem.Processes.Resize_Segment
        (Process      => Pid,
         New_Virtual_Bound =>
           Rose.Addresses.Virtual_Page_Address (New_Bound));
   end Request_New_Bound;

   ----------------------
   -- Retry_Held_Fault --
   ----------------------

   procedure Retry_Held_Fault (Pid : Process_Id) is
      Found    : Boolean;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type;
   begin
      Mem.Processes.Take_Held_Fault
        (Pid, Found, Object, Virtual, Physical, Action);
      if Found then
         if Held_Count > 0 then
            Held_Count := Held_Count - 1;
         end if;
         Handle_Fault (Object, Virtual, Physical, Action, May_Wait => True);
      end if;
   end Retry_Held_Fault;

   --------------------------
   -- Serve_Pending_Faults --
   --------------------------

   procedure Serve_Pending_Faults is
   begin
      Serve_Waiting_Faults (In_Checkpoint => True);
   end Serve_Pending_Faults;

   --------------------------
   -- Serve_Waiting_Faults --
   --------------------------

   procedure Serve_Waiting_Faults (In_Checkpoint : Boolean) is
      use Rose.Interfaces.Processes.Memory;
      use type Rose.Words.Word;
   begin

      --  A fault that isn't served now is held, and its process's entry
      --  has room for it, since a process has one fault at a time.

      loop
         declare
            Found    : Boolean;
            Object   : Rose.Objects.Object_Id;
            Virtual  : Rose.Words.Word;
            Physical : Rose.Words.Word;
            Action   : Rose.Words.Word;
         begin
            Mem.Calls.Next_Pending_Fault
              (Found, Object, Virtual, Physical, Action);
            exit when not Found;
            Handle_Fault
              (Object        => Object,
               Virtual       => Virtual,
               Physical      => Physical,
               Action        =>
                 (if Action = 1 then Write
                  elsif Action = 2 then Execute
                  else Read),
               May_Wait      => True,
               In_Checkpoint => In_Checkpoint);
         end;
      end loop;
   end Serve_Waiting_Faults;

   ----------------------
   -- Set_Checkpointer --
   ----------------------

   procedure Set_Checkpointer
     (Id                 : Rose.Objects.Capability_Identifier;
      Request_Checkpoint : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Id);
   begin
      Keep_Request_Checkpoint (Request_Checkpoint);

      --  A fault held before the cap came, or a table of changes that
      --  filled, asks now.

      Ask_For_Checkpoint;
   end Set_Checkpointer;

   -------------------
   -- Set_Page_Log --
   -------------------

   procedure Set_Page_Log
     (Id  : Rose.Objects.Capability_Identifier;
      Log : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Id);
   begin
      Mem.Page_Log.Set_Cap (Log);

      --  Init connects the log before restore starts any process, so the
      --  limit of changed pages follows the log's free segments before a
      --  restored process can change a page (ADR 0064, section 11). The
      --  table of segment usage is loaded later, when the log is first
      --  used (#2122).

      Mem.Cleaning.Follow_Log_Space (Mem.Page_Log.Space);
   end Set_Page_Log;

   -----------------------
   -- Set_Process_Banks --
   -----------------------

   procedure Set_Process_Banks
     (Id    : Rose.Objects.Capability_Identifier;
      Banks : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Id);
   begin
      Mem.Processes.Set_Process_Banks (Banks);

      --  The store tells mem of processes to end by sending to
      --  Processes_Ended, without waiting.

      Mem.Processes.Set_Ended
        (Rose.Interfaces.Processes.Memory.Server.Get_Processes_Ended_Cap);

      --  It tells mem of released regions by a signal, which isn't lost
      --  when mem is busy (#1297).

      Mem.Processes.Set_Released
        (Rose.System_Calls.Create_Signal_Cap (Released_Bit));
   end Set_Process_Banks;

   -----------------------
   -- Shared_Page_Fault --
   -----------------------

   procedure Shared_Page_Fault
     (Object        : Rose.Objects.Object_Id;
      Pid           : Process_Id;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
      Store_Page    : Rose.Objects.Object_Id;
      Readable      : Boolean;
      Writable      : Boolean;
      Executable    : Boolean;
      Start         : Natural;
      Virtual       : Rose.Words.Word;
      Physical      : Rose.Words.Word;
      Action        : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait      : Boolean)
   is
      use type Rose.Addresses.Physical_Page_Address;
      Found     : constant Rose.Addresses.Physical_Page_Address :=
                    Mem.Shared_Pages.Find (Store_Page);
      Page      : Rose.Addresses.Physical_Page_Address;
      Have_Page : Boolean;
      Mapped    : Boolean;
      Added     : Boolean;
      From_Log  : Boolean;
      pragma Warnings (Off, From_Log);
      --  A shared page is never read from the log.
   begin
      if Found /= 0 then
         Mem.Shared_Pages.Acquire (Found);
         Page := Found;
      else
         Mem.Virtual_Map.Allocate_Page (Page, Have_Page);

         if not Have_Page then
            Mem.Processes.Fault_Process (Pid, "out of memory");
            return;
         end if;

         Mem.Shared_Pages.Add (Store_Page, Page, Added);
         if not Added then
            Mem.Physical_Map.Deallocate_Page (Page);
            Mem.Processes.Fault_Process (Pid, "too many shared pages");
            return;
         end if;

         Mem.Processes.Initialize_Page
           (Process       => Pid,
            Physical_Page => Page,
            Virtual_Page  => Virtual_Page,
            From_Log      => From_Log);
      end if;

      Mem.Virtual_Map.Map
        (Process       => Object,
         Virtual_Page  => Virtual_Page,
         Physical_Page => Page,
         Readable      => Readable,
         Writable      => Writable,
         Executable    => Executable,
         Persistent    => True,
         Success       => Mapped);

      --  The kernel refused the page (#1540): the mapping counted above
      --  is given back, and a page that only it held is freed, as when a
      --  process that mapped it ends.

      if not Mapped then
         declare
            Last     : Boolean;
            Modified : Boolean;
            --  Not looked at: nothing wrote the page through this
            --  mapping, which was never made.
         begin
            Mem.Shared_Pages.Release (Page, Last, Modified);
            if Last then
               Mem.Physical_Map.Deallocate_Page (Page);
            end if;
         end;
         Wait_For_Kernel_Heap
           (Pid, Object, Virtual, Physical, Action, May_Wait);
         return;
      end if;

      Mem.Processes.Resume_Process (Pid);
      Mem.Processes.Count_Fault
        (Pid,
         (if Found /= 0 then Mem.Processes.Cached_Fault
          else Mem.Processes.Region_Fault),
         Rose.Trace.Ticks - Start);
   end Shared_Page_Fault;

   ----------------
   -- Signal_Cap --
   ----------------

   function Signal_Cap
     (Id     : Rose.Objects.Capability_Identifier;
      Signal : Rose.Words.Word_32)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid = 0 then
         Rose.Server.Fail (Rose.Invocation.Invalid_Object);
         return Rose.Capabilities.Null_Capability;
      end if;

      return Cap : constant Rose.Capabilities.Capability :=
        Mem.Processes.Get_Signal_Cap (Pid, Signal)
      do
         if Cap = Rose.Capabilities.Null_Capability then
            Rose.Server.Fail;
         end if;
      end return;
   end Signal_Cap;

   -------------------
   -- Signal_Growth --
   -------------------

   function Signal_Growth
     (Id      : Rose.Objects.Capability_Identifier;
      Step    : Rose.Words.Word;
      Grown   : Rose.Capabilities.Capability;
      Refused : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      Pid    : constant Process_Id := Mem.Processes.Find_Process (Id);
      Signal : Rose.Capabilities.Capability;
   begin
      if Pid = 0
        or else Grower_Count = Max_Growers
        or else Step not in 1 .. Mem.Processes.Max_Grow_Pages
        or else (for some Item of Growers (1 .. Grower_Count) =>
                   Item.Process = Pid)
      then
         Rose.System_Calls.Delete_Cap (Grown);
         Rose.System_Calls.Delete_Cap (Refused);
         Rose.Server.Fail;
         return Rose.Capabilities.Null_Capability;
      end if;

      Signal :=
        Rose.System_Calls.Create_Signal_Cap
          (First_Growth_Bit + Grower_Count);

      if Signal = Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Grown);
         Rose.System_Calls.Delete_Cap (Refused);
         Rose.Server.Fail;
         return Rose.Capabilities.Null_Capability;
      end if;

      Grower_Count := Grower_Count + 1;
      Growers (Grower_Count) :=
        (Process => Pid,
         Step    => Natural (Step),
         Grown   => Grown,
         Refused => Refused);
      return Signal;
   end Signal_Growth;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Start_Paging_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.Server.Start_Server (Server);
   end Start_Server;

   -------------
   -- Suspend --
   -------------

   procedure Suspend (Id : Rose.Objects.Capability_Identifier) is
      Pid : constant Process_Id := Mem.Processes.Find_Process (Id);
   begin
      if Pid /= 0 then
         Mem.Processes.Set_Suspended (Pid, True);
      end if;
   end Suspend;

   ------------------
   -- Swap_Records --
   ------------------

   function Swap_Records
     (Id     : Rose.Objects.Capability_Identifier;
      First  : Rose.Capabilities.Capability;
      Second : Rose.Capabilities.Capability)
      return Boolean
   is
      pragma Unreferenced (Id);
      use type Rose.Objects.Object_Id;
      use type Rose.Words.Word;
      First_Activity  : Rose.Words.Word;
      Second_Activity : Rose.Words.Word;
      First_Oid       : Rose.Objects.Object_Id;
      Second_Oid      : Rose.Objects.Object_Id;
      First_Pid       : Process_Id;
      Second_Pid      : Process_Id;
   begin
      Kernel_Activity (First, First_Activity, First_Oid);
      Kernel_Activity (Second, Second_Activity, Second_Oid);
      Rose.System_Calls.Delete_Cap (First);
      Rose.System_Calls.Delete_Cap (Second);

      First_Pid := Mem.Processes.Get_Process_Id (First_Oid);
      Second_Pid := Mem.Processes.Get_Process_Id (Second_Oid);

      --  Both processes wait to receive, so neither waits for mem to
      --  answer a fault, which mem would answer from the other's record
      --  once they are swapped, and neither has a fault held for the
      --  next checkpoint. A replacement swaps its own records.

      if First_Oid = 0
        or else Second_Oid = 0
        or else First_Oid = Second_Oid
        or else not Mem.Processes.Is_Launched (First_Pid)
        or else not Mem.Processes.Is_Launched (Second_Pid)
        or else First_Activity /= 1
        or else Second_Activity /= 1
        or else Current_Replacement.Active
      then
         return False;
      end if;

      Mem.Processes.Swap_Records (First_Pid, Second_Pid);
      return True;
   end Swap_Records;

   --------------------------
   -- Take_Physical_Memory --
   --------------------------

   procedure Take_Physical_Memory
     (Id     : in     Rose.Objects.Capability_Identifier;
      Size   : in     Rose.Words.Word;
      Start  :    out Rose.Words.Word;
      Amount :    out Rose.Words.Word)
   is
      pragma Unreferenced (Id);
      Taken_Start  : Rose.Addresses.Physical_Address;
      Taken_Amount : Rose.Addresses.Physical_Bytes;
   begin

      --  The free pages are what the kernel's heap can have, so first make
      --  sure there are some, as a page fault would (#973). They may be
      --  scattered, so the kernel is given the longest run there is, if
      --  there is none as long as it asked for (#1051). It asks again
      --  when it needs more.

      Mem.Virtual_Map.Keep_Reserve;
      Mem.Physical_Map.Take_Memory
        (Rose.Addresses.Physical_Bytes (Size), Taken_Start, Taken_Amount);

      --  And again after: the kernel may have taken every free page,
      --  and mem's own tables grow only from free pages. A launch that
      --  needed a page for the process table was refused when this left
      --  none, although mem had thousands of clean pages to drop (#1562).

      Mem.Virtual_Map.Keep_Reserve;

      --  The kernel adds nothing to its heap for an amount of zero, and
      --  asks no more until a checkpoint has ended. Nothing is written
      --  to the console here: this can happen while mem is paging, and
      --  the console can wait on mem (#971).

      Start := Rose.Words.Word (Taken_Start);
      Amount := Rose.Words.Word (Taken_Amount);
   end Take_Physical_Memory;

   ------------------------
   -- Unsaved_Checkpoint --
   ------------------------

   function Unsaved_Checkpoint return Boolean is
      use type Rose.Words.Word;
      Running : constant Rose.Words.Word := Mem.Calls.Running_Checkpoint;
   begin
      if Running /= 0 and then Running /= Saved_Checkpoint then
         Rose.Console_IO.Put ("mem: checkpoint ");
         Rose.Console_IO.Put (Natural (Running));
         Rose.Console_IO.Put_Line
           (" is not saved yet: queued processes end after it");
         return True;
      end if;
      return False;
   end Unsaved_Checkpoint;

   --------------------------
   -- Wait_For_Kernel_Heap --
   --------------------------

   procedure Wait_For_Kernel_Heap
     (Process  : Process_Id;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type;
      May_Wait : Boolean)
   is
      use type Rose.Capabilities.Capability;
   begin
      if May_Wait and then Request_Checkpoint_Cap /= 0 then
         Hold_Fault (Process, Object, Virtual, Physical, Action);
      else
         Mem.Processes.Fault_Process
           (Process, "no kernel heap for a page table");
      end if;
   end Wait_For_Kernel_Heap;

end Mem.Server;
