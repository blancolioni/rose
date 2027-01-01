with Rose.Addresses;
with Rose.Cap_Readings;
with Rose.Capabilities.Layout;
with Rose.Invocation;
with Rose.Process_Readings;
with Rose.Signals;
with Rose.Words;

with Rose.Kernel.Accounts;

private with Rose.Kernel.Arch;
private with Rose.Kernel.Cap_Tables;
private with Rose.Kernel.Derivations;
private with Rose.Kernel.Interrupts;
private with Rose.Kernel.Limits;
private with Rose.Kernel.Page_Table;

package Rose.Kernel.Processes is

   Process_Table_Heap_Size : constant Rose.Addresses.Physical_Bytes;
   Process_Priority_Count  : constant := 16;

   type Process_State is
     (Available, Starting, Ready,
      Running, Blocked, Interrupted, Faulted, Killed);

   type Process_Priority is range 1 .. Process_Priority_Count;

   type Process_Id is private;
   Null_Process_Id : constant Process_Id;

   Idle_Process_Id : constant Process_Id;
   --  The kernel's idle process, which is always ready to run.

   function To_Process_Id
     (Oid : Rose.Objects.Object_Id)
      return Process_Id;
   --  The process whose object id is Oid, or Null_Process_Id if there is
   --  none: Oid is not a process's object id, or that process has gone.

   function To_Object_Id
     (Pid : Process_Id)
      return Rose.Objects.Object_Id;

   function New_Process
     (Name       : String;
      Transient  : Boolean;
      Would_Wait : out Boolean)
     return Process_Id;
   --  A Transient process is never saved in a checkpoint (#524): its
   --  entry doesn't have the Persistent flag, as a boot module's doesn't.
   --  Null_Process_Id if the process table is full, or if the kernel's
   --  heap is too low for another process (#1286). Would_Wait is True if
   --  the heap is low but mem has been asked for more and hasn't said
   --  that it has none: the launch can be tried again (#1546).

   procedure Start_Process
     (Process : Process_Id;
      Address : Rose.Words.Word);

   procedure Kill_Process
     (Process : Process_Id);

   function Is_Suspended (Pid : Process_Id) return Boolean;
   --  True if Pid is suspended: it isn't scheduled, whatever its state,
   --  until it is continued (ADR 0006, section 3; #1074).

   procedure Set_Suspended
     (Process   : Process_Id;
      Suspended : Boolean);
   --  Suspend Process, or continue it. A suspended process keeps its
   --  state: one that is given a reply, or is woken, is ready but isn't
   --  chosen, and goes on from there when it is continued. Suspension is
   --  a process flag, so a checkpoint saves it.

   function Traces
     (Process : Process_Id;
      Flag    : Rose.Words.Word)
      return Boolean;
   --  True if the kernel logs Process's events of the kind Flag, one of
   --  Rose.Trace_Flags' bits: the command line's flag for it is on, or
   --  Process has the flag (ADR 0083, section 1; #2426). Process need
   --  not be valid: then only the command line counts.

   function Trace_Flags (Process : Process_Id) return Rose.Words.Word;
   --  Process's own trace flags, as Rose.Trace_Flags' bits.

   procedure Set_Trace_Flags
     (Process : Process_Id;
      Flags   : Rose.Words.Word);
   --  Set Process's own trace flags to those of Rose.Trace_Flags' bits
   --  in Flags.

   procedure Inherit_Trace
     (Child   : Process_Id;
      Creator : Process_Id);
   --  Child, which Creator has just made, starts with Creator's trace
   --  flags if they include Children, or else with those of the process
   --  whose call Creator serves, if theirs do: a command that petal
   --  launches is created by exec, while it serves petal's call (ADR
   --  0083, section 1).

   procedure Set_Current_Invocation
     (Invocation : Rose.Invocation.Invocation_Record);

   procedure Start_Invocation (Pid : Process_Id);
   --  Pid has started an invocation, so any receive it made before is
   --  over: it is not receiving until this invocation receives (#1229).
   --  Invoke_Capability calls it before the cap's handler.

   procedure Inherit_Account
     (Child   : Process_Id;
      Creator : Process_Id);
   --  Child, which Creator has just made, is charged to Creator's account:
   --  the account that Creator serves, if any, or else the one it is
   --  charged to (ADR 0081, section 2; #2364).

   procedure Stop_Serving (Pid : Process_Id);
   --  Pid serves no account now: it has replied, it receives again, or,
   --  for mem, it has resumed the process whose fault it served (ADR 0081,
   --  section 3; #2364).

   procedure Charge_Account
     (Pid     : Process_Id;
      Account : Rose.Kernel.Accounts.Account_Reference);
   --  Pid is charged to Account until Stop_Charging, for a span of its own
   --  work (ADR 0081, section 2; #2365).

   procedure Stop_Charging (Pid : Process_Id);
   --  Pid is charged again to what it was charged to before Charge_Account,
   --  if it was charged by it.

   procedure Get_Current_Invocation
     (Pid        : Process_Id;
      Invocation : out Rose.Invocation.Invocation_Record);

   procedure Get_Process_Name
     (Pid  : Process_Id;
      Name : out String;
      Last : out Natural);

   function Create_Cap
     (Pid : Process_Id)
      return Rose.Capabilities.Capability;

   procedure Create_Caps
     (Pid   : Process_Id;
      Caps  : out Rose.Capabilities.Capability_Array);
   --  Fill caps with new capabilities.  If any cannot be allocated,
   --  then none will be, and then first element of Caps will be zero.

   procedure Copy_Cap
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Cap             : Rose.Capabilities.Capability);

   function New_Cap
     (For_Process_Id : Process_Id;
      Layout         : Rose.Capabilities.Layout.Capability_Layout)
      return Rose.Capabilities.Capability;

   function Free_Cap_Count (Pid : Process_Id) return Natural;
   --  The number of caps that Pid can still create: the slots of its table
   --  that are not in use (#1131). It looks at every slot up to the last
   --  one in use.

   function Has_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Boolean;

   procedure Get_Cap
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Layout : out Rose.Capabilities.Layout.Capability_Layout);

   function Cap_Type
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Layout.Capability_Type;

   procedure Rescind_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability);
   --  Make every copy of Cap that was not derived from it invalid.  If Cap
   --  was derived (Derive_Cap), only it and what was derived from it are
   --  made invalid, and Cap goes on to a new derivation that is valid.

   procedure Derive_Cap
     (Pid     : Process_Id;
      Cap     : Rose.Capabilities.Capability;
      New_Cap : out Rose.Capabilities.Capability;
      Error   : out Rose.Invocation.Invocation_Error);
   --  A copy of Cap, in a new capability of Pid, that is rescinded on its
   --  own.  New_Cap is the null capability, and Error says why, if Cap is
   --  not a capability of Pid or is not valid, if it is eight levels
   --  down already, or if there is no capability or record to make.

   procedure Delete_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability);

   procedure Discard_Cap
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability);
   --  Delete Cap, which Pid gives up with the Delete cap. If it is a reply
   --  cap whose caller is waiting for the reply, the call fails with
   --  Closed: a single-use cap is moved, not copied (#864), so no one
   --  else holds it, and the caller would otherwise wait for good (#879).
   --  The caller's buffer is then unmapped from the server that has it.

   procedure Set_Cap
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Layout : Rose.Capabilities.Layout.Capability_Layout);

   function Current_State
     (Pid : Process_Id)
      return Process_State;

   function Blocked
     (Pid : Process_Id)
      return Boolean;

   function Is_Valid_Entry
     (Source_Cap          : Rose.Capabilities.Layout.Capability_Layout;
      Destination_Process : Process_Id)
      return Boolean;

   function Is_Valid_Endpoint_Index
     (Pid            : Process_Id;
      Endpoint_Index : Rose.Objects.Endpoint_Index)
      return Boolean;

   function Is_Blocked_On_Endpoint
     (Pid            : Process_Id;
      Endpoint_Index : Rose.Objects.Endpoint_Index)
      return Boolean;

   function Is_Blocked_On_Reply
     (Pid : Process_Id)
      return Boolean;

   procedure Wait_For_Reply (Pid : Process_Id);

   procedure Start_Call
     (Pid    : Process_Id;
      Number : out Rose.Objects.Call_Number);
   --  Number a new call by the process Pid, for its reply cap. A reply
   --  through a cap for any earlier call is dropped (#1076).

   function Is_Current_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean;
   --  Whether Number is the number of the process's latest call.

   --  Open calls (ADR 0043, section 3; #1068). A call made with the
   --  Open_Call flag takes one of the process's open-call slots. It is
   --  Sending until the receiver has it, while the process waits as for
   --  any call; then Open, and the process goes on with the call number;
   --  then Replied, when the reply, or an error that ends the call, is
   --  held in the slot until the process receives on every endpoint.

   function Has_Free_Open_Call (Pid : Process_Id) return Boolean;
   --  Whether the process has a slot for another open call.

   procedure Start_Open_Call
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record;
      Number : out Rose.Objects.Call_Number)
   with Pre => Has_Free_Open_Call (Pid);
   --  Number a new call, as Start_Call does, and take a slot for it, in
   --  which the caps that Params asks for in the reply are kept. The
   --  process waits to send it until Open_Call_Sent or Cancel_Open_Call.

   function Is_Sending_Open_Call (Pid : Process_Id) return Boolean;
   --  Whether the process is waiting for a receiver to take an open call.

   function Is_Open_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean;
   --  Whether Number is an open call of the process that a receiver has,
   --  and that has no reply yet.

   procedure Cancel_Open_Call (Pid : Process_Id);
   --  The open call that the process is sending failed: its slot is free.

   procedure Hold_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Number          : Rose.Objects.Call_Number;
      Params          : Rose.Invocation.Invocation_Record)
   with Pre => Is_Open_Call (To_Process_Id, Number);
   --  The reply to an open call: the caps that it sends move to the
   --  caller as for any reply, and the reply is held in the call's slot.
   --  A caller that is receiving on every endpoint gets it now.

   function Has_Held_Reply
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  Whether a receive on Endpoint returns a held reply: only a receive
   --  on every endpoint (0) does.

   procedure Send_Held_Reply (Pid : Process_Id)
   with Pre => Has_Held_Reply (Pid, 0);
   --  Give the process, which is blocked in a receive on every endpoint,
   --  its oldest held reply, with the call number in Identifier, and
   --  free the call's slot.

   --  Pausable calls (ADR 0006, section 5, as amended by #2482). A call
   --  with the status Pausable is made as an open call whose slot is
   --  marked paused, and its caller waits for it as for any call. Once
   --  the receiver has it, the caller goes on waiting, in Wait_Paused. A
   --  signal that the process handles returns Signalled from the wait,
   --  or Not_Sent from a call that the receiver hasn't taken, which is
   --  withdrawn. The paused call's reply is held in its slot, and only
   --  Wait_Paused takes it: a receive on every endpoint doesn't.

   function Has_Paused_Call (Pid : Process_Id) return Boolean;
   --  Whether the process has a pausable call that hasn't returned its
   --  reply. It can have only one.

   procedure Mark_Paused (Pid : Process_Id)
   with Pre => Is_Sending_Open_Call (Pid);
   --  The open call that the process is sending is pausable.

   procedure Wait_Paused (Pid : Process_Id)
   with Pre => Has_Paused_Call (Pid);
   --  The process waits for its paused call: it is given the reply if it
   --  is held, or Signalled if it has signals that it handles, and
   --  otherwise it blocks until one of them comes.

   function Create_Endpoint
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index;
   --  returns the new endpoint index, or 0 if it can't be created

   function Find_Endpoint
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index;

   function Require_Endpoint
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index;
   --  returns endpoint index of given endpoint, creates
   --  a new one if necessary

   function Create_Endpoint_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;

   function Find_Endpoint_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;

   type Endpoint_Id_Array is
     array (Positive range <>) of Rose.Objects.Endpoint_Id;

   procedure Declare_Members
     (Pid   : Process_Id;
      Ids   : Endpoint_Id_Array;
      Error : out Rose.Invocation.Invocation_Error);
   --  Ids (Ids'First) is an interface's endpoint id, and the rest are its
   --  members' (ADR 0075, section 2). Each must be one of Pid's
   --  registered endpoints, or Error is Invalid_Endpoint and nothing is
   --  declared. Otherwise the members join the interface's set, and the
   --  interface has declared members, even if Ids has no others. Pid's
   --  member page is made the first time: Error is Request_Would_Block if
   --  the kernel heap has no room for it yet, and the call can be made
   --  again once mem has answered. Error is OK if it was done.

   function Has_Members
     (Pid             : Process_Id;
      Interface_Index : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  True if Pid's endpoint Interface_Index has declared members, and
   --  can be bound.

   function Endpoint_Rescinded_Count
     (Pid   : Process_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Objects.Rescinded_Count;
   --  The rescinded count of Pid's endpoint Index, which the caps that
   --  reach it have to carry to be valid.

   function Member_Index
     (Pid             : Process_Id;
      Interface_Index : Rose.Objects.Endpoint_Index;
      Member          : Rose.Objects.Endpoint_Id)
      return Rose.Objects.Endpoint_Index;
   --  The index of Pid's endpoint Member, if it is in the set of the
   --  interface at Interface_Index, and 0 if not.

   procedure Set_Receive_Cap
     (Pid : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index;
      Receive_Cap : Rose.Capabilities.Capability);
   --  Record Receive_Cap as the receive cap of the process's registered
   --  endpoint Endpoint. Nothing is recorded for an index that is not a
   --  registered endpoint.

   function Find_Receive_Cap
     (Pid        : Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;

   function Current_Receive_Cap
     (Pid : Process_Id)
     return Rose.Capabilities.Capability;

   procedure Set_Current_State
     (Pid : Process_Id;
      State   : Process_State);

   procedure Send_Cap
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Sender_Cap      : Rose.Capabilities.Capability;
      Receiver_Cap    : Rose.Capabilities.Capability;
      Params          : Rose.Invocation.Invocation_Record);

   type Message_Kind is
     (Call, Signals, Interrupt, Timeout, Unknown);
   --  What a message sent with Send_To_Endpoint is: a call from a
   --  process, or one of the messages the kernel sends itself. It is
   --  kept with a queued message, so that a message lost from the queue
   --  can be named (#1014). Unknown is a message queued before a restore.

   procedure Send_To_Endpoint
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Sender_Cap      : Rose.Capabilities.Capability;
      Endpoint        : Rose.Objects.Endpoint_Index;
      Identifier      : Rose.Objects.Capability_Identifier;
      Params          : Rose.Invocation.Invocation_Record;
      Kind            : Message_Kind := Call);

   function Takes_Message_Now
     (Pid : Process_Id)
      return Boolean;
   --  True if Send_To_Endpoint would give Pid a message at once, because
   --  it is blocked in a receive, rather than queue it. An interrupt that
   --  Pid can't take now waits with its handler instead (#2016).

   procedure Send_Reply
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Number          : Rose.Objects.Call_Number;
      Params          : Rose.Invocation.Invocation_Record);
   --  Reply to the process To_Process_Id, if it is waiting for the reply
   --  to its call Number. A reply to an earlier call is dropped: the
   --  caller has gone on to another (#1076).

   procedure Wait_For_Receiver
     (Waiting_Process_Id   : Process_Id;
      Receiving_Process_Id : Process_Id;
      Endpoint             : Rose.Objects.Endpoint_Index;
      Identifier           : Rose.Objects.Capability_Identifier;
      Params               : Rose.Invocation.Invocation_Record);

   procedure Receive
     (Receiver_Id : Process_Id;
      Params      : Rose.Invocation.Invocation_Record);

   procedure Receive_Any
     (Receiver_Id : Process_Id;
      Params      : Rose.Invocation.Invocation_Record);

   function Has_Queued_Message
     (Process  : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index)
      return Boolean;

   procedure Send_Queued_Message
     (Process : Process_Id);

   function Has_Pending_Memory_Request
     (Receiver : Process_Id)
      return Boolean;
   --  True if Receiver is mem, and a page fault, a request for heap
   --  memory or an exit waits for it to receive (#270, #697).

   procedure Send_Pending_Memory_Request;
   --  Give mem the request for heap memory if there is one, or else the
   --  next pending page fault or exit.

   function Has_Pending_Fault return Boolean;

   function Running_Checkpoint return Rose.Words.Word;
   --  The number of the checkpoint that is running, from 1 for the first
   --  since boot, or 0 outside a checkpoint. Mem uses it to tell that the
   --  kernel has taken a snapshot that mem hasn't saved its part of yet
   --  (#1959).
   --  True if a process has a page fault that waits for mem to receive
   --  (Fault_Pending). While mem writes a checkpoint, it takes them with
   --  Take_Pending_Fault (ADR 0030, section 7, as amended by #1336).

   procedure Take_Pending_Fault
     (Params : in out Rose.Invocation.Invocation_Record);
   --  Add to Params, which is a reply, the next pending page fault, after
   --  the one taken or sent last, and clear its Fault_Pending: a word that
   --  is 1, then the words that Send_Page_Fault sends, the process's
   --  object id, the page, the frame if it is mapped or else 0, and the
   --  access, 0 to read, 1 to write and 2 to execute. Add a word that is
   --  0 if no fault is pending.

   procedure Exit_Process (Pid : Process_Id);
   --  Pid has called the kernel's exit cap. A process that mem knows is
   --  ended by mem, through its Process interface's Exit_Process, as a
   --  program that exits through mem is, so that mem frees its memory
   --  before it kills the process. The kernel ends any other process
   --  itself (#697).

   --  Signals (ADR 0006, #708). Each process has 32 signal bits. Bits 8
   --  to 31 are its own, and it gives out caps that set them (signal
   --  caps). A bit stays set until the process is told, when it next
   --  receives, on any endpoint or on its Signalled endpoint: one message
   --  from the kernel, Signalled.Signal, carries every bit that is set,
   --  and clears them. Bits 0 to 7 are the named signals (Rose.Signals,
   --  #1075). Whoever holds a process's kernel cap can make signal caps
   --  for its Interrupt and Terminate, and the process says which named
   --  signals it handles.

   subtype Signal_Bit is Rose.Signals.Signal_Bit;
   subtype Named_Signal is Rose.Signals.Named_Signal;
   subtype Own_Signal is Rose.Signals.Own_Signal;

   procedure Send_Signal
     (Process : Process_Id;
      Bit     : Signal_Bit);
   --  A signal cap for Bit of Process has been invoked. One of the
   --  process's own bits, or a named signal that it handles, is set
   --  (Raise_Signal). A named signal that it doesn't handle has its
   --  default action instead, and its bit isn't set: Interrupt and
   --  Terminate end the process as its own exit does, so that mem frees
   --  it (Exit_Process). Stop suspends the process, as Set_Suspended
   --  does, except the idle process (#1622). Restored is ignored. A
   --  process that has ended is left as it is.
   --
   --  An Interrupt that the process handles also cuts short what it is
   --  waiting for (#1076). A call it is blocked in is cancelled and
   --  returns Interrupted, and the server's reply is dropped when it
   --  comes. A receive that can't take the Signalled message returns
   --  Interrupted. One that can gets the message, as a Rose.Server loop
   --  expects. A process that isn't blocked has its next blocking call
   --  or receive refused instead (Check_Interrupt).

   procedure Check_Interrupt
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Record;
      Refuse : out Boolean);
   --  Pid is invoking Cap with Params. Refuse is True if an Interrupt
   --  that Pid handles arrived while it wasn't blocked, and this is a
   --  blocking call, or a blocking receive that can't take the Signalled
   --  message: the invocation is to fail with Interrupted. That, or a
   --  receive that takes the message, uses up the interrupt. Replies,
   --  sends that don't wait, and the kernel's caps go through, so that
   --  the process can still answer its callers and exit (#1076).

   procedure Raise_Signal
     (Process : Process_Id;
      Bit     : Signal_Bit);
   --  Set Bit, and tell Process at once if it is waiting to receive.

   procedure Handle_Signal
     (Process : Process_Id;
      Bit     : Named_Signal);
   --  From now on, Process handles the named signal Bit: a signal cap for
   --  it sets the bit, and its default action isn't taken. Saved in
   --  checkpoints.

   function Handles_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
      return Boolean;
   --  True if Process handles the named signal Bit.

   procedure Ignore_Signal
     (Process : Process_Id;
      Bit     : Named_Signal);
   --  From now on, Process ignores the named signal Bit: Send_Signal
   --  drops it, so that nothing is cancelled and the process sees nothing
   --  (#1663). The caller refuses Terminate. Saved in checkpoints.

   function Ignores_Signal
     (Process : Process_Id;
      Bit     : Named_Signal)
      return Boolean;
   --  True if Process ignores the named signal Bit, so that Send_Signal
   --  would drop it (#1663). False for a process that has ended. A signal
   --  cap's reply says so, so that the console knows whether Ctrl-C
   --  reached anything (#1579).

   function Take_Interrupt
     (Process : Process_Id)
      return Boolean;
   --  True if an Interrupt has reached Process since it last took one:
   --  its Interrupt_Pending flag or its Interrupt signal bit is set. Both
   --  are cleared, so that its next blocking invocation isn't refused,
   --  and its handler isn't told again at its next receive (#1664).

   function Has_Pending_Signals
     (Process  : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  True if Process has signal bits set, has a Signalled endpoint, and
   --  Endpoint is 0 (any) or that endpoint.

   procedure Send_Signals
     (Process : Process_Id);
   --  Send Signalled.Signal to Process, with its signal bits, and clear
   --  them. With the Restored bit come the reply caps that the restore
   --  deleted, in the words after the bits (#1114, #1077).

   function Next_Blocked_Sender
     (Receiver_Id : Process_Id;
      Endpoint    : Rose.Objects.Endpoint_Index)
      return Process_Id;
   --  Take the first process waiting to send to Receiver_Id on Endpoint
   --  (any, if 0) off its queue. Its buffer was checked when it called,
   --  but its pages can have changed while it waited: a checkpoint makes
   --  them read-only, and mem can unmap them. So they are checked again
   --  with Check_Buffer_Pages, and a sender that fails is skipped: the
   --  reply cap its call made in Receiver_Id is deleted, and its call is
   --  made again when mem has mapped the page (#768). A sender whose
   --  buffer Receiver_Id has no shared slots for (Can_Lend_Buffer) is
   --  skipped too, and its call fails with Request_Would_Block (#1910).
   --  Null_Process_Id if no sender is waiting. Receiver_Id's current
   --  invocation is the receive that takes the call.

   procedure Unblock_And_Send
     (From_Process_Id : Process_Id;
      To_Process_Id   : Process_Id;
      Receiver_Params : Rose.Invocation.Invocation_Access);

   procedure Return_Error
     (Params : Rose.Invocation.Invocation_Access;
      Error  : Rose.Invocation.Invocation_Error;
      Data   : Rose.Words.Word := 0);

   function Current_Process_Id return Process_Id;
   function Current_Object_Id return Rose.Objects.Object_Id;

   function Use_Tick return Boolean;
   --  current process uses up a tick.  Return True if it has
   --  no ticks left

   function Is_Valid_Process_Id
     (Id : Process_Id)
      return Boolean;

   function Is_Active_Process_Id
     (Id : Process_Id)
      return Boolean;

   function Is_Available_Process_Id
     (Id : Process_Id)
      return Boolean;

   function Is_Boot_Module
     (Id : Process_Id)
      return Boolean;

   procedure Copy_Cap_Layout
     (From_Process_Id : Process_Id;
      From_Cap        : Rose.Capabilities.Capability;
      To_Process_Id   : Process_Id;
      To_Cap          : Rose.Capabilities.Capability);

   procedure Set_Cap_Id
     (Pid    : Process_Id;
      Cap    : Rose.Capabilities.Capability;
      Cap_Id : Rose.Objects.Capability_Identifier);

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
      Cache_Disable : Boolean := False);
   --  Cache_Disable maps the page uncached, for a device's registers
   --  (Rose.Kernel.Page_Table.Map_Page, #1776).

   function Can_Map_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean;
   --  False if mapping Virtual_Page into Pid needs a new page table, and
   --  the kernel's heap has less than it keeps for its own needs: the
   --  kernel then asks mem for more heap. Mem's mappings are checked so,
   --  and refused rather than panic when the heap is exhausted (#1540).
   --  A page table that the heap keeps for Pid (Tables_Owed) needs only
   --  a free page (#1546).

   procedure Unmap_Page
     (Pid           : Process_Id;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address);

   procedure Unmap_Invocation_Buffer
     (From_Pid, To_Pid : Process_Id;
      Number           : Rose.Objects.Call_Number);
   --  From_Pid is done with the buffer of To_Pid's call Number: its slots
   --  for it go back to From_Pid's own page. If Number is an open call,
   --  only its slots go; otherwise every slot for To_Pid that isn't an
   --  open call's, since a caller has one call at a time besides its open
   --  calls (#972, #1068).

   function Is_Pinned_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean;
   --  True if Virtual_Page is a page of the buffer that Pid has lent to a
   --  server in its call in progress, which the server maps in a shared
   --  slot (#519). The memory server must not unmap it (#972).

   function Is_User_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean;
   --  True if Virtual_Page is mapped in Pid, and Pid can reach it from
   --  user mode.

   function Is_Writable_User_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Boolean;
   --  True if Virtual_Page is mapped in Pid, and Pid can write it from
   --  user mode.

   procedure Fault_Call
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address;
      Is_Mapped    : Boolean;
      Write        : Boolean);
   --  The call that Pid is making needs Virtual_Page of its buffer, which
   --  is not mapped, or is mapped read-only and Write is True (#713).
   --  Give mem the page fault that Pid would have taken if it had used
   --  the page itself, and make the call again when mem resumes Pid. The
   --  call has done nothing yet: an open call that waited for its
   --  receiver gives its slot back, and takes another when it is made
   --  again (#2068).

   procedure Check_Reply_Record
     (Pid      : Process_Id;
      Writable : out Boolean);
   --  Pid is about to be given the reply to its call, which is copied
   --  into its invocation record. Writable is True if each page of the
   --  record is a user page that Pid can write. The record was checked
   --  when Pid called, but mem can have unmapped a page since, and a
   --  record in a read-only page passes that check (#715). If not, the
   --  reply is held: Pid is interrupted, mem is given the write fault
   --  that Pid would have taken writing the record itself, and the reply
   --  is copied when mem resumes Pid.
   --
   --  The pages of a writable buffer that Pid lent with the call are
   --  checked in the same way. The server wrote them through its shared
   --  slot, so mem saw no write fault. If a checkpoint has made a page
   --  clean since Pid called, it is read-only again, and the write fault
   --  puts it back on mem's dirty list before Pid can see the data
   --  (#716).

   procedure Check_Buffer_Pages
     (Pid    : Process_Id;
      Params : Rose.Invocation.Invocation_Record;
      Mapped : out Boolean);
   --  Mapped is True if Params sends no buffer, or if each page of its
   --  buffer is a user page of Pid, and writable if the buffer is. If not,
   --  Fault_Call has been called for the first page that is not. The
   --  buffer is in user memory: Rose.Kernel.Invocation checked its range
   --  when Pid called.

   function Buffer_Pages
     (Params : Rose.Invocation.Invocation_Record)
      return Natural;
   --  The pages that the buffer that Params sends touches, from its first
   --  byte to its last, as Send_Cap shares them (#1649): 0 if it sends
   --  none.

   function Can_Lend_Buffer
     (Sender   : Process_Id;
      Receiver : Process_Id;
      Params   : Rose.Invocation.Invocation_Record;
      Waited   : Boolean := False)
      return Boolean;
   --  False if delivering Sender's call Params to Receiver now would lend
   --  Receiver a buffer, and Receiver has no run of shared slots for it,
   --  free or held. The slots are the receiver's, and all its callers
   --  share them, so a server that holds calls with large buffers can
   --  have none: the call then fails with Request_Would_Block and isn't
   --  delivered, rather than stop the kernel (#1910). It says so on the
   --  console when it is False, and whether the call Waited for the
   --  receiver. Receiver's current invocation is the receive that would
   --  take the call, which says whether it expects a buffer (#2).

   function Has_Checked_Record
     (Pid     : Process_Id;
      Address : Rose.Addresses.Virtual_Address)
      return Boolean;
   --  True if an invocation record at Address passed the check for Pid,
   --  and no page table has changed since, so that it still would (#717).

   procedure Set_Checked_Record
     (Pid     : Process_Id;
      Address : Rose.Addresses.Virtual_Address);
   --  Remember that an invocation record at Address has passed the check
   --  for Pid.

   function Mapped_Physical_Page
     (Pid          : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Rose.Addresses.Physical_Page_Address;
   --  The frame that Virtual_Page is mapped to in Pid, or 0 if it is not
   --  present (#768).

   function Directory_Page
     (Pid : Process_Id)
      return Rose.Addresses.Physical_Address;

   procedure Expand_Heap
     (Amount : Rose.Addresses.Physical_Bytes);
   --  Ask mem for Amount more of the kernel's heap, unless a request is
   --  already pending, or mem has refused one since the last checkpoint.
   --  If the heap has no room for another region, the request is refused
   --  at once, as if mem had nothing (#1468).

   procedure Refuse_Heap_Requests;
   --  mem had no memory for the kernel's heap: ask it for none until the
   --  next checkpoint ends, when more pages are clean (#1051).

   procedure Heap_For_Process
     (Extra_Pages : Natural;
      Ready       : out Boolean;
      Would_Wait  : out Boolean);
   --  Whether the heap has room for a process that takes Extra_Pages heap
   --  pages at once, besides the page tables that the heap keeps for it
   --  and the reserve that New_Process leaves. If not, mem is asked for
   --  more: Would_Wait is True if the caller should wait for its answer
   --  (Wait_For_Heap) and ask again, and False if mem has none (#1769).

   procedure Heap_For_Boot_Module
     (Heap_Pages : Natural;
      Ready      : out Boolean;
      Would_Wait : out Boolean);
   --  Whether the heap has Heap_Pages free for loading a boot module. If
   --  not, and mem is running, mem is asked for more: Would_Wait is True
   --  if the launcher should wait for its answer (Wait_For_Heap) and ask
   --  again. It is False before mem runs, when the boot modules have only
   --  the pages that Boot_Module_Pages keeps for them, and when mem has
   --  none (#2304).

   procedure Wait_For_Heap (Caller : Process_Id);
   --  Caller's launch needs more heap, which the kernel has asked mem
   --  for (New_Process). Caller waits until mem answers, and its call
   --  then fails with Request_Would_Block, and it asks again. Retrying at
   --  once instead starved the lower priority processes that mem was
   --  waiting on, so mem never received the request (#1544).

   procedure Heap_Answered;
   --  mem answered the kernel's request for heap, with memory or with
   --  none: the processes that wait for it (Wait_For_Heap) go on.

   procedure Report_Current_Process;

   procedure Set_Process_Handlers
     (On_Launch     : Rose.Capabilities.Capability;
      On_Page_Fault : Rose.Capabilities.Capability);

   function Have_Process_Handlers return Boolean;

   procedure Handle_Page_Fault
     (Pid               : Process_Id;
      Virtual_Page      : Rose.Addresses.Virtual_Page_Address;
      Is_Mapped         : Boolean;
      Read_Attempt      : Boolean;
      Write_Attempt     : Boolean;
      Execution_Attempt : Boolean);

   procedure Set_Command_Endpoint
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index);
   --  Note that Endpoint is the command endpoint of Pid, for tracing.

   function Is_Command (Pid : Process_Id) return Boolean;
   --  True if Pid has a command endpoint.

   function Is_Command_Endpoint
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean;
   --  True if Endpoint is the command endpoint of Pid.

   function Page_Fault_Count
     return Natural;

   procedure Charge_Tick (Pid : Process_Id);
   --  A clock tick came while Pid ran: idle's entry when no process did.

   procedure Read_Processes
     (First    : Rose.Words.Word;
      Readings : out Rose.Process_Readings.Process_Reading_Array;
      Count    : out Natural;
      Next     : out Rose.Words.Word);
   --  Readings, from its first element, gets the processes in the table
   --  from entry First on, as many as fit, and Count says how many.
   --  Next is the entry to start from for the rest, or 0 if there are no
   --  more (ADR 0054).

   procedure Read_Caps
     (Pid      : Process_Id;
      First    : Rose.Words.Word;
      Readings : out Rose.Cap_Readings.Cap_Reading_Array;
      Count    : out Natural;
      Next     : out Rose.Words.Word);
   --  Readings, from its first element, gets the caps in use in Pid's
   --  table from slot First on, as many as fit, and Count says how many.
   --  Next is the slot to start from for the rest, or 0 if there are no
   --  more (ADR 0054, section 3; #1266). Pid isn't told.

   function Next_Cap
     (Pid   : Process_Id;
      After : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  The least cap number above After that is in use in Pid's table, or
   --  the null cap if there is none: the Next_Slot flag's answer, which
   --  says nothing of what the cap is (#1038).

   --  Replacing a running process (ADR 0032, sections 4 and 6, #862).
   --  Mem holds a process's calls while its new version takes over, and
   --  then swaps the two processes' identities. The state that this
   --  keeps is outside the process table, so a checkpoint never saves
   --  it, and Handover_In_Progress keeps checkpoints out until it is
   --  over.

   procedure Hold_Calls
     (Pid     : Process_Id;
      Except  : Rose.Objects.Endpoint_Id;
      Caller  : Process_Id;
      Success : out Boolean);
   --  Calls to Pid wait, as if it were busy, until Release_Calls, except
   --  calls to its endpoint Except, and calls from Caller, which is the
   --  new version during the handover (#866). Pid's receives take only
   --  those calls meanwhile. If Except is not one of Pid's endpoints, and
   --  Caller is null, every call waits. Holding a process whose calls are
   --  held already sets its Except and Caller again. Success is False,
   --  and nothing changes, during a checkpoint, which would save Pid
   --  half handed over (ADR 0032, section 5).

   procedure Hold_Calls_For_Checkpoint
     (Pid     : Process_Id;
      Except  : Rose.Objects.Endpoint_Id;
      Caller  : Process_Id;
      Success : out Boolean);
   --  Hold the calls to Pid as Hold_Calls does, but only during a
   --  checkpoint, and until Leave_Checkpoint (#1061). The kernel's
   --  tables were saved when the checkpoint started, so the hold is not
   --  in them. Success is False, and nothing changes, outside a
   --  checkpoint, or if Pid's calls are held already.

   procedure Release_Calls
     (Pid : Process_Id);
   --  End the hold on Pid's calls, and give Pid the first that waits if
   --  it is already waiting to receive.

   function Is_Held
     (Pid      : Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index;
      Caller   : Process_Id)
      return Boolean;
   --  True if a call from Caller to Endpoint of Pid has to wait
   --  (Hold_Calls).

   function Is_Retired
     (Pid : Process_Id)
      return Boolean;
   --  True if Pid's identity has gone to its new version (Swap_Processes),
   --  so that calls to it fail until it is ended.

   type Activity is (Other, Receiving, Calling, Pausing);
   --  Receiving: blocked, waiting for a message. Calling: blocked in a
   --  call of its own, waiting for its receiver or for the reply, or in
   --  its own invocation that hasn't received yet (#1229). Pausing:
   --  blocked waiting for the reply to its paused call, or for a signal
   --  that pauses it again (Wait_Paused, #2482).

   function Current_Activity
     (Pid : Process_Id)
      return Activity;

   procedure Swap_Processes
     (Old_Pid : Process_Id;
      New_Pid : Process_Id;
      Success : out Boolean);
   --  New_Pid takes Old_Pid's object id, and its endpoints at the same
   --  indices, so that every cap that names Old_Pid's objects reaches
   --  New_Pid's objects of the same endpoint ids and identifiers. Old_Pid
   --  is retired, with New_Pid's object id. The calls that wait for
   --  Old_Pid wait for New_Pid, and go on waiting until Release_Calls.
   --  New_Pid's caps to mem's objects for it, whose identifier comes from
   --  its object id, take the identifier of the object id it takes.
   --  The buffers of the calls that Old_Pid has received and not
   --  answered move to New_Pid's shared slots of the same index, which
   --  are at the same pages, so that New_Pid answers into them (ADR
   --  0032, #878). The interrupts that Old_Pid handles are sent to copies
   --  of its handler caps in New_Pid (#1094). Success is False, and
   --  nothing changes, if Old_Pid's
   --  calls are not held, either process is in a call or waits for mem
   --  to answer a fault (#2116), New_Pid lacks one of Old_Pid's
   --  endpoints, a message is queued for Old_Pid, one of the shared
   --  slots that Old_Pid's buffers would move to is in use, or New_Pid
   --  has no room for the endpoints or the caps.

   function Handover_In_Progress return Boolean;
   --  True if any process has its calls held or is retired. A hold on
   --  mem's calls for a checkpoint (Hold_Memory) doesn't count.

   function Memory_Idle return Boolean;
   --  True if mem waits to receive, and so is in none of its operations,
   --  or if there is no mem yet. A checkpoint starts only then, so that
   --  mem's tables are saved as they were at the kernel's snapshot
   --  (#1174).

   procedure Hold_Memory (Caller : Process_Id);
   --  Hold the calls to mem, except Caller's, until Release_Memory, as
   --  Hold_Calls does. The checkpoint server holds them from the kernel's
   --  snapshot until the checkpoint ends, so that no process is launched
   --  or destroyed between the kernel's part and mem's (#1174).

   procedure Wait_For_Memory (Caller : Process_Id);
   --  Mem is busy, so Caller, which wants to start a checkpoint, waits
   --  until mem next waits to receive, with mem's other calls held
   --  meanwhile. Caller's call then fails with Request_Would_Block, and
   --  it asks again. Page faults, requests for heap memory and exits
   --  still reach mem, so mem can finish what it is doing.

   procedure Memory_Receiving (Pid : Process_Id);
   --  Pid waits to receive, with nothing to take. If Pid is mem, and a
   --  checkpoint waits for it (Wait_For_Memory), the checkpoint goes on.

   procedure Release_Memory;
   --  End the hold of Hold_Memory, if there is one, and give mem what
   --  waited for it meanwhile.

   procedure Enter_Checkpoint;
   --  From now until Leave_Checkpoint, an exit waits for the checkpoint
   --  to end before it reaches mem: the kernel's snapshot has the
   --  process, so mem's tables must have it too (#1174).

   procedure Leave_Checkpoint;

   procedure End_Page_Copies (Saved : Boolean);
   --  The memory server has saved its pages, or Saved is False if it
   --  failed: the kernel no longer copies pages before they are written,
   --  the pages that the checkpoint made read-only lose that flag, and
   --  become Write_Tracked if Saved, and the processes that waited to
   --  write go on (ADR 0030, section 5). The list of written pages is
   --  kept for the memory server.

   procedure Save_Owner_FPU_State;
   --  Save the registers of the FPU owner into its process table entry,
   --  without changing the owner, so that the entry's state is current
   --  (#429).

   procedure Switch_FPU_State;
   --  Device_Not_Available: save the FPU owner's state, and load the
   --  current process's, or a clean state if it has none (#170).

private

   type Process_Flag is
     (Receive_Any, Receive_Cap, Invoke_Reply, Wait_Reply,
      Interrupt_Resume, Message_Queued, Retired_Trace, Boot_Module,
      Persistent, Checkpoint_Page_Fault, Fault_Pending, Retired_Notice,
      Restored_Blocked, Memory_Registered, Exit_Pending,
      Retired_Reply_Held, Call_Restart, Reply_Fault, Interrupt_Pending,
      Ended_By_Interrupt, Sending_Open_Call, Suspended, Paused_Wait);
   --  Flags are saved in a checkpoint by position, so new ones go last.
   --  Retired_Trace is never set: it was a process's one trace flag
   --  until ADR 0083 gave each process a word of them (Trace_Flags),
   --  which isn't saved, and it keeps its place. Retired_Notice is never
   --  set either: it was Restore_Notice, until the Restored signal took
   --  the restore notice's place (ADR 0006, section 7; #1077).
   --  Memory_Registered: mem was told about the process when it was
   --  loaded, so mem ends it when it exits. Exit_Pending: it has exited,
   --  and mem is to be told when it next receives (#697). Call_Restart:
   --  the process is interrupted for a page of its call's buffer, and
   --  makes the call again when it resumes, instead of returning from an
   --  interrupt (#713). Reply_Fault: the process is interrupted for a
   --  page of its invocation record, and is given its reply when it
   --  resumes (#715). Retired_Reply_Held is never set: it held a reply
   --  until a checkpoint ended, until ADR 0030, and keeps its place.
   --  Interrupt_Pending: an Interrupt that the process handles arrived
   --  while it wasn't blocked, and its next blocking call or receive is
   --  refused (Check_Interrupt, #1076). Ended_By_Interrupt: Interrupt's
   --  default action ended the process, and the calls waiting for it fail
   --  with Interrupted, not Closed, so that a shell can tell Ctrl-C from
   --  a crash (#1076). Sending_Open_Call: the process waits for a
   --  receiver to take its open call (#1068). Suspended: the process
   --  isn't chosen to run until it is continued (ADR 0006, section 3;
   --  #1074). Paused_Wait: the process waits for its paused call's reply
   --  or a signal (Wait_Paused, #2482).

   type Process_Flag_Array is array (Process_Flag) of Boolean;

   type Process_Id is new Rose.Words.Word;
   Null_Process_Id : constant Process_Id := 0;
   Idle_Process_Id : constant Process_Id := 1;
   Next_Pid : Process_Id := 1;
   --  Where New_Process starts looking for a free entry.

   Next_Object_Id : Rose.Objects.Object_Id :=
                      Rose.Objects.First_Process_Object_Id;
   --  The object id of the next process that is not a boot module.  An
   --  object id does not depend on the entry that holds the process, and
   --  is never used again, so a cap naming a process that has gone does
   --  not reach a later one.  A checkpoint saves it, and a restore
   --  carries on from there.

   procedure Assign_Object_Id (Pid : Process_Id);
   --  Give the new process in entry Pid the next object id.

   Max_Registered_Endpoints : constant :=
                                Rose.Objects.Max_Process_Endpoints;
   --  The snapshot copies this table to the checkpoint's and back with
   --  one loop, so the two are the same constant (#1198).
   type Registered_Endpoint_Record is
      record
         Endpoint     : Rose.Objects.Endpoint_Id     := 0;
         Receive_Cap  : Rose.Capabilities.Capability := 0;
         Send_Cap     : Rose.Capabilities.Capability := 0;
      end record;

   subtype Registered_Endpoint_Index is
     Rose.Objects.Endpoint_Index
   range 1 .. Max_Registered_Endpoints;

   type Registered_Endpoint_Array is
     array (Registered_Endpoint_Index) of Registered_Endpoint_Record;

   type Page_Range is
      record
         Base  : Virtual_Page_Address;
         Bound : Virtual_Page_Address;
      end record;

   type Page_Flags is
      record
         Valid         : Boolean;
         Readable      : Boolean;
         Writable      : Boolean;
         Executable    : Boolean;
         Disable_Cache : Boolean;
         Write_Through : Boolean;
         Fixed_Address : Boolean;
      end record;

   Max_Page_Ranges : constant := 8;
   type Page_Range_Index is range 1 .. Max_Page_Ranges;

   Exec_Range_Index       : constant Page_Range_Index := 1;
   Text_Range_Index       : constant Page_Range_Index := 2;
   Data_Range_Index       : constant Page_Range_Index := 3;
   Stack_Range_Index      : constant Page_Range_Index := 4;
   Invocation_Range_Index : constant Page_Range_Index := 5;
   Extra_Range_Index      : constant Page_Range_Index := 6;

   type Page_Range_Array is
     array (Page_Range_Index range 1 .. Max_Page_Ranges) of Page_Range;
   type Page_Flag_Array is
     array (Page_Range_Index range 1 .. Max_Page_Ranges) of Page_Flags;

   type Kernel_Process_Entry;

   type Kernel_Process_Access is access all Kernel_Process_Entry;

   subtype Process_Name is String (1 .. 16);

   type Shared_Page_Record is
      record
         Page : Virtual_Page_Address;
         Pid  : Process_Id;
         Held   : Boolean := False;
         Call   : Rose.Objects.Call_Number := 0;
         Caller : Rose.Objects.Object_Id := 0;
      end record;
   --  A process's shared slots are the pages from
   --  Invocation_Buffer_Range_Base where the kernel maps the buffers that
   --  its callers lend it, a buffer of several pages in slots next to each
   --  other (#1649). Pid is the caller whose buffer the slot maps, or 0
   --  if the slot is free. A held slot was for a call that was cancelled,
   --  or whose caller has ended: it maps the process's own invocation
   --  page again, and isn't given to another call until the server drops
   --  its reply cap for call number Call of the process whose object id
   --  is Caller, as its reply does. So a late write into the buffer
   --  reaches neither the caller's next buffer nor a frame that mem has
   --  freed (#1076).

   Max_Shared_Pages : constant := 32;
   --  Room for two buffers of Rose.Limits.Max_Buffer_Pages, or more
   --  smaller ones, among all of a process's callers at once. It was 8
   --  from when every buffer was one page until #1910. The slots are in
   --  one page table (Invocation_Buffer_Range_Base is 4 MiB aligned), and
   --  each costs 24 bytes of every process entry. A checkpoint saves the
   --  slots that are lent in Rose.Checkpoints.Max_Saved_Shared entries.
   type Shared_Page_Count is range 0 .. Max_Shared_Pages;
   subtype Shared_Page_Index is
     Shared_Page_Count range 1 .. Shared_Page_Count'Last;

   type Shared_Page_Array is
     array (Shared_Page_Index) of Shared_Page_Record;

   type Open_Call_State is (Free, Sending, Open, Replied);

   type Open_Call_Record is
      record
         State        : Open_Call_State := Free;
         Number       : Rose.Objects.Call_Number := 0;
         Order        : Rose.Words.Word_32 := 0;
         Wants_Caps   : Boolean := False;
         Last_Wanted  : Rose.Invocation.Capability_Index := 0;
         Lent_Page    : Rose.Addresses.Virtual_Page_Address := 0;
         Lent_Pages   : Natural := 0;
         Pinned_Page  : Rose.Addresses.Virtual_Page_Address := 0;
         Pinned_Pages : Natural := 0;
         Paused       : Boolean := False;
         Reply        : Rose.Invocation.Invocation_Record;
      end record;
   --  An open call (#1068). Wants_Caps and Last_Wanted are the caps that
   --  the call asked for in its reply. Lent_Page and Pinned_Page are its
   --  buffer, as Lent_Buffer_Page and Pinned_Page are for a call that the
   --  process waits on. Reply is held from the reply until the process
   --  receives it, and Order is when it came, so that the oldest reply is
   --  received first. Paused: the call is pausable, and only Wait_Paused
   --  takes its reply (#2482).

   type Open_Call_Index is range 1 .. Rose.Kernel.Limits.Max_Open_Calls;
   type Open_Call_Array is array (Open_Call_Index) of Open_Call_Record;

   Max_Orphan_Replies : constant :=
                          Rose.Invocation.Max_Parameter_Words - 1;
   type Orphan_Reply_Array is
     array (1 .. Max_Orphan_Replies) of Rose.Capabilities.Capability;
   --  The reply caps that a restore deleted from a process, because their
   --  callers weren't restored, as many as the signal message can name
   --  after its signal word (#1114, #1077).

   type Kernel_Process_Entry is
      record
         Stack             : Rose.Kernel.Arch.Stack_Frame;
         Directory_Page    : Rose.Addresses.Physical_Address;
         Pid               : Process_Id;
         Oid               : Rose.Objects.Object_Id;
         Name              : Process_Name;
         State             : Process_State;
         Flags             : Process_Flag_Array := (others => False);
         Default_Cap       : Rose.Capabilities.Capability :=
                               Rose.Capabilities.Null_Capability;
         Receive_Cap       : Rose.Capabilities.Capability :=
                               Rose.Capabilities.Null_Capability;
         Send_Cap          : Rose.Capabilities.Capability :=
                               Rose.Capabilities.Null_Capability;
         Caps              : Rose.Kernel.Cap_Tables.Cap_Table;
         Endpoints         : Registered_Endpoint_Array;
         Member_Page       : Rose.Addresses.Physical_Page_Address := 0;
         --  The page of the kernel heap with the member sets of the
         --  process's endpoints, as a Rose.Checkpoints.Member_Page, or 0
         --  if it has declared none (ADR 0075).
         Page_Ranges       : Page_Range_Array;
         Page_Flags        : Page_Flag_Array;
         Priority          : Process_Priority;
         Quantum_Ticks     : Rose.Words.Word_32 := 10;
         Remaining_Ticks   : Rose.Words.Word_32 := 10;
         Queue_Next        : Kernel_Process_Access;
         Waiting_Next      : Kernel_Process_Access;
         Waiting_First     : Kernel_Process_Access;
         Waiting_Endpoint  : Rose.Objects.Endpoint_Index;
         Waiting_Cap_Id    : Rose.Objects.Capability_Identifier;
         Current_Params    : Rose.Invocation.Invocation_Record;
         Queued_Params     : Rose.Invocation.Invocation_Record;
         Queued_Endpoint   : Rose.Objects.Endpoint_Index;
         Queued_Cap_Id     : Rose.Objects.Capability_Identifier;
         Queued_Kind       : Message_Kind := Unknown;
         Queued_From       : Process_Id := Null_Process_Id;
         Queued_Account    : Rose.Kernel.Accounts.Account_Reference :=
                               Rose.Kernel.Accounts.No_Account;
         --  The account that the queued message carries, if it is a call
         --  with a reply cap (ADR 0081, section 3; #2364). Not saved in a
         --  checkpoint.
         --  What the queued message is, and who sent it: kept only to
         --  report a lost message, and not saved in a checkpoint.
         Code_Page        : Rose.Addresses.Physical_Page_Address;
         Data_Page         : Rose.Addresses.Physical_Page_Address;
         Stack_Page        : Rose.Addresses.Physical_Page_Address;
         Invocation_Page   : Rose.Addresses.Physical_Page_Address;
         Checkpoint_Fault  : Rose.Addresses.Virtual_Page_Address;
         Pending_Fault_Page    : Rose.Addresses.Virtual_Page_Address := 0;
         Pending_Fault_Mapped  : Boolean := False;
         Pending_Fault_Write   : Boolean := False;
         Pending_Fault_Execute : Boolean := False;
         --  A page fault that waits for mem to receive (Fault_Pending).
         Lent_Buffer_Page  : Rose.Addresses.Virtual_Page_Address := 0;
         Lent_Buffer_Pages : Natural := 0;
         --  The writable buffer of the call that the process waits on. The
         --  server writes it through its shared slot, which mem doesn't
         --  see, so Check_Reply_Record checks these pages too (#716).
         Pinned_Page       : Rose.Addresses.Virtual_Page_Address := 0;
         Pinned_Pages      : Natural := 0;
         --  The buffer, writable or not, that the process has lent to a
         --  server in its call in progress, which the server maps in its
         --  shared slots until it replies. Unmap_Page refuses to unmap
         --  these pages (#972).
         Tables_Owed       : Natural := 0;
         --  The page tables that the heap keeps for the process, from
         --  Page_Tables_Per_Process when it is made, less those it has
         --  taken since (#1546).
         Heap_Waiting      : Boolean := False;
         --  The process's launch waits for mem to answer the kernel's
         --  request for heap (Wait_For_Heap, #1544). Not saved: only boot
         --  modules launch processes.
         Shared_Pages      : Shared_Page_Array;
         Command_Endpoint  : Rose.Objects.Endpoint_Index := 0;
         --  The command endpoint of a command (ADR 0002), or zero.
         Faults_At_Create  : Natural := 0;
         --  The page fault count when the process was created.
         FPU_State         : Rose.Kernel.Arch.FPU_State;
         FPU_Valid         : Boolean := False;
         --  The process's FPU and SSE registers, valid once it has used
         --  them and another process has used them since (#170).
         Signals           : Rose.Words.Word_32 := 0;
         --  The signal bits that are set and not yet delivered (#708).
         Handled_Signals   : Rose.Words.Word_32 := 0;
         --  Bit N is set if the process handles the named signal N
         --  (Handle_Signal, #1075).
         Ignored_Signals   : Rose.Words.Word_32 := 0;
         --  Bit N is set if the process ignores the named signal N
         --  (Ignore_Signal, #1663). It is checked before Handled_Signals.
         Call_Number       : Rose.Objects.Call_Number := 0;
         --  The number of the process's latest call that made a reply
         --  cap. The cap carries it, and a reply is delivered only if
         --  it still matches, so that a reply to an earlier call can't
         --  answer this one (#1076).
         Open_Calls        : Open_Call_Array;
         Reply_Order       : Rose.Words.Word_32 := 0;
         --  The process's open calls, and the order of the next reply
         --  that one of them holds (#1068).
         Orphan_Replies     : Orphan_Reply_Array := (others => 0);
         Orphan_Reply_Count : Natural := 0;
         --  The reply caps that Resume_Restored_Process deleted, which
         --  the signal message with the Restored bit names, so that
         --  Rose.Server forgets the deferred calls they would have
         --  answered (#1114, #1077). Not saved in a checkpoint.
         CPU_Ticks         : Rose.Words.Word_64 := 0;
         Invocations       : Rose.Words.Word_64 := 0;
         Received          : Rose.Words.Word_64 := 0;
         Created_Tick      : Rose.Words.Word_64 := 0;
         Faults            : Rose.Words.Word_64 := 0;
         --  Counters for observing the process (ADR 0054, section 4):
         --  the ticks charged to it, the caps it invoked, the messages
         --  delivered to it, the page faults it took (ADR 0054 says mem
         --  counts them, but every fault comes through the kernel first,
         --  and a count here is saved with the rest), and the tick when it
         --  was created, which a
         --  restore sets from the process's saved age, so it can be
         --  "before" this boot.
         CPU_Cycles        : Rose.Words.Word_64 := 0;
         --  The time-stamp counter's cycles while the process was the
         --  running one, from switch to switch, the kernel's work for it
         --  included (ADR 0081, section 4; #2363). Not saved in a
         --  checkpoint: cycles from before a restore mean nothing after
         --  it.
         Account           : Rose.Kernel.Accounts.Account_Reference :=
                               Rose.Kernel.Accounts.No_Account;
         --  The account the process is charged to, from its creator (ADR
         --  0081, section 2; #2364).
         Serving_Account   : Rose.Kernel.Accounts.Account_Reference :=
                               Rose.Kernel.Accounts.No_Account;
         Serving_Endpoint  : Rose.Objects.Endpoint_Id := 0;
         --  The account whose call the process serves, and the call's
         --  endpoint, from the call's delivery until the process replies
         --  or receives again (section 3). None of the three is saved in
         --  a checkpoint: accounts don't survive a restore.
         Charging          : Boolean := False;
         Charged_Before    : Rose.Kernel.Accounts.Account_Reference :=
                               Rose.Kernel.Accounts.No_Account;
         --  True if the process charged itself to Account with an account
         --  cap's Charge, and then the account it was charged to before
         --  (#2365). Not saved either.
         Trace_Flags       : Rose.Words.Word_8 := 0;
         --  What the kernel logs for the process, as Rose.Trace_Flags'
         --  bits (ADR 0083; #2426). Not saved in a checkpoint: at a
         --  restore every process starts with none.
         Serving_Trace     : Rose.Words.Word_8 := 0;
         --  The flags that a process created by this one starts with
         --  because of the call that it serves (Child_Trace): from the
         --  call's delivery until it replies or receives again, as
         --  Serving_Account. Not saved either.
      end record;

   function Current_Tick return Rose.Words.Word_64;
   --  The clock's tick count.

   type Checked_Record is
      record
         Address : Rose.Addresses.Virtual_Address := 0;
         Changes : Rose.Kernel.Page_Table.Change_Count := 0;
         Valid   : Boolean := False;
      end record;
   --  For each process, the last invocation record that passed the check,
   --  and the page table change count then (#717). It is kept out of the
   --  process entry, so that a checkpoint never saves it.

   type Handover_Record is
      record
         Held    : Boolean := False;
         Except  : Rose.Objects.Endpoint_Index := 0;
         Caller  : Process_Id := Null_Process_Id;
         Retired : Boolean := False;
      end record;

   Chunk_Entries : constant := 64;
   --  The process table is a directory of chunks, each for this many
   --  pids. A chunk holds a pointer to each pid's entry, and the pid's
   --  Checked_Record and Handover_Record. Entries are taken from the
   --  kernel heap one at a time, in pid order, when every existing entry
   --  is in use, and chunks when their first pid is; neither is given
   --  back (#1464). So every pid from 1 to Last_Pid has an entry, and
   --  nothing needs more of the heap at once than an entry, which the
   --  heap that the memory server adds always has room for.

   Max_Chunks : constant :=
                  (Rose.Kernel.Limits.Max_Processes + Chunk_Entries - 1)
                  / Chunk_Entries;

   type Chunk_Index is range 0 .. Max_Chunks - 1;
   subtype Chunk_Slot is Process_Id range 0 .. Chunk_Entries - 1;

   type Chunk_Entry_Array is
     array (Chunk_Slot) of Kernel_Process_Access;
   type Checked_Record_Array is
     array (Chunk_Slot) of aliased Checked_Record;
   type Handover_Record_Array is
     array (Chunk_Slot) of aliased Handover_Record;

   type Process_Chunk is
      record
         Entries   : Chunk_Entry_Array;
         Checked   : Checked_Record_Array;
         Handovers : Handover_Record_Array;
      end record;

   type Process_Chunk_Access is access all Process_Chunk;

   Chunks : array (Chunk_Index) of Process_Chunk_Access :=
              (others => null);

   Last_Pid : Process_Id := 0;
   --  The highest pid with an entry, never more than Max_Processes.

   function Has_Entry (Pid : Process_Id) return Boolean
   is (Pid in 1 .. Last_Pid);

   function Chunk_Of (Pid : Process_Id) return Process_Chunk_Access
   is (Chunks (Chunk_Index ((Pid - 1) / Chunk_Entries)))
   with Pre => Has_Entry (Pid);

   function Slot_Of (Pid : Process_Id) return Chunk_Slot
   is ((Pid - 1) mod Chunk_Entries)
   with Pre => Has_Entry (Pid);

   function Entry_Of (Pid : Process_Id) return Kernel_Process_Access
   is (Chunk_Of (Pid).Entries (Slot_Of (Pid)))
   with Pre => Has_Entry (Pid);

   function Checked_Of
     (Pid : Process_Id)
      return not null access Checked_Record
   is (Chunk_Of (Pid).Checked (Slot_Of (Pid))'Access)
   with Pre => Has_Entry (Pid);

   function Handover_Of
     (Pid : Process_Id)
      return not null access Handover_Record
   is (Chunk_Of (Pid).Handovers (Slot_Of (Pid))'Access)
   with Pre => Has_Entry (Pid);

   function Add_Entry return Boolean;
   --  Take an entry from the kernel heap, Available, for pid Last_Pid + 1,
   --  and its chunk too if it is the chunk's first. False if the process
   --  table already has Max_Processes entries, or the heap hasn't room
   --  for them; then nothing changes, and mem is asked for more heap.

   function Find_Available_Entry
     (Start : Process_Id)
      return Process_Id;
   --  An Available entry: the first from Start round to it again, or else
   --  a new one. Null_Process_Id if there is none and none can be added.

   Derivation_Records : Rose.Kernel.Derivations.Table;
   --  What the capabilities that were derived name (ADR 0001).  A slot
   --  that holds a layout with a derivation counts as a reference to its
   --  record, which Set_Cap, Delete_Cap and Release_Entry keep.

   procedure Create_Process_Table_Entry
     (Pid        : Rose.Kernel.Processes.Process_Id;
      Name       : String;
      Persistent : Boolean := True);
   --  Set up the entry for a new process Pid, with its page directory,
   --  invocation buffer page and standard page ranges, ready to start.

   Process_Table_Heap_Size : constant Rose.Addresses.Physical_Bytes :=
                               Process_Chunk'Size / 8
                                 + Rose.Addresses.Physical_Bytes
                                     (Rose.Kernel.Limits.Boot_Processes)
                                 * (Kernel_Process_Entry'Size / 8 + 16
                                    + Rose.Addresses.Physical_Page_Bytes);
   --  The first chunk, and an entry (with room to align it) and a page
   --  each for the processes that run before the memory server adds to
   --  the heap. The rest come from the heap that it adds (#1464).
   Current_Process : Kernel_Process_Access;
   pragma Export (C, Current_Process, "current_process_ptr");

   Next_Process : Kernel_Process_Access;
   pragma Export (C, Next_Process, "next_process_ptr");

   Invocation_Reply : Words.Word_32;
   pragma Export (C, Invocation_Reply, "invoke_reply");

   Interrupted_Resume : Words.Word_32 := 0;
   pragma Export (C, Interrupted_Resume, "interrupt_resume");

   FPU_Owner : Kernel_Process_Access := null;
   pragma Export (C, FPU_Owner, "fpu_owner_ptr");
   --  The process whose FPU and SSE state is in the registers. Returning
   --  to any other process sets CR0.TS (mp.s), so that its first FPU or
   --  SSE instruction calls Switch_FPU_State.

   Process_Invocation_Record : aliased Rose.Invocation.Invocation_Record;
   pragma Export (C, Process_Invocation_Record, "invocation_record");

   Idle_State : Rose.Words.Word_32;
   pragma Export (C, Idle_State, "idle_state");

   function Current_Process_Id return Rose.Kernel.Processes.Process_Id
   is (if Current_Process = null then 0 else Current_Process.Pid);

   function Is_Valid_Process_Id
     (Id : Rose.Kernel.Processes.Process_Id)
      return Boolean
   is (Has_Entry (Id));

   function Is_Active_Process_Id
     (Id : Rose.Kernel.Processes.Process_Id)
      return Boolean
   is (Has_Entry (Id)
       and then Entry_Of (Id).State /= Available);

   function Is_Available_Process_Id
     (Id : Rose.Kernel.Processes.Process_Id)
      return Boolean
   is (Has_Entry (Id)
       and then Entry_Of (Id).State = Available);

   function Current_State
     (Pid : Process_Id)
      return Process_State
   is (Entry_Of (Pid).State);

   function Blocked
     (Pid : Process_Id)
      return Boolean
   is (Current_State (Pid) = Blocked);

   function Current_Receive_Cap
     (Pid : Process_Id)
      return Rose.Capabilities.Capability
   is (Entry_Of (Pid).Receive_Cap);

   function Create_Cap return Rose.Capabilities.Capability
   is (Create_Cap (Current_Process_Id));

   procedure Load_Cap_Page
     (Pid     : Process_Id;
      Page    : Rose.Kernel.Cap_Tables.Capability_Page_Index;
      Success : out Boolean);
   --  Allocate a page of Pid's capabilities, if it has not got it: a
   --  capability can only be in use in a page that is there, so
   --  Create_Cap adds one when all the others are full, and a restore
   --  before it puts a capability back (#1465).  Success is False, and
   --  mem is asked for more heap, if the kernel heap has no page.

   function Cap_Layout
     (Pid : Process_Id;
      Cap : Rose.Capabilities.Capability)
      return Rose.Capabilities.Layout.Capability_Layout;

   function To_Object_Id
     (Pid : Process_Id)
      return Rose.Objects.Object_Id
   is (Entry_Of (Pid).Oid);

   function Current_Object_Id return Rose.Objects.Object_Id
   is (Current_Process.Oid);

   function Directory_Page
     (Pid : Process_Id)
      return Rose.Addresses.Physical_Address
   is (Entry_Of (Pid).Directory_Page);

   function Is_Boot_Module
     (Id : Process_Id)
      return Boolean
   is (Entry_Of (Id).Flags (Boot_Module));

   function Is_Blocked_On_Reply
     (Pid : Process_Id)
      return Boolean
   is (Entry_Of (Pid).Flags (Wait_Reply));

--     function Has_Queued_Message
--       (Process : Process_Id)
--        return Boolean
--     is (Entry_Of (Process).Flags (Message_Queued));

   function Handle_General_Protection_Fault
     return Rose.Kernel.Interrupts.Interrupt_Handler_Status;

   procedure Restart_Call (P : in out Kernel_Process_Entry);
   --  Set P to make the system call it is in again when it next returns
   --  to user mode, with no reply.

   procedure Fail_Open_Call
     (Pid    : Process_Id;
      Number : Rose.Objects.Call_Number;
      Error  : Rose.Invocation.Invocation_Error;
      Notify : Boolean := True);
   --  End the open call Number of Pid with Error, held as its reply. If
   --  Notify, a process that is receiving on every endpoint gets it now,
   --  or, if the call is paused, a process in Wait_Paused (#2482).

   procedure Deliver_Paused (Pid : Process_Id)
   with Pre => Has_Paused_Call (Pid);
   --  Pid, blocked in Wait_Paused, is given its paused call's reply if it
   --  is held, or Signalled if it has signals that it handles. Otherwise
   --  it goes on waiting.

   procedure Send_Paused_Reply (Pid : Process_Id)
   with Pre => Has_Paused_Call (Pid);
   --  Give Pid its paused call's reply, held in the call's slot, which is
   --  freed, as the reply to its call.

   procedure Send_Paused_Signals
     (Pid    : Process_Id;
      Status : Rose.Invocation.Invocation_Status);
   --  Pid's pausable call returns Status, Signalled or Not_Sent, with its
   --  pending signals, which are taken (Signal_Message).

   Mem_Process       : Rose.Kernel.Processes.Process_Id := 0;
   Mem_Launch_Cap     : Rose.Capabilities.Capability := 0;
   Mem_Page_Fault_Cap : Rose.Capabilities.Capability := 0;

end Rose.Kernel.Processes;
