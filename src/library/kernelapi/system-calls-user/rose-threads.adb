with Ada.Unchecked_Conversion;

with Rose.Clock_Source;
with Rose.Interfaces.Processes.Restorable;
with Rose.Interfaces.Processes.Signalled;
with Rose.Objects;
with Rose.System_Calls.Server;

package body Rose.Threads is

   use type System.Address;
   use type System.Storage_Elements.Storage_Offset;
   use type Rose.Capabilities.Capability;
   use type Rose.Invocation.Invocation_Error;
   use type Rose.Objects.Call_Number;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;

   type Thread_State is
     (Free, Running, Ready, Calling, Waiting_Slot, Delaying,
      Waiting_Message, Waiting_Signals, Suspended, Ended);
   --  Calling: waiting for the reply to its open call. Waiting_Slot:
   --  waiting for any reply, so that it can make a call that the kernel
   --  refused for want of an open-call slot. Suspended: waiting in
   --  Suspend or Suspend_Until.

   type Thread_Record is record
      State         : Thread_State;
      Stack_Pointer : System.Address;
      Priority      : Thread_Priority;
      Next          : Thread_Id;
      Code          : Thread_Code;
      Argument      : System.Address;
      Number        : Rose.Objects.Call_Number;
      Params        : System.Address;
      Deadline      : Rose.Words.Word_64;
      Mask          : Rose.Words.Word_32;
      Signals       : Rose.Words.Word_32;
      Data          : System.Address;
      Buffer        : System.Address;
      Buffer_Length : System.Storage_Elements.Storage_Count;
      Timed         : Boolean;
      Resumed       : Boolean;
      Woken         : Boolean;
   end record;
   --  Stack_Pointer is where the thread's state is, while it isn't
   --  running. Next is the next thread in its ready queue. Params is the
   --  invocation record of the call, or the message, that it waits for,
   --  in its own stack. Data is Set_Data's. Buffer and Buffer_Length are
   --  its invocation buffer, which Switch_Away installs when the thread
   --  runs, and saves when it stops (#2115). Timed: it waits in
   --  Suspend_Until, for Deadline. Resumed: a Resume came while it
   --  wasn't suspended. Woken: a Resume ended its wait.

   No_Address : constant System.Address := System'To_Address (0);
   --  System.Null_Address, but static.

   function Free_Thread return Thread_Record is
                   (State         => Free,
                    Stack_Pointer => No_Address,
                    Priority      => Default_Priority,
                    Next          => Null_Thread,
                    Code          => null,
                    Argument      => No_Address,
                    Number        => 0,
                    Params        => No_Address,
                    Deadline      => 0,
                    Mask          => 0,
                    Signals       => 0,
                    Data          => No_Address,
                    Buffer        => No_Address,
                    Buffer_Length => 0,
                    Timed         => False,
                    Resumed       => False,
                    Woken         => False);
   --  A slot with no thread in it.

   type Thread_Array is array (1 .. Thread_Id'Last) of Thread_Record;
   pragma Suppress_Initialization (Thread_Array);

   Threads : Thread_Array;
   --  Set by Start, with the queues and the messages, the first time the
   --  library is used, not when it is elaborated: the tasking run-time
   --  system calls it from its own units, which are preelaborated and
   --  may run before this package is elaborated, or if nothing withs it
   --  (#363). Until then, the objects are as the loader left them, and
   --  nothing reads them. Only scalars with static values are set when
   --  the program is loaded.

   Started : Boolean := False;
   --  Start has set Threads, the queues and the messages.

   Running_Thread : Thread_Id := Main_Thread;

   type Queue_Array is array (Thread_Priority) of Thread_Id;

   Queue_First : Queue_Array;
   Queue_Last  : Queue_Array;

   Hold_Count : Natural := 0;
   Open_Count : Natural := 0;
   --  The open calls that threads wait on.

   Receive_Cap  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Restored_Cap : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Signals_Registered : Boolean := False;
   --  Whether the kernel has the signal endpoint, which it sends signals
   --  to only once the process has registered it.

   Signal_Cap   : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Timer_Handle : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The cap that receives on every endpoint; the receive cap for the
   --  restore notice's endpoint, which only registers it; the signal cap
   --  for Timeout_Bit; and the timer that is set, if any.

   Armed          : Boolean := False;
   Armed_Deadline : Rose.Words.Word_64 := 0;
   --  A timer is set, for Armed_Deadline.

   Timer_Source : Timer_Setter := null;
   On_Restored  : Restored_Handler := null;

   Pending_Signals : Rose.Words.Word_32 := 0;

   In_Scheduler : Boolean := False;
   --  The library is waiting for an event, or handling one: a call that
   --  it makes then, to set the timer or for the restore handler, waits
   --  with every thread, and doesn't come back through Scheduled_Call.

   Serving : Boolean := False;
   --  A thread has waited for a message, as Rose.Server does: the signals
   --  that no thread waits for, and the restore notice, are passed on as
   --  messages (#363).

   Hook_Set : Boolean := False;
   --  Scheduled_Call is the call hook, since the first thread was made.

   Max_Messages : constant := 8;

   type Message_Array is
     array (1 .. Max_Messages) of Rose.Invocation.Invocation_Record;
   pragma Suppress_Initialization (Message_Array);

   Messages      : Message_Array;
   Message_Count : Natural := 0;
   --  The messages that came while no thread waited for one, oldest
   --  first.

   procedure Switch
     (From : System.Address;
      To   : System.Address)
     with Import, Convention => C, External_Name => "rose_thread_switch";
   --  Save the running thread's state on its stack and its stack pointer
   --  at From, and go on with the thread whose stack pointer is To
   --  (rts/user/support/rose-thread-switch.c).

   procedure Thread_Start
     with Convention => C;
   --  Where a new thread starts: run its code, end it, and switch away.

   function New_Stack
     (Stack      : System.Address;
      Stack_Size : System.Storage_Elements.Storage_Count;
      Start      : System.Address)
      return System.Address;
   --  Lay out the Stack_Size bytes at Stack as if a thread had switched
   --  away there, to return into Start, and return the stack pointer.
   --  It is the machine's (src/library/kernelapi/arch).

   function Any_Ready return Boolean;
   --  True if a thread is ready.

   procedure Arm_Timer;
   --  Set a timer for the earliest deadline, unless one is set for it or
   --  earlier.

   procedure Check_Not_Held;
   --  Raise Program_Error if switching is held.

   procedure Deliver_Signals;
   --  Give the pending signals to the threads that wait for them.

   procedure Dispatch (Params : in out Rose.Invocation.Invocation_Record);
   --  Make ready the thread that the received Params is for.

   procedure Make_Ready (Thread : Thread_Id);
   --  Put Thread at the end of its priority's ready queue.

   function Next_Ready return Thread_Id;
   --  Take the first thread of the highest ready priority off its queue,
   --  or return Null_Thread if none is ready.

   procedure Open_Receive_Cap;
   --  Make Receive_Cap, if that isn't done yet.

   procedure Pass_Message (Params : Rose.Invocation.Invocation_Record);
   --  Give Params to a thread that waits for a message, or keep it for
   --  the next one that does.

   procedure Register_Notices;
   --  Register the endpoints of the restore notice and of signals, if
   --  that isn't done yet. The kernel sends them only to a process that
   --  has, and the library does only when it needs them: to set a timer,
   --  for a restore handler, or for a thread that waits for signals. A
   --  process that only serves gets them as Rose.Server registers them.

   procedure Scheduled_Call
     (Params  : in out Rose.Invocation.Invocation_Record;
      Handled : out Boolean);
   --  The call hook (Rose.System_Calls.Set_Call_Hook): make the call with
   --  Call, so that only the thread that makes it waits, unless the
   --  library makes it itself, while it waits for an event, or switching
   --  is held.

   procedure Reply_Error
     (Call  : Rose.Invocation.Invocation_Record;
      Error : Rose.Invocation.Invocation_Error);
   --  Fail Call, a message received, with Error.

   procedure Start;
   pragma Inline (Start);
   --  Set the library's state, the first time it is called.

   procedure Switch_Away;
   --  The running thread is no longer running: go on with the next ready
   --  thread, waiting for events until one is ready. It returns when the
   --  thread that called it runs again.

   procedure Wait_For_Event;
   --  Wake the threads whose deadlines have passed, or else receive the
   --  next event and dispatch it.

   function Waits_For_Deadline (Thread : Thread_Record) return Boolean
   is (Thread.State = Delaying
       or else (Thread.State = Suspended and then Thread.Timed));
   --  True if Thread waits until its Deadline.

   procedure Wake_Expired;
   --  Make ready each thread whose deadline has passed.

   ---------------
   -- Any_Ready --
   ---------------

   function Any_Ready return Boolean is
   begin
      return (for some First of Queue_First => First /= Null_Thread);
   end Any_Ready;

   ---------------
   -- Arm_Timer --
   ---------------

   procedure Arm_Timer is
      Found    : Boolean := False;
      Earliest : Rose.Words.Word_64 := Rose.Words.Word_64'Last;
   begin
      for Thread of Threads loop
         if Waits_For_Deadline (Thread) then
            Found := True;
            if Thread.Deadline < Earliest then
               Earliest := Thread.Deadline;
            end if;
         end if;
      end loop;

      if not Found
        or else (Armed and then Armed_Deadline <= Earliest)
      then
         return;
      end if;

      Register_Notices;

      if Signal_Cap = Rose.Capabilities.Null_Capability then
         Signal_Cap := Rose.System_Calls.Create_Signal_Cap (Timeout_Bit);
         if Signal_Cap = Rose.Capabilities.Null_Capability then
            raise Program_Error with "Rose.Threads: no signal cap";
         end if;
      end if;

      declare
         Now          : constant Rose.Words.Word_64 :=
                          Rose.Clock_Source.Monotonic;
         Nanoseconds  : constant Rose.Words.Word_64 :=
                          (if Earliest > Now then Earliest - Now else 0);
         Milliseconds : constant Rose.Words.Word_64 :=
                          Rose.Words.Word_64'Max
                            (1, (Nanoseconds + 999_999) / 1_000_000);
      begin
         if Timer_Handle /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Timer_Handle);
         end if;

         --  A timer that this replaces isn't cancelled: when it fires,
         --  its signal only wakes the threads whose deadlines have passed,
         --  which are none.

         Timer_Handle :=
           Timer_Source
             (Rose.Words.Word
                (Rose.Words.Word_64'Min
                   (Milliseconds,
                    Rose.Words.Word_64 (Rose.Words.Word_32'Last))),
              Signal_Cap);
         Armed := True;
         Armed_Deadline := Earliest;
      end;
   end Arm_Timer;

   ----------
   -- Call --
   ----------

   procedure Call (Params : in out Rose.Invocation.Invocation_Record) is
      Request : constant Rose.Invocation.Invocation_Record := Params;
      Work    : aliased Rose.Invocation.Invocation_Record;
      This    : Thread_Record renames Threads (Running_Thread);
   begin
      Start;

      --  While switching is held, no other thread may run, so the call
      --  blocks the process, as it would without the library (#363): a
      --  protected action, or the run-time system's own lock around
      --  Ada.Text_IO, can make one.

      if Hold_Count > 0 then
         Work := Request;
         Rose.System_Calls.Invoke_Capability (Work);
         Params := Work;
         return;
      end if;

      loop
         Work := Request;
         Work.Control.Flags (Rose.Invocation.Open_Call) := True;
         Rose.System_Calls.Invoke_Capability (Work);

         exit when not Work.Control.Flags (Rose.Invocation.Error);

         --  Every open-call slot is taken. A reply to one of this
         --  process's calls frees one; with none open, nothing can.

         if Work.Control.Error /= Rose.Invocation.Request_Would_Block
           or else Open_Count = 0
         then
            Params := Work;
            return;
         end if;

         This.State := Waiting_Slot;
         Switch_Away;
      end loop;

      --  Only an endpoint makes an open call, and its result says that
      --  the call is open. A kernel cap answers at once, and its result
      --  is the reply (#363).

      if not (Work.Control.Flags (Rose.Invocation.Open_Call)
              and then Work.Control.Flags (Rose.Invocation.Reply))
      then
         Params := Work;
         return;
      end if;

      Open_Count := Open_Count + 1;
      This.Number := Rose.System_Calls.Call_Number (Work);
      This.Params := Work'Address;
      This.State := Calling;
      Switch_Away;
      Params := Work;
   end Call;

   --------------------
   -- Check_Not_Held --
   --------------------

   procedure Check_Not_Held is
   begin
      if Hold_Count > 0 then
         raise Program_Error with "Rose.Threads: blocking while held";
      end if;
   end Check_Not_Held;

   -----------
   -- Clock --
   -----------

   function Clock return Rose.Words.Word_64 is
   begin
      return Rose.Clock_Source.Monotonic;
   end Clock;

   ------------
   -- Create --
   ------------

   function Create
     (Code       : not null Thread_Code;
      Argument   : System.Address;
      Stack      : System.Address;
      Stack_Size : System.Storage_Elements.Storage_Count;
      Buffer     : System.Address;
      Priority   : Thread_Priority := Default_Priority)
      return Thread_Id
   is
   begin
      Start;
      if Stack_Size < Min_Stack_Size then
         return Null_Thread;
      end if;

      for Id in Threads'Range loop
         if Id /= Main_Thread
           and then Threads (Id).State in Free | Ended
         then
            Threads (Id) := Free_Thread;
            Threads (Id).Stack_Pointer :=
              New_Stack (Stack, Stack_Size, Thread_Start'Address);
            Threads (Id).Priority := Priority;
            Threads (Id).Code := Code;
            Threads (Id).Argument := Argument;
            if Buffer /= System.Null_Address then
               Threads (Id).Buffer := Buffer;
               Threads (Id).Buffer_Length := Buffer_Size;
            end if;
            Make_Ready (Id);

            --  From now on, a call waits only in the thread that makes it.

            if not Hook_Set then
               Rose.System_Calls.Set_Call_Hook (Scheduled_Call'Access);
               Hook_Set := True;
            end if;

            return Id;
         end if;
      end loop;

      return Null_Thread;
   end Create;

   -------------
   -- Current --
   -------------

   function Current return Thread_Id is
   begin
      return Running_Thread;
   end Current;

   ----------
   -- Data --
   ----------

   function Data return System.Address is
   begin
      Start;
      return Threads (Running_Thread).Data;
   end Data;

   -----------------
   -- Delay_For --
   -----------------

   procedure Delay_For (Nanoseconds : Rose.Words.Word_64) is
      Now : constant Rose.Words.Word_64 := Rose.Clock_Source.Monotonic;
   begin
      Delay_Until
        (if Rose.Words.Word_64'Last - Now < Nanoseconds
         then Rose.Words.Word_64'Last
         else Now + Nanoseconds);
   end Delay_For;

   -----------------
   -- Delay_Until --
   -----------------

   procedure Delay_Until (Deadline : Rose.Words.Word_64) is
      This : Thread_Record renames Threads (Running_Thread);
   begin
      Start;
      Check_Not_Held;

      if Deadline <= Rose.Clock_Source.Monotonic then
         Yield;
         return;
      end if;

      This.Deadline := Deadline;
      This.State := Delaying;
      Switch_Away;
   end Delay_Until;

   ---------------------
   -- Deliver_Signals --
   ---------------------

   procedure Deliver_Signals is
   begin
      for Id in Threads'Range loop
         declare
            Thread : Thread_Record renames Threads (Id);
         begin
            if Thread.State = Waiting_Signals
              and then (Pending_Signals and Thread.Mask) /= 0
            then
               Thread.Signals := Pending_Signals and Thread.Mask;
               Pending_Signals := Pending_Signals and not Thread.Mask;
               Make_Ready (Id);
            end if;
         end;
      end loop;
   end Deliver_Signals;

   --------------
   -- Dispatch --
   --------------

   procedure Dispatch (Params : in out Rose.Invocation.Invocation_Record) is
   begin

      --  A reply to an open call comes on no endpoint, and has the call's
      --  number (#1068).

      if Params.Endpoint = 0
        and then Params.Control.Flags (Rose.Invocation.Reply)
      then
         for Id in Threads'Range loop
            declare
               Thread : Thread_Record renames Threads (Id);
            begin
               if Thread.State = Calling
                 and then Thread.Number
                   = Rose.System_Calls.Call_Number (Params)
               then
                  declare
                     Reply : Rose.Invocation.Invocation_Record
                       with Import, Address => Thread.Params;
                  begin
                     Reply := Params;
                  end;
                  Open_Count := Open_Count - 1;
                  Make_Ready (Id);

                  --  The reply freed a slot for the calls that wait for
                  --  one.

                  for Waiting in Threads'Range loop
                     if Threads (Waiting).State = Waiting_Slot then
                        Make_Ready (Waiting);
                     end if;
                  end loop;
                  exit;
               end if;
            end;
         end loop;

      elsif Params.Endpoint
        = Rose.Interfaces.Processes.Signalled.Signal_Endpoint
      then
         declare
            Bits : Rose.Words.Word_32 :=
                     Rose.Words.Word_32
                       (Params.Data (0) and 16#FFFF_FFFF#);
         begin
            if (Bits and 2 ** Timeout_Bit) /= 0 then
               Bits := Bits and not (2 ** Timeout_Bit);
               Wake_Expired;

               --  The timer forgets a timer that has fired (#503). One
               --  that this one replaced may fire later, for nothing. The
               --  timer can also fire before the deadline, as it counts
               --  whole ticks: the next wait sets it again for what is
               --  left, rather than wait for a signal that won't come.

               Armed := False;
               if Timer_Handle /= Rose.Capabilities.Null_Capability then
                  Rose.System_Calls.Delete_Cap (Timer_Handle);
                  Timer_Handle := Rose.Capabilities.Null_Capability;
               end if;
            end if;

            Pending_Signals := Pending_Signals or Bits;
            Deliver_Signals;

            --  In a process that serves, the signals that no thread
            --  waits for go to the server, as they did when it received
            --  them itself (#363).

            if Serving and then Pending_Signals /= 0 then
               declare
                  Forward : Rose.Invocation.Invocation_Record := Params;
               begin
                  Forward.Data (0) := Rose.Words.Word (Pending_Signals);
                  Pending_Signals := 0;
                  Pass_Message (Forward);
               end;
            end if;
         end;

      elsif Params.Endpoint
        = Rose.Interfaces.Processes.Restorable.Restored_Endpoint
        and then Params.Reply_Cap = Rose.Capabilities.Null_Capability
      then

         --  The timer service is a boot module, which has lost the timer
         --  (#1378), so the next wait sets it again.

         Armed := False;
         if Timer_Handle /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Timer_Handle);
            Timer_Handle := Rose.Capabilities.Null_Capability;
         end if;

         if On_Restored /= null then
            On_Restored.all;
         end if;

         --  The server has its own work to do at a restore, such as
         --  forgetting the calls whose callers weren't restored (#1114).

         if Serving then
            Pass_Message (Params);
         end if;

      else
         Pass_Message (Params);
      end if;
   end Dispatch;

   ---------------
   -- Has_Ended --
   ---------------

   function Has_Ended (Thread : Thread_Id) return Boolean is
   begin
      Start;
      return Thread /= Null_Thread and then Threads (Thread).State = Ended;
   end Has_Ended;

   --------------
   -- Has_Time --
   --------------

   function Has_Time return Boolean is
   begin
      return Timer_Source /= null and then Rose.Clock_Source.Has_Monotonic;
   end Has_Time;

   --------------------
   -- Hold_Switching --
   --------------------

   procedure Hold_Switching is
   begin
      Hold_Count := Hold_Count + 1;
   end Hold_Switching;

   ----------------
   -- Make_Ready --
   ----------------

   procedure Make_Ready (Thread : Thread_Id) is
      Priority : constant Thread_Priority := Threads (Thread).Priority;
   begin
      Threads (Thread).State := Ready;
      Threads (Thread).Next := Null_Thread;
      if Queue_Last (Priority) = Null_Thread then
         Queue_First (Priority) := Thread;
      else
         Threads (Queue_Last (Priority)).Next := Thread;
      end if;
      Queue_Last (Priority) := Thread;
   end Make_Ready;

   ----------------
   -- New_Stack --
   ----------------

   function New_Stack
     (Stack      : System.Address;
      Stack_Size : System.Storage_Elements.Storage_Count;
      Start      : System.Address)
      return System.Address
   is separate;

   ----------------
   -- Next_Ready --
   ----------------

   function Next_Ready return Thread_Id is
   begin
      for Priority in reverse Thread_Priority loop
         declare
            First : constant Thread_Id := Queue_First (Priority);
         begin
            if First /= Null_Thread then
               Queue_First (Priority) := Threads (First).Next;
               if Queue_First (Priority) = Null_Thread then
                  Queue_Last (Priority) := Null_Thread;
               end if;
               Threads (First).Next := Null_Thread;
               return First;
            end if;
         end;
      end loop;

      return Null_Thread;
   end Next_Ready;

   -----------------------
   -- Open_Receive_Cap --
   ----------------------

   procedure Open_Receive_Cap is
   begin
      if Receive_Cap = Rose.Capabilities.Null_Capability then
         Receive_Cap :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Rose.System_Calls.Create_Endpoint_Capability);
         if Receive_Cap = Rose.Capabilities.Null_Capability then
            raise Program_Error with "Rose.Threads: no endpoint cap";
         end if;
      end if;
   end Open_Receive_Cap;

   ------------------
   -- Pass_Message --
   ------------------

   procedure Pass_Message (Params : Rose.Invocation.Invocation_Record) is
   begin
      for Id in Threads'Range loop
         declare
            Thread : Thread_Record renames Threads (Id);
         begin
            if Thread.State = Waiting_Message then
               declare
                  Message : Rose.Invocation.Invocation_Record
                    with Import, Address => Thread.Params;
               begin
                  Message := Params;
               end;
               Make_Ready (Id);
               return;
            end if;
         end;
      end loop;

      if Message_Count < Max_Messages then
         Message_Count := Message_Count + 1;
         Messages (Message_Count) := Params;
      else
         Reply_Error (Params, Rose.Invocation.Request_Would_Block);
      end if;
   end Pass_Message;

   ----------------------
   -- Register_Notices --
   ----------------------

   procedure Register_Notices is
      Was_In_Scheduler : constant Boolean := In_Scheduler;
   begin
      In_Scheduler := True;

      --  The kernel sends the restore notice only to a process that has
      --  the endpoint (ADR 0004).

      if Restored_Cap = Rose.Capabilities.Null_Capability then
         Restored_Cap :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Rose.System_Calls.Create_Endpoint_Capability,
              Rose.Interfaces.Processes.Restorable.Restored_Endpoint);
      end if;

      --  As for the restore notice, the kernel sends a signal to a
      --  process only once it has registered the endpoint, as
      --  Rose.Server.Set_Signal_Handler does.

      if not Signals_Registered then
         Rose.System_Calls.Server.Create_Anonymous_Endpoint
           (Rose.System_Calls.Create_Endpoint_Capability,
            Rose.Interfaces.Processes.Signalled.Signal_Endpoint);
         Signals_Registered := True;
      end if;

      In_Scheduler := Was_In_Scheduler;
   end Register_Notices;

   -----------------------
   -- Release_Switching --
   -----------------------

   procedure Release_Switching is
   begin
      if Hold_Count = 0 then
         raise Program_Error with "Rose.Threads: switching isn't held";
      end if;
      Hold_Count := Hold_Count - 1;
   end Release_Switching;

   -----------------
   -- Reply_Error --
   -----------------

   procedure Reply_Error
     (Call  : Rose.Invocation.Invocation_Record;
      Error : Rose.Invocation.Invocation_Error)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Call.Reply_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Reply (Params, Call.Reply_Cap);
         Rose.System_Calls.Send_Error (Params, Error);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Reply_Error;

   ------------
   -- Resume --
   ------------

   procedure Resume (Thread : Thread_Id) is
      T : Thread_Record renames Threads (Thread);
   begin
      Start;
      if T.State = Suspended then
         T.Woken := True;
         Make_Ready (Thread);
      elsif T.State not in Free | Ended then
         T.Resumed := True;
      end if;
   end Resume;

   ----------------
   -- RTS_Create --
   ----------------

   function RTS_Create
     (Code       : System.Address;
      Argument   : System.Address;
      Stack      : System.Address;
      Stack_Size : Integer;
      Buffer     : System.Address;
      Priority   : Integer)
      return Integer
   is
      function To_Code is
        new Ada.Unchecked_Conversion (System.Address, Thread_Code);

      --  Ada's priorities, System.Any_Priority, are 0 .. 98, and its
      --  default, 48, is Default_Priority.

      Mapped : constant Thread_Priority :=
                 Thread_Priority
                   (Integer'Min (98, Integer'Max (0, Priority))
                    * Integer (Thread_Priority'Last) / 98);
   begin
      return Integer
        (Create
           (Code       => To_Code (Code),
            Argument   => Argument,
            Stack      => Stack,
            Stack_Size =>
              System.Storage_Elements.Storage_Count (Stack_Size),
            Buffer     => Buffer,
            Priority   => Mapped));
   end RTS_Create;

   -----------------
   -- RTS_Current --
   -----------------

   function RTS_Current return Integer is
   begin
      return Integer (Running_Thread);
   end RTS_Current;

   --------------
   -- RTS_Data --
   --------------

   function RTS_Data return System.Address is
   begin
      return Data;
   end RTS_Data;

   -------------------
   -- RTS_Has_Ended --
   -------------------

   function RTS_Has_Ended (Thread : Integer) return Integer is
   begin
      return Boolean'Pos (Has_Ended (Thread_Id (Thread)));
   end RTS_Has_Ended;

   ------------------
   -- RTS_Has_Time --
   ------------------

   function RTS_Has_Time return Integer is
   begin
      return Boolean'Pos (Has_Time);
   end RTS_Has_Time;

   --------------
   -- RTS_Hold --
   --------------

   procedure RTS_Hold is
   begin
      Hold_Switching;
   end RTS_Hold;

   -----------------
   -- RTS_Release --
   -----------------

   procedure RTS_Release is
   begin
      Release_Switching;
   end RTS_Release;

   ----------------
   -- RTS_Resume --
   ----------------

   procedure RTS_Resume (Thread : Integer) is
   begin
      Resume (Thread_Id (Thread));
   end RTS_Resume;

   ------------------
   -- RTS_Set_Data --
   ------------------

   procedure RTS_Set_Data (Data : System.Address) is
   begin
      Set_Data (Data);
   end RTS_Set_Data;

   -----------------
   -- RTS_Suspend --
   -----------------

   procedure RTS_Suspend is
   begin
      Suspend;
   end RTS_Suspend;

   -----------------------
   -- RTS_Suspend_Until --
   -----------------------

   function RTS_Suspend_Until (Deadline : Rose.Words.Word_64) return Integer
   is
   begin
      return Boolean'Pos (Suspend_Until (Deadline));
   end RTS_Suspend_Until;

   ---------------
   -- RTS_Yield --
   ---------------

   procedure RTS_Yield is
   begin
      Yield;
   end RTS_Yield;

   --------------------
   -- Scheduled_Call --
   --------------------

   procedure Scheduled_Call
     (Params  : in out Rose.Invocation.Invocation_Record;
      Handled : out Boolean)
   is
   begin
      Handled := not In_Scheduler and then Hold_Count = 0;
      if Handled then
         Call (Params);
      end if;
   end Scheduled_Call;

   --------------
   -- Set_Data --
   --------------

   procedure Set_Data (Data : System.Address) is
   begin
      Start;
      Threads (Running_Thread).Data := Data;
   end Set_Data;

   --------------------------
   -- Set_Restored_Handler --
   --------------------------

   procedure Set_Restored_Handler (Handler : Restored_Handler) is
   begin
      On_Restored := Handler;
      Register_Notices;
   end Set_Restored_Handler;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      if Started then
         return;
      end if;

      Threads := (others => Free_Thread);
      Threads (Main_Thread).State := Running;
      Queue_First := (others => Null_Thread);
      Queue_Last := (others => Null_Thread);
      Message_Count := 0;
      Started := True;
   end Start;

   -------------
   -- Suspend --
   -------------

   procedure Suspend is
      This : Thread_Record renames Threads (Running_Thread);
      Held : constant Natural := Hold_Count;
   begin
      Start;
      if This.Resumed then
         This.Resumed := False;
         return;
      end if;

      --  The thread waits with switching released, as a condition
      --  variable releases its mutex: the others run while it waits.

      Hold_Count := 0;
      This.Timed := False;
      This.State := Suspended;
      Switch_Away;
      Hold_Count := Held;
   end Suspend;

   -------------------
   -- Suspend_Until --
   -------------------

   function Suspend_Until (Deadline : Rose.Words.Word_64) return Boolean is
      This : Thread_Record renames Threads (Running_Thread);
      Held : constant Natural := Hold_Count;
   begin
      Start;
      if This.Resumed then
         This.Resumed := False;
         return True;
      end if;

      if Deadline <= Rose.Clock_Source.Monotonic then
         return False;
      end if;

      Hold_Count := 0;
      This.Woken := False;
      This.Timed := True;
      This.Deadline := Deadline;
      This.State := Suspended;
      Switch_Away;
      This.Timed := False;
      Hold_Count := Held;
      return This.Woken;
   end Suspend_Until;

   -----------------
   -- Switch_Away --
   -----------------

   procedure Switch_Away is
      From : constant Thread_Id := Running_Thread;
      Next : Thread_Id := Next_Ready;
   begin
      while Next = Null_Thread loop
         Wait_For_Event;
         Next := Next_Ready;
      end loop;

      Threads (Next).State := Running;

      if Next /= From then

         --  Each thread has its own invocation buffer: a reply's data
         --  stays in the buffer of the thread that made the call until it
         --  copies it out, whatever the other threads call meanwhile
         --  (#2115). The buffer is saved here, rather than set once, so
         --  that a thread's own Use_Buffer lasts.

         Threads (From).Buffer := Rose.System_Calls.Buffer_Address;
         Threads (From).Buffer_Length := Rose.System_Calls.Buffer_Length;
         Rose.System_Calls.Use_Buffer
           (Threads (Next).Buffer, Threads (Next).Buffer_Length);

         Running_Thread := Next;
         Switch (Threads (From).Stack_Pointer'Address,
                 Threads (Next).Stack_Pointer);
      end if;
   end Switch_Away;

   --------------------
   -- Switching_Held --
   --------------------

   function Switching_Held return Boolean is
   begin
      return Hold_Count > 0;
   end Switching_Held;

   ------------------
   -- Thread_Start --
   ------------------

   procedure Thread_Start is
      This : Thread_Record renames Threads (Running_Thread);
   begin
      begin
         This.Code (This.Argument);
      exception
         when others =>
            null;
      end;

      Hold_Count := 0;
      This.State := Ended;
      Switch_Away;
   end Thread_Start;

   ---------------
   -- Use_Timer --
   ---------------

   procedure Use_Timer (Set_Timer : not null Timer_Setter) is
   begin
      Timer_Source := Set_Timer;
      Rose.Clock_Source.Set_Waiter (Delay_Until'Access);
   end Use_Timer;

   --------------------
   -- Wait_For_Event --
   --------------------

   procedure Wait_For_Event is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      In_Scheduler := True;

      if Has_Time then
         Wake_Expired;
         if Any_Ready then
            In_Scheduler := False;
            return;
         end if;
         Arm_Timer;
      end if;

      --  A message comes with its sender's buffer, which the kernel maps
      --  into one of the process's shared slots (#1910): the receive only
      --  says that it expects one. The process's own buffer isn't lent to
      --  the receive, and isn't cleared, since a thread's open call may
      --  have lent it, and the reply's data is in it until that thread
      --  copies it out (#1969).

      Open_Receive_Cap;
      Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
      Rose.System_Calls.Receive_Words
        (Params, Natural (Rose.Invocation.Parameter_Word_Index'Last) + 1);
      Rose.System_Calls.Receive_Caps
        (Params, Natural (Rose.Invocation.Capability_Index'Last) + 1);
      Rose.System_Calls.Expect_Buffer (Params);
      Rose.System_Calls.Invoke_Capability (Params);
      Dispatch (Params);

      In_Scheduler := False;
   exception
      when others =>
         In_Scheduler := False;
         raise;
   end Wait_For_Event;

   ------------------
   -- Wait_Message --
   ------------------

   procedure Wait_Message
     (Params : out Rose.Invocation.Invocation_Record)
   is
      This : Thread_Record renames Threads (Running_Thread);
   begin
      Start;
      Check_Not_Held;
      Serving := True;

      if Message_Count > 0 then
         Params := Messages (1);
         Messages (1 .. Message_Count - 1) := Messages (2 .. Message_Count);
         Message_Count := Message_Count - 1;
         return;
      end if;

      This.Params := Params'Address;
      This.State := Waiting_Message;
      Switch_Away;
   end Wait_Message;

   ------------------
   -- Wait_Signals --
   ------------------

   procedure Wait_Signals
     (Mask    : Rose.Words.Word_32;
      Signals : out Rose.Words.Word_32)
   is
      This : Thread_Record renames Threads (Running_Thread);
   begin
      Start;
      Check_Not_Held;

      if (Pending_Signals and Mask) /= 0 then
         Signals := Pending_Signals and Mask;
         Pending_Signals := Pending_Signals and not Mask;
         return;
      end if;

      Register_Notices;
      This.Mask := Mask;
      This.State := Waiting_Signals;
      Switch_Away;
      Signals := This.Signals;
   end Wait_Signals;

   ------------------
   -- Wake_Expired --
   ------------------

   procedure Wake_Expired is
      Now : constant Rose.Words.Word_64 := Rose.Clock_Source.Monotonic;
   begin
      for Id in Threads'Range loop
         if Waits_For_Deadline (Threads (Id))
           and then Threads (Id).Deadline <= Now
         then
            Make_Ready (Id);
         end if;
      end loop;
   end Wake_Expired;

   -----------
   -- Yield --
   -----------

   procedure Yield is
      Others_Ready : Boolean := False;
   begin
      Start;
      if Hold_Count > 0 then
         return;
      end if;

      for Priority in Thread_Priority loop
         if Priority >= Threads (Running_Thread).Priority
           and then Queue_First (Priority) /= Null_Thread
         then
            Others_Ready := True;
         end if;
      end loop;

      if Others_Ready then
         Make_Ready (Running_Thread);
         Switch_Away;
      end if;
   end Yield;

end Rose.Threads;
