with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Words;

package Rose.Threads is

   --  User-level threads (ADR 0043, sections 1, 4 and 7; #1069): flows of
   --  control in one process, each on its own stack, which this library
   --  switches between when one blocks. The kernel sees one process. A
   --  thread's stack and registers are in the process's memory, so a
   --  checkpoint saves them, and a restore brings them back.
   --
   --  A thread blocks only through this package: Call, Delay_Until,
   --  Delay_For, Wait_Message, Wait_Signals and Yield. Once a thread has
   --  been created, Rose.System_Calls.Invoke_Capability gives Call every
   --  call that waits for a reply (Set_Call_Hook), so a client call waits
   --  only in its thread (#363). Rose.Server receives with Wait_Message.
   --  Anything else that waits, such as a receive made directly, waits
   --  with every thread of the process. When no thread is ready, the
   --  library receives on every endpoint, and the next reply, message,
   --  signal or restore makes the thread that waits for it ready.
   --
   --  Nothing here is specific to Ada: the tasking run-time (#363) and a
   --  process scheduler (#1066) are built on it. A switch happens only
   --  when a thread blocks or yields; preemption comes with the kernel's
   --  upcall (#1070).

   Max_Threads : constant := 32;

   type Thread_Id is range 0 .. Max_Threads;

   Null_Thread : constant Thread_Id := 0;
   Main_Thread : constant Thread_Id := 1;
   --  The thread that the process started with, on its own stack.

   type Thread_Priority is range 0 .. 31;
   --  Higher runs first. Threads of one priority run in the order they
   --  became ready.

   Default_Priority : constant Thread_Priority := 15;

   type Thread_Code is access procedure (Argument : System.Address);

   Min_Stack_Size : constant := 4096;

   function Create
     (Code       : not null Thread_Code;
      Argument   : System.Address;
      Stack      : System.Address;
      Stack_Size : System.Storage_Elements.Storage_Count;
      Priority   : Thread_Priority := Default_Priority)
      return Thread_Id;
   --  A new thread, ready, that runs Code (Argument) on the Stack_Size
   --  bytes at Stack, which the caller keeps for as long as the thread
   --  runs. The thread ends when Code returns, or raises an exception,
   --  which is dropped. Null_Thread if Max_Threads threads are running,
   --  or Stack_Size is less than Min_Stack_Size. Nothing guards the end
   --  of the stack, so Stack_Size has to be enough for Code.

   function Current return Thread_Id;
   --  The thread that is running.

   function Has_Ended (Thread : Thread_Id) return Boolean;
   --  True if Thread was created, and its code has returned.

   procedure Yield;
   --  Let the other ready threads of the same or a higher priority run
   --  first. If none is ready, and a thread waits for a reply, a message,
   --  signals or time, Yield first takes the events that have come, as a
   --  thread that blocks would, without waiting for one. So a thread can
   --  spin on Yield until another thread's call ends (#2166), though it
   --  is better to block, in a protected entry or Suspend, since a
   --  spinning thread keeps the process running.

   procedure Call (Params : in out Rose.Invocation.Invocation_Record);
   --  Make the call that Params holds, as Rose.System_Calls.Invoke_
   --  Capability would, and return with its reply in Params. The call is
   --  made as an open call (ADR 0043, section 3), so the other threads run
   --  while this one waits for the reply. A call that the kernel refuses
   --  because the process has Rose.Limits.Max_Open_Calls open waits for
   --  one of them to be answered, and is made again. An Interrupt ends
   --  the call with the error Interrupted (ADR 0006, section 4). A call
   --  to a kernel cap, which answers at once, returns at once. While
   --  switching is held, the call is made as it would be without the
   --  library, and the whole process waits for the reply.
   --
   --  An open call that lends the process's invocation buffer (Rose.
   --  System_Calls.Use_Buffer) lends a buffer of the library's instead,
   --  with the same bytes in it, so that the other threads can use the
   --  process's buffer while the call is open. When the reply comes, the
   --  bytes that the server could write are copied back into the
   --  process's buffer before Call returns, and the thread reads them
   --  there before it blocks again (#2115).

   --  Time (ADR 0043, section 4). The library sets one timer at a time,
   --  for the earliest deadline of its waiting threads, which signals
   --  Timeout_Bit. The run-time system has no caps of its own, so the
   --  clock is the one that Rose.Clock.Open registers with Rose.Clock_
   --  Source, and the timer is set through the Timer_Setter that Rose.
   --  Timer.Open gives Use_Timer. The generated main opens both, for the
   --  Time.Clock_Service and Time.Timer_Service roles. Setting a timer
   --  needs a Create_Signal cap too (Rose.System_Calls.Use_Capabilities),
   --  from the Caps.Create_Signal role.

   Timeout_Bit : constant := 30;
   --  The process's own signal bit for the timer. A program that uses
   --  the library's time can't use it for anything else.

   type Timer_Setter is access function
     (Milliseconds : Rose.Words.Word;
      Signal       : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Invoke Signal after Milliseconds, and return a cap for the timer,
   --  which the library deletes when it no longer needs it.
   --
   --  The library sets a timer while it waits for an event, on the stack
   --  of the thread that is going to wait, and the run-time system takes
   --  that thread's task for the running one. So the setter mustn't make
   --  the run-time system act for the task: an object of a class-wide
   --  limited type, for one, could have tasks in it, and the compiler
   --  activates and completes a master around it, which sets the task's
   --  state to Runnable. A task asleep in an entry call then isn't woken
   --  when the call is served, and waits until its timeout, if it has one
   --  (#2261).

   procedure Use_Timer (Set_Timer : not null Timer_Setter);
   --  Set timers with Set_Timer, and wait in Delay_Until for the delays
   --  of Ada.Calendar.Delays (Rose.Clock_Source.Set_Waiter).

   function Has_Time return Boolean;
   --  True once the clock has been opened and Use_Timer called.

   function Clock return Rose.Words.Word_64
     with Pre => Has_Time;
   --  Nanoseconds that never go backwards, including across a restore:
   --  Rose.Clock_Source.Monotonic.

   procedure Delay_Until (Deadline : Rose.Words.Word_64)
     with Pre => Has_Time;
   --  Wait until Clock is at least Deadline.

   procedure Delay_For (Nanoseconds : Rose.Words.Word_64)
     with Pre => Has_Time;

   procedure Wait_Message (Params : out Rose.Invocation.Invocation_Record);
   --  Wait for the next message to one of the process's endpoints. A
   --  message that comes while no thread waits for one is kept, a few of
   --  them, and a call that finds no room fails with Request_Would_Block.
   --  Messages are received with every data word and cap, and with the
   --  buffer that the sender lends, if it lends one.
   --  Once a thread has waited for a message, the signals that no thread
   --  waits for, and the restore notice, come as messages too, as they
   --  came to a server that received them itself.

   procedure Wait_Signals
     (Mask    : Rose.Words.Word_32;
      Signals : out Rose.Words.Word_32);
   --  Wait until one of the signal bits in Mask has been set (ADR 0006),
   --  and return those that have, which are then clear. A bit that is set
   --  while no thread waits for it is kept until one does.

   procedure Hold_Switching;
   procedure Release_Switching;
   function Switching_Held return Boolean;
   --  A count of holds, for protected actions and other state that one
   --  thread changes at a time. While it is held, Yield does nothing, a
   --  call blocks the whole process, and waiting for time, a message or
   --  signals raises Program_Error. Until the kernel can preempt a
   --  thread (#1070), nothing else is needed: threads switch only when
   --  they block. With preemption, a switch that comes while it is held
   --  waits until it isn't, and no caller changes.

   type Restored_Handler is access procedure;

   procedure Handle_Restored;
   --  Have the kernel tell the process of a restore: the Restored signal,
   --  which comes before anything else it receives (#1077), and which
   --  the kernel sends to a process that has registered the endpoints of
   --  Restorable.Restored and of signals. A Restorable server needs it,
   --  and Rose.Server asks for it when one registers its Restored
   --  handler. The library gives the server the restore notice,
   --  Restorable.Restored, when the signal comes.

   procedure Keep_Restored (Params : Rose.Invocation.Invocation_Record);
   --  A receive made directly, such as Rose.Timer_Waits', that takes a
   --  signal message with the Restored bit gives it here, so that the
   --  restore isn't lost: the next wait for an event dispatches it before
   --  anything else, as if that wait had taken it. Only the Restored bit
   --  is kept, with the reply caps after it: the caller deals with the
   --  others.

   procedure Pausable_Call (Params : in out Rose.Invocation.Invocation_Record);
   --  Make the call that Params holds, and return with its reply in
   --  Params, as Rose.System_Calls.Invoke_Capability would, but hear the
   --  signals that the process handles while it waits (ADR 0006, section
   --  5, as amended by #2482). A signal pauses the call: the library runs
   --  the handlers, and waits again for the same reply. A call that its
   --  server hasn't taken yet is withdrawn instead, and made again after
   --  the handlers, so the server sees it once. The Restored signal runs
   --  the Restored handler (Set_Restored_Handler), and gives the server
   --  its restore notice at its next receive. A call made by a handler
   --  isn't pausable. Nor is one in a process with threads, which needs
   --  it not: its calls are open calls, and it hears its signals while
   --  it waits (ADR 0043).

   type Signal_Dispatcher is access procedure
     (Invocation : in out Rose.Invocation.Invocation_Record);

   procedure Set_Signal_Dispatcher (Dispatcher : Signal_Dispatcher);
   --  Pausable_Call gives the signals that pause a call, with the bits
   --  in data word 0, to Dispatcher, which calls their handlers.
   --  Rose.Server sets it when its first signal handler is set.

   procedure Set_Restored_Handler (Handler : Restored_Handler);
   --  Call Handler when the Restored signal comes (ADR 0004; ADR 0006,
   --  section 7), before any
   --  thread that was waiting is made ready by an event after the
   --  restore. Whatever Handler does, the library sets its timer again,
   --  since the timer service loses its timers at every boot (#1378).

   --  For Ada's tasks (#363): the tasking run-time system's primitives
   --  (System.Task_Primitives.Operations) make each task a thread.

   procedure Set_Data (Data : System.Address);
   function Data return System.Address;
   --  An address that the running thread keeps for its user: the task's
   --  control block. Null until it is set.

   procedure Suspend;
   --  Wait until another thread calls Resume for this one. If one has
   --  done so since this thread last waited here, it returns at once.
   --  Switching may be held: it is released while the thread waits, and
   --  held again when it goes on, as a condition variable releases its
   --  mutex.

   function Suspend_Until (Deadline : Rose.Words.Word_64) return Boolean
     with Pre => Has_Time;
   --  As Suspend, but go on at Deadline if no Resume has come: True if
   --  one came, and False at the deadline.

   procedure Resume (Thread : Thread_Id);
   --  Make Thread go on, if it waits in Suspend or Suspend_Until; if it
   --  doesn't, its next Suspend returns at once.

   --  The tasking run-time system's units are preelaborated, and this
   --  package is not, so they call it through these names, which the
   --  linker finds in the run-time library (System.Task_Primitives.
   --  Operations). The package has no elaboration code, so they can be
   --  called before it is elaborated, or if no unit withs it.

   function RTS_Create
     (Code       : System.Address;
      Argument   : System.Address;
      Stack      : System.Address;
      Stack_Size : Integer;
      Priority   : Integer)
      return Integer
     with Export, Convention => C,
          External_Name => "__rose_threads_create";
   --  Create, with the address of a procedure that takes an address, and
   --  an Ada priority, which is mapped onto Thread_Priority. Returns the
   --  thread, or 0.

   function RTS_Current return Integer
     with Export, Convention => C,
          External_Name => "__rose_threads_current";

   function RTS_Has_Ended (Thread : Integer) return Integer
     with Export, Convention => C,
          External_Name => "__rose_threads_has_ended";

   procedure RTS_Set_Data (Data : System.Address)
     with Export, Convention => C,
          External_Name => "__rose_threads_set_data";

   function RTS_Data return System.Address
     with Export, Convention => C,
          External_Name => "__rose_threads_data";

   procedure RTS_Suspend
     with Export, Convention => C,
          External_Name => "__rose_threads_suspend";

   function RTS_Suspend_Until (Deadline : Rose.Words.Word_64) return Integer
     with Export, Convention => C,
          External_Name => "__rose_threads_suspend_until";
   --  1 if a Resume came, 0 at the deadline.

   procedure RTS_Resume (Thread : Integer)
     with Export, Convention => C,
          External_Name => "__rose_threads_resume";

   procedure RTS_Yield
     with Export, Convention => C,
          External_Name => "__rose_threads_yield";

   procedure RTS_Hold
     with Export, Convention => C,
          External_Name => "__rose_threads_hold";

   procedure RTS_Release
     with Export, Convention => C,
          External_Name => "__rose_threads_release";

   function RTS_Has_Time return Integer
     with Export, Convention => C,
          External_Name => "__rose_threads_has_time";

end Rose.Threads;
