with Rose.Objects;
with Rose.Server;

package Petal.Serving is

   --  Petal's server loop (#1969). A task serves Context, for petal's
   --  interpreters and its jobs' ends, while petal's main task runs the
   --  lines: so petal answers its calls while a line runs, and a line can
   --  wait without stopping them.
   --
   --  The tasks share petal's state, and only one of them uses it at a
   --  time. The main task does while it is working, as it is unless it
   --  waits for a line (Release and Wait): a handler that would use the
   --  state then defers its call (Defer_If_Working), and Release runs the
   --  deferred calls again. A switch between the tasks happens only when
   --  one of them blocks (Rose.Threads), so the server task never runs
   --  inside a step of the main task's.

   Context : aliased Rose.Server.Server_Context;

   procedure Start;
   --  Start the task that serves Context, unless it runs already.

   procedure Wake_On (Endpoint : Rose.Objects.Endpoint_Id);
   --  Release and Unblock run the calls deferred on Endpoint again.

   procedure Notify;
   --  Tell the main task that something has come for it, such as a line
   --  or a job's end.

   procedure Wait;
   --  Wait until Notify has been called since the last Wait returned.

   function Working return Boolean;
   --  The main task is using petal's state.

   function Defer_If_Working return Boolean;
   --  If Working, defer the call that is being handled, until Release,
   --  and return True. Only a handler calls this.

   procedure Defer;
   --  Defer the call that is being handled, until Release. Only a handler
   --  calls this.

   procedure Release;
   --  The main task stops using petal's state: if calls were deferred,
   --  have the server task run them again, the ones deferred on the
   --  endpoints given to Wake_On, when it next receives. The main task
   --  is to wait (Wait) before it uses the state again, or Hold first, so
   --  that the calls defer once more.

   type Wake_Hook is access procedure;

   procedure Set_After_Wake (Hook : Wake_Hook);
   --  The server task calls Hook after it has run the deferred calls
   --  again.

   procedure Hold;
   --  The main task uses petal's state again.

   procedure Unblock (Endpoint : Rose.Objects.Endpoint_Id);
   --  Run again the calls deferred on Endpoint: at once, in the server
   --  task, or else as Release does.

   procedure Add_Stream_Hook (Hook : Wake_Hook);
   --  The server task calls Hook after Wake_Streams, whether or not the
   --  main task is working: petal's text adapters and pipes use none of
   --  petal's state, and a read or a write that waits for one can't wait
   --  for the line to end (Petal.Adapters, Petal.Pipes). Each package
   --  adds one hook, and each Wake_Streams calls them all.

   procedure Wake_Streams;
   --  From any task: have the server task call the stream hooks, at once
   --  if this is the server task, or else when it next receives.

end Petal.Serving;
