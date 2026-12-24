package Tests.Task_Calls is

   function Task_Call_Test return Boolean;
   --  An Ada task that calls a command straight after it starts running,
   --  before it has blocked (#2121). First the task is given its work
   --  before it is created, so that it calls echo as soon as it has been
   --  activated; then, three times, it waits on a protected entry, and
   --  the main task opens it. Each time echo has just been launched, so
   --  it may not be receiving yet, and each call sends a dozen caps, as
   --  petal's do. The main task yields until the task says that it is
   --  calling, as petal does for its runners (#1969), and then waits for
   --  the call to end. Next, the task calls cat, which waits for its
   --  input from a pipe, while the main task calls echo itself, and then
   --  releases the pipe's writer, which ends cat. Last, three tasks call
   --  cat at once, each on a pipe of its own, two of them created with
   --  their work waiting, while the main task calls echo. Then runners
   --  make their calls as petal's do, built by hand with a dozen caps,
   --  while the main task waits in an entry until each is sending
   --  (#2166). Everything is in a bank of the test's own, which it
   --  destroys at the end.
   --  Throughout, another task waits in Rose.Server.Receive_Message, as
   --  petal's server task does.

end Tests.Task_Calls;
