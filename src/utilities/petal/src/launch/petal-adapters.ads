with Interfaces;

with Rose.Capabilities;
with Rose.Moments;

with Petal.Pipes;

package Petal.Adapters is

   --  Petal's text adapters (ADR 0013, section 5; ADR 0049; #1217,
   --  #1969). A command that writes records where text is wanted writes
   --  them to an adapter of petal's own, a Releasable_Writer that petal's
   --  server task serves, and the adapter renders them
   --  (Rose.Lists.Renderers): as a table at the console, or as canonical
   --  lines into a pipe whose next stage reads text.
   --
   --  The server task only queues what is written, and a task of the
   --  adapter's own renders it and writes the text out. So the server
   --  task never waits for a full pipe: a stage after the pipe that
   --  called petal meanwhile, or wrote to another adapter, would wait
   --  for it in turn. A write that finds the queue full is deferred until
   --  the adapter's task has taken what is queued.
   --
   --  Each adapter's task is created the first time the adapter is
   --  started, and lives as long as petal, as a runner's does.

   Max_Adapters : constant := 4;
   --  A pipeline's adapters, and the console's. Each adapter's task is a
   --  thread, as each runner's is (Petal.Runners).

   type Adapter_Id is range 0 .. Max_Adapters;

   No_Adapter : constant Adapter_Id := 0;

   No_Now : constant Interfaces.Integer_64 := Interfaces.Integer_64'First;
   --  As Rose.Lists.Display.No_Now: a table's times are shown with their
   --  dates.

   function Start
     (Canonical : Boolean;
      Columns   : String;
      Defaults  : String;
      Now       : Interfaces.Integer_64;
      Output    : Rose.Capabilities.Capability;
      Release   : Rose.Capabilities.Capability;
      Owns_Caps : Boolean;
      Offset    : Rose.Moments.Offset_Function := null;
      Zone      : String := "";
      Pipe      : Petal.Pipes.Pipe_Id := Petal.Pipes.No_Pipe)
      return Adapter_Id;
   --  Start an adapter that renders the list written to it, canonically
   --  if Canonical, or else as a table with Columns, Defaults, Now,
   --  Offset and Zone (as Rose.Lists.Renderers.Start takes them), and
   --  writes the text to
   --  Output, a stream's Write cap. Release is the stream's Release cap,
   --  which Finish invokes after the last of the text, or the null cap.
   --  If Owns_Caps, the adapter deletes Output and Release when it ends.
   --  If Pipe is one of petal's own pipes, Output and Release are its
   --  writer's, and the adapter writes and ends the input with calls to
   --  Petal.Pipes, since a call to petal's own endpoints is never taken.
   --  No_Adapter if Max_Adapters are running.

   function Write_Cap
     (Adapter : Adapter_Id)
      return Rose.Capabilities.Capability
     with Pre => Adapter /= No_Adapter;
   --  The cap that the command writes the list with: a Writer's Write.
   --  Petal keeps it, and it goes when the adapter ends.

   procedure Finish
     (Adapter : Adapter_Id;
      Closed  : out Boolean)
     with Pre => Adapter /= No_Adapter;
   --  The list has ended, or is abandoned: wait until the adapter has
   --  written the rest of its text, and released its output, and end it.
   --  Closed if the output was gone already: a write or the release
   --  failed, as when the stage after a pipe has ended.

end Petal.Adapters;
