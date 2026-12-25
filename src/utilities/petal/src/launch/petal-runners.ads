with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Launch_Manifests;
with Rose.Objects;
with Rose.Words;

with Petal.Adapters;
with Petal.Pipes;

package Petal.Runners is

   --  The runners of a pipeline's stages and of background jobs (ADR
   --  0055, section 2; ADR 0002, section 8; #1969). A runner is a task in
   --  petal that makes a command's launch call, as an open call (ADR 0043,
   --  section 3), and waits for its reply, so that petal goes on: to the
   --  next stage, or back to the prompt. When the command ends, the
   --  runner releases the writers that it was given, in order, which ends
   --  the next stage's input. Petal then waits for the result (Wait), or,
   --  for a job or a stage of a background pipeline, the runner reports
   --  it (Set_Report_Handler).
   --
   --  Each runner keeps an open call for as long as its command runs, and
   --  a process has Rose.Limits.Max_Open_Calls of them, and a few dozen
   --  threads (Rose.Threads.Max_Threads). Max_Runners leaves room for the
   --  calls of petal's own tasks.

   Max_Runners : constant := 16;

   type Runner_Id is range 0 .. Max_Runners;

   No_Runner : constant Runner_Id := 0;

   type Word_Array is array (Natural range <>) of Rose.Words.Word;

   type Release_Caps is
      record
         Write   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
         Release : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
         Adapter : Petal.Adapters.Adapter_Id := Petal.Adapters.No_Adapter;
         Pipe    : Petal.Pipes.Pipe_Id := Petal.Pipes.No_Pipe;
      end record;
   --  The caps of a stream's writer (Streams.Releasable_Writer), which
   --  the runner releases and then deletes; or a text adapter of petal's
   --  own, which the runner finishes (Petal.Adapters.Finish): it writes
   --  the rest of its text, and releases the writer that it was given.
   --  If Pipe is one of petal's own pipes, Write and Release are its
   --  writer's, and the runner ends its input with Petal.Pipes.End_Input,
   --  since a call to petal's own endpoints is never taken.

   type Release_Array is array (Positive range <>) of Release_Caps;

   Max_Releases : constant := 3;

   type Report_Handler is access procedure
     (Identifier : Rose.Objects.Capability_Identifier;
      Status     : Rose.Words.Word;
      Message    : String;
      Failed     : Boolean;
      Closed     : Boolean);
   --  Called by a runner that was started with an identifier, when its
   --  command has ended: with the command's first word, its failure
   --  message, whether the launch call itself failed, and whether the
   --  last writer was already gone, as for Wait. It runs in the runner's
   --  task.

   procedure Set_Report_Handler (Handler : not null Report_Handler);

   function Available return Boolean;
   --  A runner can be started.

   function Start
     (Endpoint   : Rose.Capabilities.Capability;
      Words      : Word_Array;
      Caps       : Rose.Capabilities.Capability_Array;
      Buffer     : System.Storage_Elements.Storage_Array;
      Releases   : Release_Array;
      Identifier : Rose.Objects.Capability_Identifier := 0)
      return Runner_Id
     with Pre => Available
                 and then Words'Length <= Rose.Invocation.Max_Parameter_Words
                 and then Caps'Length <= Rose.Launch_Manifests.Max_Caps
                 and then Releases'Length <= Max_Releases
                 and then Buffer'Length <= 4096;
   --  Start a runner that calls the command endpoint Endpoint with Words,
   --  Caps and a copy of Buffer, lent writable, as petal would make the
   --  launch call itself (Rose.Command_Line.Launch). The runner has
   --  Endpoint and the caps of Releases, which it deletes when it is done
   --  with them. Caps stay the caller's: Start returns once the call has
   --  been made, and the kernel has copied them. With an Identifier, the
   --  runner reports the end, and nobody waits for it.

   procedure Wait
     (Runner : Runner_Id;
      Reply  : out Rose.Invocation.Invocation_Record;
      Buffer : out System.Storage_Elements.Storage_Array;
      Closed : out Boolean)
     with Pre => Runner /= No_Runner;
   --  Wait until the command of Runner, which was started without an
   --  identifier, has ended, and its writers have been released. Reply
   --  is the command's reply, as a launch call made by petal would get
   --  it: its first word, and the length of its failure message, which
   --  is copied into Buffer; or the error of the call. Closed is True if
   --  the last writer was already gone: the stage after it had ended.
   --  The runner can then be started again.

   procedure Abandon (Runner : Runner_Id)
     with Pre => Runner /= No_Runner;
   --  Nobody will Wait for Runner, which was started without an
   --  identifier: it can be started again once its command has ended.

end Petal.Runners;
