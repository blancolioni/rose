with Ada.Streams;

with Rose.Capabilities;

package Petal.Pipes is

   --  The pipes of petal's pipelines (ADR 0055, section 1; #2054). Each
   --  is a Releasable_Writer and a Releasable_Reader that petal's server
   --  task serves, joined by a buffer in petal's memory
   --  (Rose.Pipe_Buffers), so a pipe costs no process. They behave as the
   --  pipe command's: a read of an empty pipe waits for a write, a write
   --  that doesn't fit waits for a read, releasing the writer ends the
   --  stream, and releasing the reader closes the pipe, so that a write,
   --  waiting or later, fails.
   --
   --  The server task never waits for a pipe: a read or a write that
   --  can't go on is deferred, and runs again when the other side moves.
   --  Commands use a pipe through its caps. Petal's own tasks never do: a
   --  call to an endpoint of petal's own is never taken (Petal.Serving),
   --  so what petal does to a pipe is a call here, from any task, and the
   --  server task finishes it when Petal.Serving.Wake_Streams wakes it.
   --
   --  A pipe lasts as long as its line, or its background job.

   Max_Pipes : constant := 16;
   --  As many as petal has runners (Petal.Runners): a pipe is between two
   --  stages, and a stage before a pipe has a runner.

   type Pipe_Id is range 0 .. Max_Pipes;

   No_Pipe : constant Pipe_Id := 0;

   procedure Create
     (Pipe          : out Pipe_Id;
      Write         : out Rose.Capabilities.Capability;
      Write_Release : out Rose.Capabilities.Capability;
      Read          : out Rose.Capabilities.Capability;
      Read_Release  : out Rose.Capabilities.Capability);
   --  Create a pipe, and return the caps of its writer's Write and
   --  Release and its reader's Read and Release, which petal owns, to
   --  give on and to delete. The caps of the ends' interfaces are the
   --  server's, which it deletes when it stops serving them, so petal
   --  never has them. No_Pipe if Max_Pipes are in use.

   procedure Write
     (Pipe   : Pipe_Id;
      Bytes  : Ada.Streams.Stream_Element_Array;
      Closed : out Boolean)
     with Pre => Pipe /= No_Pipe;
   --  As a Write through the writer, from a task of petal's other than
   --  the server task, which waits until Bytes fit. Closed, and nothing
   --  is written, if the reader has gone or the input has ended.

   procedure End_Input
     (Pipe   : Pipe_Id;
      Closed : out Boolean)
     with Pre => Pipe /= No_Pipe;
   --  As releasing the writer: the stream ends once what is held is read,
   --  and the writer's caps stop working. Closed if the reader had gone
   --  already, or the input had ended, as a release that fails says.

   procedure Close_Reader (Pipe : Pipe_Id)
     with Pre => Pipe /= No_Pipe;
   --  As releasing the reader, without a call: drop what is held, and
   --  fail the writes, waiting and later. Petal's caps of the reader stay
   --  petal's, to delete.

   procedure Discard (Pipe : Pipe_Id)
     with Pre => Pipe /= No_Pipe;
   --  The pipe's line or job has ended: stop serving both ends, so that
   --  a call that still comes fails, and free the pipe.

end Petal.Pipes;
