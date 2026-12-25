with Rose.Capabilities;

package Pipe_Server is

   --  The server of Rose.Core.Pipe (ADR 0055): one writer and one reader,
   --  joined by a buffer of the bytes written and not yet read.

   --  The pipe holds up to Rose.Pipe_Buffers.Capacity bytes. A write
   --  that doesn't fit waits, unless the pipe is empty: then it is taken
   --  whole, however long, so that a write longer than that doesn't wait
   --  for ever.

   procedure Create_Server
     (Input  : out Rose.Capabilities.Capability;
      Output : out Rose.Capabilities.Capability);
   --  Attach the writer and the reader, and return their Releasable_Writer
   --  and Releasable_Reader caps.

   procedure Start_Server;
   --  Serve, and never return.

end Pipe_Server;
