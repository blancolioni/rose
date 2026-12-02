with Pipe_Server;

procedure Rose.Core.Pipe
  (Input  : out Rose.Capabilities.Capability;
   Output : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the two caps, and then the generated
   --  main runs Pipe_Server.Start_Server, which never returns.

   Pipe_Server.Create_Server (Input, Output);
end Rose.Core.Pipe;
