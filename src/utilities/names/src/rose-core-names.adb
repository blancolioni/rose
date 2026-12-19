with Names_Server;

procedure Rose.Core.Names
  (Admin : out Rose.Capabilities.Capability;
   Names : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the two caps, and then the generated
   --  main runs Names_Server.Start_Server, which never returns.

   Names_Server.Create_Server (Admin, Names);
end Rose.Core.Names;
