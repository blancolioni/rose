with Open_Hold_Server;

procedure Rose.Core.Hold_Open_Server
  (Held : out Rose.Capabilities.Capability)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities.
   --  The launch call completes with Held, and then it runs
   --  Open_Hold_Server.Start_Server, which never returns.

   Open_Hold_Server.Create_Server (Held);
end Rose.Core.Hold_Open_Server;
