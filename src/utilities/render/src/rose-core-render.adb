with Render_Server;

procedure Rose.Core.Render
  (Canonical : Boolean := False;
   Input     : out Rose.Capabilities.Capability)
is
begin
   --  The generated main has given Standard_Output to Ada.Text_IO. The
   --  launch call completes, and then it runs Render_Server.Start_Server,
   --  which never returns.

   Render_Server.Create_Server (Canonical, Input);
end Rose.Core.Render;
