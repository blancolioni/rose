with Render_Server;

procedure Rose.Core.Render
  (Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Canonical     : Boolean := False;
   Columns       : String := "";
   Default_Columns : String := "";
   Input         : out Rose.Capabilities.Capability)
is
begin
   --  The generated main has given Standard_Output to Ada.Text_IO. The
   --  launch call completes, and then it runs Render_Server.Start_Server,
   --  which never returns.

   Render_Server.Create_Server
     (Canonical, Columns, Default_Columns, Clock_Service.Clock_Cap,
      Input);
end Rose.Core.Render;
