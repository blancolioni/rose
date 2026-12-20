with Render_Server;

procedure Rose.Core.Render
  (Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Canonical     : Boolean := False;
   Columns       : String := "";
   Default_Columns : String := "";
   Input         : out Rose.Capabilities.Capability)
is
   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Rose.Clock and
   --  Ada.Calendar (#1455).

begin
   --  The generated main has given Standard_Output to Ada.Text_IO. The
   --  launch call completes, and then it runs Render_Server.Start_Server,
   --  which never returns.

   Render_Server.Create_Server
     (Canonical, Columns, Default_Columns, Input);
end Rose.Core.Render;
