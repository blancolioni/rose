with Caps_Holder;

procedure Rose.Core.Hold_Caps is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the caps are made, and then it runs Caps_Holder.Start_Server,
   --  which never returns.

   Caps_Holder.Create_Server;
end Rose.Core.Hold_Caps;
