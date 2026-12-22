with Open_Call_Holder;

procedure Rose.Core.Hold_Open_Calls
  (Kept : in out Rose.Interfaces.Open_Hold.Open_Hold_Object'Class;
   Lost : in out Rose.Interfaces.Open_Hold.Open_Hold_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  both calls are open, and then it runs Open_Call_Holder
   --  .Start_Server, which never returns.

   Open_Call_Holder.Create_Server
     (Kept => Kept.Open_Hold_Cap,
      Lost => Lost.Open_Hold_Cap);
end Rose.Core.Hold_Open_Calls;
