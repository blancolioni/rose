with Random_Holder;

procedure Rose.Core.Hold_Random
  (Create_Signal  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Random_Service : in out
     Rose.Interfaces.Entropy.Random.Random_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the driver has been asked to say when it is seeded, and then it
   --  runs Random_Holder.Start_Server, which never returns.

   Random_Holder.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Random        => Random_Service.Random_Cap);
end Rose.Core.Hold_Random;
