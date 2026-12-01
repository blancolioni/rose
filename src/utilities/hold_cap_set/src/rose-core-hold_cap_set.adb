with Cap_Set_Holder;

procedure Rose.Core.Hold_Cap_Set
  (Find_Command    : in out Rose.Interfaces.Commands.Lookup
    .Lookup_Object'Class;
   Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes once
   --  the set is made, and then it runs Cap_Set_Holder.Start_Server,
   --  which never returns.

   Cap_Set_Holder.Create_Server
     (Commands        => Find_Command.Lookup_Cap,
      Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap);
end Rose.Core.Hold_Cap_Set;
