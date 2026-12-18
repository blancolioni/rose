with Screen_Server;

procedure Rose.Core.Screen
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Surface         : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Screen and Replaceable caps,
   --  and then the generated main runs Screen_Server.Start_Server, which
   --  never returns.

   Screen_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Surface         => Surface,
      Control         => Control);
end Rose.Core.Screen;
