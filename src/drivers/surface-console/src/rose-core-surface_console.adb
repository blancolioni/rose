with Surface_Console_Server;

procedure Rose.Core.Surface_Console
  (Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor
       .Bank_Constructor_Object'Class;
   Console         : out Rose.Capabilities.Capability;
   Control         : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Session_Console and Replaceable
   --  caps, and then the generated main runs
   --  Surface_Console_Server.Start_Server, which never returns.

   Surface_Console_Server.Create_Server
     (Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Console         => Console,
      Control         => Control);
end Rose.Core.Surface_Console;
