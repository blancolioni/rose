with Rose.System_Calls;

with Login_Loop;
with Login_Page;

procedure Rose.Core.Login
  (Console         : in out
     Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
   Create_Signal   : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service   : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Html_Library    : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Package_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Auth            : in out Rose.Interfaces.Users.Auth.Auth_Object'Class;
   User_Name       : String := "";
   Sign_In         : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   User            : out Rose.Capabilities.Capability)
is

   --  The run-time system reaches the two directories itself, as
   --  //library/ui-html, where Rose.UI finds its default stylesheet
   --  (ADR 0062), and //state, where login finds its page (ADR 0060).
   --  The command declares them so that its launcher gives them.

   pragma Unreferenced (Html_Library, Package_Library);

   use type Rose.Capabilities.Capability;
begin
   --  The launch call completes when someone logs in, with their User
   --  interface (#526). The timer that login waits on signals it
   --  (#1073).

   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);

   --  With the console's sign-in surface, login asks there (ADR 0067);
   --  without it, a null cap, at the console's terminal.

   if Sign_In.Surface_Cap /= Rose.Capabilities.Null_Capability then
      Login_Page.Set_Caps
        (Timer => Timer_Service.Timer_Cap,
         Auth  => Auth.Auth_Cap);
      User := Login_Page.Run (Sign_In, User_Name);
   else
      Login_Loop.Set_Caps
        (Console => Console.Terminal_Cap,
         Timer   => Timer_Service.Timer_Cap,
         Auth    => Auth.Auth_Cap);
      User := Login_Loop.Run (User_Name);
   end if;
end Rose.Core.Login;
