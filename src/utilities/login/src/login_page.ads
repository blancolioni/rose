with Rose.Capabilities;
with Rose.Interfaces.Screens.Surface;

package Login_Page is

   --  Signing in on the display (ADR 0067, section 4, #1702): the page
   --  //state/login.html, on the sign-in surface that the console holds
   --  and that trellis shows, centred and alone, over the background.

   Page_Path : constant String := "//state/login.html";

   procedure Set_Caps
     (Timer : Rose.Capabilities.Capability;
      Auth  : Rose.Capabilities.Capability);
   --  The interfaces of the timer (Timer) and auth (Auth).

   function Run
     (Surface   : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class;
      User_Name : String)
      return Rose.Capabilities.Capability;
   --  Show the page on Surface, and ask for a user name and password
   --  until they are right; then empty both fields, draw the page again,
   --  and return the user's User interface. For a wrong one, wait and
   --  say so on the page, and ask again. If User_Name isn't empty, it is
   --  the lock prompt (ADR 0018): the name field shows User_Name and
   --  can't be changed, and only User_Name's password is asked for. The
   --  surface is the console's, and stays when Run returns.

end Login_Page;
