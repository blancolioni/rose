with Rose.Capabilities;

with Rose.Interfaces.Objects;

procedure Rose.Core.Terminal
  (Window_Service : in out
     Rose.Interfaces.Screens.Window_Opener.Window_Opener_Object'Class)
is
   use type Rose.Capabilities.Capability;
begin
   --  Petal gives a null cap for the Window_Service role when the console
   --  has no display server (#1270).

   if Window_Service.Window_Opener_Cap = Rose.Capabilities.Null_Capability
   then
      raise Program_Error with "the console has no display server";
   end if;

   --  The console traces why it opened no window, but its reason doesn't
   --  come back with the failure.

   Window_Service.Open_Window;

exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      raise Program_Error with
        "no window opened: the console isn't on the display server, "
        & "or the session has too many windows";
end Rose.Core.Terminal;
