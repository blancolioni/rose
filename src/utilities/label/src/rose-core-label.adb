with Rose.Capabilities;

with Label_Window;

procedure Rose.Core.Label
  (Create_Signal   : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Surface_Service : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class)
is
   use type Rose.Capabilities.Capability;
begin
   --  Petal gives a null surface when the console has no display server
   --  (#1330).

   if Surface_Service.Surface_Cap = Rose.Capabilities.Null_Capability then
      raise Program_Error with "the console has no display server";
   end if;

   Label_Window.Run
     (Create_Signal => Create_Signal.Cap_Cap,
      Surface       => Surface_Service.Surface_Cap);
end Rose.Core.Label;
