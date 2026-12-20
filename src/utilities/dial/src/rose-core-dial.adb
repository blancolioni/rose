with Rose.Capabilities;

with Dial_Face;

procedure Rose.Core.Dial
  (Create_Signal   : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service   : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Surface_Service : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class)
is
   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Rose.Clock and
   --  Ada.Calendar (#1455).

   use type Rose.Capabilities.Capability;
begin
   --  Petal gives a null surface when the console has no display server
   --  (#1330).

   if Surface_Service.Surface_Cap = Rose.Capabilities.Null_Capability then
      raise Program_Error with "the console has no display server";
   end if;

   Dial_Face.Run
     (Create_Signal => Create_Signal.Cap_Cap,
      Timer         => Timer_Service.Timer_Cap,
      Surface       => Surface_Service.Surface_Cap);
end Rose.Core.Dial;
