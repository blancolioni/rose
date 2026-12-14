with Rose.Capabilities;
with Rose.Paths;
with Rose.System_Calls;

with Rose.Interfaces.Caps.Bank_Constructor;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Screens.Screen;

with Leander.Resources;

with Trellis_Server;

procedure Rose.Core.Trellis
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Leander_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Root          : in out Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   Settings      : in out Rose.Interfaces.Common.Tree.Tree_Object'Class;
   Served        : out Rose.Capabilities.Capability;
   Lock          : out Rose.Capabilities.Capability;
   Control       : out Rose.Capabilities.Capability)
is
   use type Rose.Capabilities.Capability;

   Is_Screen : constant Boolean :=
                 Root in Rose.Interfaces.Screens.Screen.Screen_Object'Class;

   --  A Screen's operations are a Surface's, in the same order, so its
   --  cap is used as a Surface's. A Screen client can't give its Surface
   --  cap: that would ask the server for an ancestor interface.

   Root_Cap : constant Rose.Capabilities.Capability :=
                (if Is_Screen
                 then Rose.Interfaces.Screens.Screen.Screen_Object'Class
                        (Root).Screen_Cap
                 else Root.Surface_Cap);
begin

   --  Leander's library, which the scripts import from
   --  //library/language-leander (ADR 0065). The main names the role's
   --  cap there, but from the launch's arguments, which are null when a
   --  new version takes over (ADR 0032): Leander_Library is the old
   --  version's cap then, so it is named again here.

   Rose.Paths.Use_Library
     ("Language.Leander", Leander_Library.Directory_Cap);
   Leander.Resources.Set_Resource_Path ("//library/language-leander/");

   --  The root signals trellis when it has events. Without a cap to make
   --  the signal cap with, trellis would never hear of them, so it
   --  refuses to start.

   if Create_Signal.Cap_Cap = Rose.Capabilities.Null_Capability then
      raise Rose.Interfaces.Objects.Invocation_Error
        with "trellis: no Create_Signal cap";
   end if;

   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);
   Trellis_Server.Create_Server
     (Root            => Root_Cap,
      Is_Screen       => Is_Screen,
      Settings        => Settings.Tree_Cap,
      Cap_Set_Service => Cap_Set_Service.Bank_Constructor_Cap,
      Served          => Served,
      Lock            => Lock,
      Control         => Control);
end Rose.Core.Trellis;
