with Rose.Capabilities;

package Surface_Console.Display is

   --  The console's move onto the display server and back (ADR 0022,
   --  #655). Ctrl+Alt+D launches the display server, trellis, on the
   --  screen's surface, in a bank below the console's own, and moves the
   --  console onto a surface of trellis's. Ctrl+Alt+D again moves the
   --  console back onto the screen, and ends trellis by destroying its
   --  bank, unless other surfaces of trellis are open. Nothing is stored:
   --  trellis is in the console's bank tree, so a checkpoint holds it,
   --  and a restore brings it back, with the console on its surface.

   procedure Set_Server
     (Server          : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability);
   --  The display server's Launch cap, and the cap set server's
   --  Constructor, which the display server is given. The installer gives
   --  them once the install has finished. Until then, Toggle says that
   --  there is no display server.

   procedure Toggle;
   --  Ctrl+Alt+D: move onto the display server if the console is on the
   --  screen, and back if it isn't. The console says why if it can't.

   function On_Display return Boolean;
   --  The console is on a surface of the display server.

end Surface_Console.Display;
