with Rose.Capabilities;

package Surface_Console with Pure is

   --  The persistent console on a surface (ADR 0005, ADR 0022, #653):
   --  the screen's surface when the boot loader gives a framebuffer, in
   --  place of vga-console on the VGA text page.
   --
   --  It is the command Rose.Core.Surface_Console (#1094), and its install
   --  caps come after a command's own two, the Process interface and the
   --  command's endpoint, in the order of surface-console.driver. An
   --  update keeps them for the new version, so a new version uses the
   --  same slots.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Serial_Data_Cap     : constant Rose.Capabilities.Capability := 5;
   Serial_Status_Cap   : constant Rose.Capabilities.Capability := 6;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 7;
   --  COM2 and the kernel's command line, for a copy of what the console
   --  writes when the command line has serial-console (#904): the
   --  install media's test install with the framebuffer has it, for
   --  scripts/test-screen, which adds it to the disk's entry too (#1830).
   Rescind_Cap         : constant Rose.Capabilities.Capability := 8;
   --  To rescind a session's Window_Opener when the session ends (#1270).
   Handle_Signal_Cap   : constant Rose.Capabilities.Capability := 9;
   --  Given to window-terminal and the sessions, which give it to the
   --  commands that ignore Interrupt (#1663).
   Surface_Cap         : constant Rose.Capabilities.Capability := 10;
   --  The screen driver's surface, which the installer gives after the
   --  caps of surface-console.driver.

end Surface_Console;
