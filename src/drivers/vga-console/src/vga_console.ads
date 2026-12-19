with Rose.Capabilities;

package VGA_Console with Pure is

   --  The persistent console on the VGA text page (ADR 0005). It is the
   --  command Rose.Core.VGA_Console (#1094), and its install caps come
   --  after a command's own two, the Process interface and the command's
   --  endpoint, in the order of vga-console.driver. An update keeps them
   --  for the new version, so a new version uses the same slots.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Screen_Page_Cap     : constant Rose.Capabilities.Capability := 4;
   Cursor_Out_Cap      : constant Rose.Capabilities.Capability := 5;
   Cursor_In_Cap       : constant Rose.Capabilities.Capability := 6;
   Serial_Data_Cap     : constant Rose.Capabilities.Capability := 7;
   Serial_Status_Cap   : constant Rose.Capabilities.Capability := 8;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 9;
   --  COM2 and the kernel's command line, for a copy of what the console
   --  writes when the command line has serial-console (#904).
   Event_Source_Cap    : constant Rose.Capabilities.Capability := 10;
   --  The keyboard's events, input's Event_Source, which the installer
   --  gives the console after the caps of vga-console.driver (#454,
   --  #1777).

end VGA_Console;
