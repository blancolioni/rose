with Rose.Capabilities;

package PS2 is

   pragma Pure (PS2);

   --  The driver of the PS/2 controller (#588): the keyboard on its first
   --  port, and the mouse on its second. One process has to drive both,
   --  because both send their bytes through the same data port.
   --
   --  It is the command Rose.Core.PS2 (#1094), and its install caps come
   --  after a command's own two, the Process interface and the command's
   --  endpoint, in the order of ps2.driver. An update keeps them for the
   --  new version, so a new version uses the same slots.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Register_IRQ_Cap    : constant Rose.Capabilities.Capability := 4;
   --  The keyboard's interrupt, IRQ 1.
   Data_Cap            : constant Rose.Capabilities.Capability := 5;
   --  Writes the data port, 60.
   Command_Cap         : constant Rose.Capabilities.Capability := 6;
   --  Writes the command port, 64. The keyboard driver had these two the
   --  other way round, and never used them.
   Read_Key_Cap        : constant Rose.Capabilities.Capability := 7;
   --  Reads the data port.
   Read_Status_Cap     : constant Rose.Capabilities.Capability := 8;
   --  Reads the status port, 64.
   Register_Mouse_Cap  : constant Rose.Capabilities.Capability := 9;
   --  The mouse's interrupt, IRQ 12.

end PS2;
