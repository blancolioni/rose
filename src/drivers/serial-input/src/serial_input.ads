with Rose.Capabilities;

package Serial_Input is

   --  serial-input takes keys from the second serial port, COM2, on a
   --  boot whose kernel command line has serial-input (#2378), and sends
   --  them to input through a source of its own (ADR 0070, section 7),
   --  for the boot tests.

   pragma Pure (Serial_Input);

   --  The caps of serial-input.driver, after the command's own two (1 is
   --  its Process, 2 its endpoint), then the console, which the installer
   --  gives after them (requires_console).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Register_IRQ_Cap    : constant Rose.Capabilities.Capability := 4;
   --  COM2's interrupt, IRQ 3
   Read_Ports_Cap      : constant Rose.Capabilities.Capability := 5;
   --  Reads 2F8 to 2FA: the received byte, IER and IIR
   Write_Ports_Cap     : constant Rose.Capabilities.Capability := 6;
   --  Writes 2F9 to 2FC: IER, FCR, LCR and MCR
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 7;
   Console_Writer_Cap  : constant Rose.Capabilities.Capability := 8;

end Serial_Input;
