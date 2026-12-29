with Rose.Capabilities;

package Serial_Input.Server is

   procedure Create_Server (Sources : Rose.Capabilities.Capability);
   --  Open the console and input's Input_Sources, which is Sources,
   --  attach the interrupt handler and the Restorable object, register
   --  COM2's interrupt, and start reading if the kernel's command line
   --  has serial-input.

   procedure Start_Server;
   --  Serve, and never return.

end Serial_Input.Server;
