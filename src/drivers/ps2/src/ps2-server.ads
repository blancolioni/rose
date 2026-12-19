with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package PS2.Server is

   --  The server of Rose.Core.PS2: the keyboard and the mouse of the
   --  PS/2 controller. A new version of the program can take over from a
   --  running one (ADR 0032, #1094), with the keyboard's modifiers, the
   --  mouse as it was set up, and the listeners.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The driver's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Controller      : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Take the install caps, and attach the driver's objects. A fresh
   --  driver sets up the mouse, if there is one, and registers both
   --  interrupts. One that took over leaves the controller as it is, and
   --  attaches the Input_Controller with the identifier that clients'
   --  caps name: the kernel sends it the interrupts that the old version
   --  registered. Return the Input_Controller cap, and the Replaceable
   --  cap, Control. Cap_Set_Service is the cap set server's Constructor,
   --  for the handover.

   procedure Start_Server;
   --  Serve, and never return.

end PS2.Server;
