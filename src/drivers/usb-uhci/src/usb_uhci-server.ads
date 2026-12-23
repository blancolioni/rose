with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package USB_UHCI.Server is

   --  The server of Rose.Core.USB_UHCI. It takes the controllers'
   --  interrupts, polls their root ports on the timer, serves a
   --  USB_Device for each interface of each device it sets up, and its
   --  USB_Controller, which usb takes them from (#1778, #2012), and is
   --  Restorable and Replaceable.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The process's state, for a new version: the identifiers of its
   --  objects, which controllers it has, and which of them have their
   --  interrupts registered, with the caps that acknowledge them, and
   --  the keys of its interfaces, which the new version reports gone.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  A fresh process finds the controllers, registers for their
   --  interrupts, and starts them. One that took over attaches its
   --  objects with the old version's identifiers, which the kernel sends
   --  the interrupts to, and starts the controllers again, as a restore
   --  does. Either way, the first poll of the root ports, which sets up
   --  the devices, comes from the timer, after the launch call has
   --  returned. Return the Replaceable cap, Control. Cap_Set_Service is
   --  the cap set server's Constructor, for the handover.

   procedure Start_Server;
   --  Serve, and never return.

end USB_UHCI.Server;
