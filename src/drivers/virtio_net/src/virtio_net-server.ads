with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Virtio_Net.Server is

   --  The server of Rose.Core.Virtio_Net. A new version of the program
   --  can take over from a running one (ADR 0032, #1094), with the card
   --  as the old version left it.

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
      Source_Service  : Rose.Capabilities.Capability;
      Device          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  A fresh driver finds the card, starts it, and publishes
   --  Network_Device. Without a card, or if it won't start,
   --  Network_Device is published all the same, with a MAC address of 0
   --  and no frames, so that the installer can give it to net (#296)
   --  when no card's process has a card. The installer gives net the
   --  first Network_Device with an address instead (#1760).
   --  One that took over attaches its objects with the identifiers that
   --  clients' caps name, maps the DMA pages, and carries on with the
   --  card where the old version left it: it doesn't reset the card, or
   --  register its interrupt again. Return the Network_Device cap, and
   --  the Replaceable cap, Control. Cap_Set_Service is the cap set
   --  server's Constructor, for the handover.

   procedure Start_Server;
   --  Serve, and never return.

end Virtio_Net.Server;
