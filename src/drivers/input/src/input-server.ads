with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Input.Server is

   --  The server of Rose.Core.Input. A new version of the program can
   --  take over from a running one (ADR 0032, #1094), with its listeners,
   --  the listener that ps2 sends to, and its other sources (#1779).

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  Input's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Source_Service  : Rose.Capabilities.Capability;
      Controller      : out Rose.Capabilities.Capability;
      Sources         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Take the install caps, and attach input's objects. A fresh input
   --  publishes its Input_Controller, and listens to the source's
   --  keyboard and mouse. One that took over attaches its objects with
   --  the identifiers that clients' caps name: ps2's caps name its
   --  listener, so it doesn't listen to ps2 again, and usb-hid's name
   --  its sources' listeners. Return the Input_Controller cap, the
   --  Input_Sources cap, Sources, and the Replaceable cap, Control.
   --  Cap_Set_Service is the cap set server's Constructor, for the
   --  handover.

   procedure Start_Server;
   --  Serve, and never return.

end Input.Server;
