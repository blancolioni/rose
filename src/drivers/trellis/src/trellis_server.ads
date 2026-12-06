with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Trellis_Server is

   --  The display server, trellis (ADR 0022, #583). A new version of it
   --  can take over from a running one (ADR 0032): the windows, their
   --  buffers and the caps that clients hold go on as they were.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  Write trellis's state, for a new version to take over.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  Read the state of the version that this one takes over from. A
   --  saved state is refused: its buffers can't be restored.

   procedure Create_Server
     (Root            : Rose.Capabilities.Capability;
      Is_Screen       : Boolean;
      Settings        : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Lock            : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Take Root, a Surface or a Screen, as the surface to draw on: map
   --  its buffer, and, unless this version took over from another, draw
   --  the background on it and ask it for a signal when it has events.
   --  Is_Screen is True if Root
   --  is the screen itself, and trellis is to draw the pointer's cursor
   --  on it (#589); a version that takes over has that from the state.
   --  Settings is a Common.Tree of how the display looks (ADR 0051): the
   --  background's colour, image and placement. It may be null.
   --  Served is the Display, Lock its Display_Lock (#507), and Control
   --  its Replaceable interface.
   --  Cap_Set_Service is the cap set server's Constructor, for
   --  Rose.Replacement.

   procedure Start_Server;

end Trellis_Server;
