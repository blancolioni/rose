with Rose.Capabilities;

package Screen with Pure is

   --  The screen driver (ADR 0022, #582). It holds the boot loader's
   --  linear framebuffer, and gives the whole screen out as one surface,
   --  whose buffer is ordinary memory that it shares with the surface's
   --  holder (ADR 0025).

   --  It is a command (#1094), so its install caps come after its
   --  Process interface and its command endpoint, the standard caps
   --  (Rose.Capabilities.Standard). An update keeps them for the new
   --  version, so a new version uses the same slots.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Framebuffer_Cap     : constant Rose.Capabilities.Capability := 4;
   --  Maps the framebuffer in the device window, at the address sent.
   Geometry_Cap        : constant Rose.Capabilities.Capability := 5;
   --  Reads the boot loader's framebuffer tag (multiboot2 tag 8).
   Bank_Cap            : constant Rose.Capabilities.Capability := 6;
   --  The bank that the surface's buffer is reserved from.
   Input_Cap           : constant Rose.Capabilities.Capability := 7;
   --  The ps2 driver's Input_Controller, whose ancestors are the
   --  keyboard's Event_Source and the mouse's Pointer_Source, which the
   --  installer gives after the caps of screen.driver (#653, #588).

end Screen;
