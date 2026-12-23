with Rose.Capabilities;

package Input with Pure is

   --  The keyboards and mice in one Input_Controller (#1777, ADR 0070
   --  section 7). The screen and vga-console read it in place of one
   --  keyboard's process, so that keys and pointer movement from every
   --  source reach them: ps2's, and usb-hid's keyboards and mice, which
   --  it adds through input's Input_Sources (#1779).

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Source_Cap          : constant Rose.Capabilities.Capability := 4;
   --  ps2's Input_Controller, which the installer gives after the caps
   --  of input.driver (requires_input_controller). They come after the
   --  command's Process cap and its own endpoint (#1094), and an update
   --  keeps them in these slots.

end Input;
