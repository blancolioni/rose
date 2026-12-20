with Rose.Capabilities;

package Clock with Pure is

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 4;
   RTC_Out_Cap         : constant Rose.Capabilities.Capability := 5;
   RTC_In_Cap          : constant Rose.Capabilities.Capability := 6;
   --  The caps of clock.driver: the kernel's tick count, and the RTC's
   --  index and data ports (out), and data port (in). They come after
   --  the command's Process cap and its own endpoint (#1094), and an
   --  update keeps them in these slots.

end Clock;
