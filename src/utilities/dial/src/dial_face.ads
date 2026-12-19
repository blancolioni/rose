with Rose.Capabilities;

package Dial_Face is

   --  The clock face that dial draws (#1330), served through Rose.Server
   --  so that dial hears of a restore and sets its timer again (#1378).

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability;
      Surface       : Rose.Capabilities.Capability);
   --  Draw the face on Surface, a Screens.Surface, and move its hands
   --  once a second, in UTC, through Timer, the timer's Timer interface,
   --  and Rose.Clock, which the generated main has opened (#1455).
   --  Create_Signal makes the signal caps that the timer and the surface
   --  invoke. Return when the surface is closed, having let go of its
   --  buffer and released it.

end Dial_Face;
