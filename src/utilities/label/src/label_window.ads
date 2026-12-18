with Rose.Capabilities;

package Label_Window is

   --  Label's window (#1719): a line of text on a Screens.Surface.

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Surface       : Rose.Capabilities.Capability);
   --  Read standard input a line at a time, and show each line on
   --  Surface, centred, in place of the one before. Create_Signal makes
   --  the signal cap that the surface's Notify takes, so that its events
   --  can be read without waiting. Return at the end of the input, or
   --  when the surface has been closed, having let go of its buffer and
   --  released it.

end Label_Window;
