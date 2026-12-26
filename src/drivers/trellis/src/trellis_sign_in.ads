with Rose.Words;

with Trellis_Layout;

package Trellis_Sign_In with Pure is

   --  Where trellis shows the sign-in surface, which Display_Lock's
   --  Create_Lock_Surface gives (ADR 0067, section 2, #1700): centred on
   --  the root, at the size that it asked for, cut to the root. It does
   --  no I/O, so that it can be tested on the host; its tests left the
   --  core with #2294.

   function Place
     (Width, Height : Rose.Words.Word;
      Root_Width    : Natural;
      Root_Height   : Natural)
      return Trellis_Layout.Rectangle;
   --  The sign-in surface's area on a root of Root_Width by Root_Height
   --  pixels: Width by Height, each cut to the root's, and centred, with
   --  an odd pixel to its right or below it. Empty if Width or Height is
   --  0.

end Trellis_Sign_In;
