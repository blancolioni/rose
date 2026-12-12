package Tests.Display is

   function Background_Test return Boolean;
   --  Trellis's background (ADR 0051, #705), on a test surface, in a bank
   --  of the test's own: with a Settings directory of a colour, a QOI
   --  image of 4 by 2 that is partly transparent, and fill, the root
   --  shows the image scaled, cut and blended over the colour; a new
   --  version that takes over shows the same; and with a broken image
   --  and an unknown placement, the root is the colour.

   function Display_Test return Boolean;
   --  The display server, trellis (#583), on a test surface,
   --  memory_surface, of 320 by 200, in a bank of the test's own: it
   --  draws the weave on its root; a surface it gives has the root's
   --  size, and its damage reaches the root's buffer, and nothing else
   --  of the root changes; a second surface is refused, until the split;
   --  keys on the root reach the surface, and the pointer's and the
   --  wheel's events don't; and releasing the surface brings the weave
   --  back.

   function Library_Role_Test return Boolean;
   --  The library role Language.Raven_Library (ADR 0062, #1523), which
   --  every launcher binds, and which the Display test passes on to
   --  trellis: its directory is //library/language-raven, and the
   --  library (scheme base) can be read through it.

end Tests.Display;
