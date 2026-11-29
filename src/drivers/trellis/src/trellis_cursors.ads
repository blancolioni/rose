package Trellis_Cursors with Pure is

   --  The cursors that trellis draws at the pointer (#589): the shapes a
   --  surface can choose with Set_Cursor, and the rose, in the child
   --  package Rose, which is drawn wherever no surface has chosen one.
   --  An image is rows of characters, from the top: '#' is black, 'o'
   --  white and '.' transparent. The hotspot is the pixel, counted from
   --  the top left from 0, that is at the pointer's place.

   type Cursor_Image is
     array (Natural range <>, Natural range <>) of Character;
   --  The first index is the row, and the second the column.

   Max_Size : constant := 48;
   --  No image is wider or taller.

   Arrow_Hot_X : constant := 0;
   Arrow_Hot_Y : constant := 0;

   Arrow : constant Cursor_Image :=
     ("#...........",
      "##..........",
      "#o#.........",
      "#oo#........",
      "#ooo#.......",
      "#oooo#......",
      "#ooooo#.....",
      "#oooooo#....",
      "#ooooooo#...",
      "#oooooooo#..",
      "#ooooooooo#.",
      "#oooooo#####",
      "#ooo#oo#....",
      "#oo##oo#....",
      "#o#..#oo#...",
      "##...#oo#...",
      "#.....#oo#..",
      "......#oo#..",
      ".......##...");

   Text_Hot_X : constant := 3;
   Text_Hot_Y : constant := 8;

   Text : constant Cursor_Image :=
     ("ooooooo",
      "o##o##o",
      "ooo#ooo",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "..o#o..",
      "ooo#ooo",
      "o##o##o",
      "ooooooo");

   Crosshair_Hot_X : constant := 7;
   Crosshair_Hot_Y : constant := 7;

   Crosshair : constant Cursor_Image :=
     ("......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "ooooooo#ooooooo",
      "###############",
      "ooooooo#ooooooo",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......",
      "......o#o......");

   Busy_Hot_X : constant := 5;
   Busy_Hot_Y : constant := 7;

   Busy : constant Cursor_Image :=
     ("###########",
      "#ooooooooo#",
      "#ooooooooo#",
      ".#ooooooo#.",
      "..#ooooo#..",
      "...#ooo#...",
      "....#o#....",
      "....#o#....",
      "....#o#....",
      "...#ooo#...",
      "..#ooooo#..",
      ".#ooooooo#.",
      "#ooooooooo#",
      "#ooooooooo#",
      "###########");

end Trellis_Cursors;
