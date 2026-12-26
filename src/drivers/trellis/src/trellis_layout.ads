with Rose.Words;

package Trellis_Layout with Pure is

   --  The arithmetic of trellis's layout (#583): how a client's damage is
   --  cut to its surface, and the background. Where each window goes is
   --  Trellis_Workspaces's (#1474). It does no I/O, so that it can be
   --  tested on the host; its tests left the core with #2294.

   type Rectangle is
      record
         X, Y          : Natural := 0;
         Width, Height : Natural := 0;
      end record;
   --  Pixels from X to X + Width - 1, and from Y to Y + Height - 1.

   function Is_Empty (Area : Rectangle) return Boolean
   is (Area.Width = 0 or else Area.Height = 0);

   function Clip
     (X, Y          : Rose.Words.Word;
      Width, Height : Rose.Words.Word;
      Limit_Width   : Natural;
      Limit_Height  : Natural)
      return Rectangle;
   --  The rectangle X, Y, Width, Height, as a client reports damage, cut
   --  to 0 .. Limit_Width - 1 by 0 .. Limit_Height - 1. Empty if none of
   --  it is inside. No value of the words can overflow.

   function Offset
     (Area : Rectangle;
      X, Y : Natural)
      return Rectangle
   is ((Area.X + X, Area.Y + Y, Area.Width, Area.Height));
   --  Area moved right by X and down by Y, as from a surface's own
   --  pixels to the root's.

   Max_Windows : constant := 64;
   --  The most surfaces that trellis serves, on all its workspaces and
   --  the toolbar together (#1479).

   Old_Max_Windows : constant := 8;
   --  The most before #1479. Trellis's handover state up to format 6
   --  holds this many windows, as does the tree of formats 4 and 5.

   subtype Window_Count is Natural range 0 .. Max_Windows;
   subtype Window_Index is Window_Count range 1 .. Max_Windows;

   Gutter : constant := 4;
   --  The pixels between two windows, where the background shows.

   Min_Size : constant := 32;
   --  The least width and height of a window that is shown.

   --  Before #1474, the windows were the leaves of a binary tree of
   --  splits (#585). Trellis's handover state of formats 4 and 5 holds
   --  it, so these types stay to read it with, until no older trellis
   --  can hand over.

   type Split_Kind is (Side_By_Side, Above_And_Below);

   Share_Scale : constant := 1000;

   subtype Share_Value is Natural range 0 .. Share_Scale;

   Max_Nodes : constant := 2 * Old_Max_Windows - 1;

   subtype Node_Count is Natural range 0 .. Max_Nodes;
   subtype Node_Index is Node_Count range 1 .. Max_Nodes;

   type Node is
      record
         Used   : Boolean := False;
         Parent : Node_Count := 0;
         Window : Window_Count := 0;
         Split  : Split_Kind := Side_By_Side;
         Share  : Share_Value := Share_Scale / 2;
         First  : Node_Count := 0;
         Second : Node_Count := 0;
      end record;

   type Node_Array is array (Node_Index) of Node;

   type Tree is
      record
         Nodes : Node_Array;
         Root  : Node_Count := 0;
      end record;

   function Is_Weave (X, Y : Natural) return Boolean;
   --  True where the background is black: X's root weave, a 4 by 4
   --  pattern, repeated over the root.

end Trellis_Layout;
