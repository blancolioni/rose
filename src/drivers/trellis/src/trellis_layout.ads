with Rose.Words;

package Trellis_Layout with Pure is

   --  The arithmetic of trellis's layout (#583, #585): where each window
   --  goes, how a client's damage is cut to its surface, and the
   --  background. It does no I/O, so that it is tested on the host ("make
   --  test-surfaces").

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

   Max_Windows : constant := 8;

   subtype Window_Count is Natural range 0 .. Max_Windows;
   subtype Window_Index is Window_Count range 1 .. Max_Windows;

   Gutter : constant := 4;
   --  The pixels between two tiles, where the background shows, and
   --  where a divider is dragged.

   Min_Size : constant := 32;
   --  The least width and height that a split leaves a tile.

   --  The tiles are the leaves of a binary tree (#585). Each inner node
   --  splits its area in two, side by side or one above the other, with
   --  a gutter between them, and gives its first child Share thousandths
   --  of the rest. A tree with one leaf gives its window the whole root.

   type Split_Kind is (Side_By_Side, Above_And_Below);

   type Heading is (Left, Right, Up, Down);

   Share_Scale : constant := 1000;

   subtype Share_Value is Natural range 0 .. Share_Scale;

   Max_Nodes : constant := 2 * Max_Windows - 1;

   subtype Node_Count is Natural range 0 .. Max_Nodes;
   subtype Node_Index is Node_Count range 1 .. Max_Nodes;

   type Node is
      record
         Used   : Boolean := False;
         Parent : Node_Count := 0;
         Window : Window_Count := 0;
         --  A leaf's window, or 0 for a split.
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
   --  Empty until a window is inserted.

   type Window_Areas is array (Window_Index) of Rectangle;

   function Areas
     (Layout : Tree;
      Width  : Natural;
      Height : Natural)
      return Window_Areas;
   --  Where each window of Layout goes on a root of Width by Height. A
   --  window that isn't in Layout has an empty area. Where a split has
   --  room, neither side is narrower than Min_Size.

   function Contains
     (Layout : Tree;
      Window : Window_Index)
      return Boolean;

   procedure Insert
     (Layout     : in out Tree;
      Window     : Window_Index;
      Beside     : Window_Count;
      Split      : Split_Kind;
      Width      : Natural;
      Height     : Natural;
      Check_Size : Boolean;
      Inserted   : out Boolean)
     with Pre => not Contains (Layout, Window);
   --  Add Window, by splitting Beside's tile in two with Split: Beside
   --  first, Window second, each with half. With no Beside, or one that
   --  isn't in Layout, the whole tree is split. If Check_Size, a split
   --  that would leave either side narrower than Min_Size on a root of
   --  Width by Height is refused, and Inserted is False.

   procedure Remove
     (Layout : in out Tree;
      Window : Window_Index);
   --  Take Window out: its sibling takes its parent's place, and so the
   --  space that the two shared.

   procedure Swap
     (Layout : in out Tree;
      A, B   : Window_Index);
   --  Exchange the tiles of A and B.

   Share_Step : constant := 50;
   --  How far a chord moves a divider, in thousandths of the split.

   procedure Resize
     (Layout : in out Tree;
      Window : Window_Index;
      Grow   : Boolean;
      Width  : Natural;
      Height : Natural);
   --  Move the divider of the split that Window is directly in by
   --  Share_Step, to give Window more of it if Grow, and less if not,
   --  keeping each side at least Min_Size on a root of Width by Height.
   --  Nothing changes if Window has the whole root.

   function Divider_At
     (Layout : Tree;
      Width  : Natural;
      Height : Natural;
      X, Y   : Natural)
      return Node_Count;
   --  The split whose gutter has the pixel X, Y, on a root of Width by
   --  Height, or 0 if none has.

   function Divider_Start
     (Layout : Tree;
      Split  : Node_Index;
      Width  : Natural;
      Height : Natural)
      return Natural;
   --  The first column of Split's gutter on a root of Width by Height, if
   --  its sides are side by side, or else its first row.

   procedure Move_Divider
     (Layout : in out Tree;
      Split  : Node_Index;
      Start  : Natural;
      Width  : Natural;
      Height : Natural;
      Moved  : out Boolean);
   --  Move Split's divider so that its gutter starts at Start, a column
   --  or a row of a root of Width by Height as for Divider_Start, or as
   --  near as each side's Min_Size allows (#585). Moved is True if the
   --  layout changed.

   function Longer_Split (Area : Rectangle) return Split_Kind
   is (if Area.Width >= Area.Height then Side_By_Side else Above_And_Below);
   --  The split that halves Area's longer side.

   function Neighbour
     (Areas  : Window_Areas;
      From   : Window_Index;
      Toward : Heading)
      return Window_Count;
   --  The window next to From toward Toward: of the windows wholly past
   --  From's edge on that side, and beside it on the other axis, the
   --  nearest, then the one that shares the most of From's edge, then the
   --  first. 0 if there is none.

   function Is_Weave (X, Y : Natural) return Boolean;
   --  True where the background is black: X's root weave, a 4 by 4
   --  pattern, repeated over the root.

end Trellis_Layout;
