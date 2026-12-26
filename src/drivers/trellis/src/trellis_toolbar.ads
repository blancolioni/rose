with Ada.Streams;

with Rose.Words;

with Trellis_Layout;

package Trellis_Toolbar with Pure is

   --  Trellis's toolbar (ADR 0058, #1462): a strip of the root, its full
   --  width, along its top or its bottom edge, which exists only while it
   --  holds a surface. Its surfaces are on no workspace. They are packed
   --  from its left end rightwards and from its right end leftwards, each
   --  the strip's height and the width it asked for, with a gutter
   --  between neighbours. It does no I/O, so that it can be tested on
   --  the host; its tests left the core with #2294.

   subtype Rectangle is Trellis_Layout.Rectangle;
   subtype Window_Count is Trellis_Layout.Window_Count;
   subtype Window_Index is Trellis_Layout.Window_Index;

   type Edge is (Top, Bottom);
   --  The setting toolbar/edge: the root's edge that the strip is along.

   type Toolbar_End is (Left, Right);

   Default_Edge   : constant Edge := Top;
   Default_Height : constant := 32;
   Least_Height   : constant := 16;
   --  The setting toolbar/height is from Least_Height to a quarter of the
   --  root's height, and Default_Height when it is missing or isn't.

   function Is_Valid_Height
     (Setting     : Integer;
      Root_Height : Natural)
      return Boolean
   is (Setting >= Least_Height and then Setting <= Root_Height / 4);

   function Height_Of
     (Setting     : Integer;
      Root_Height : Natural)
      return Natural;
   --  The strip's height on a root Root_Height high: Setting, if it is
   --  valid, or else Default_Height, but no more than a quarter of the
   --  root's height. It is 0 only on a root less than 4 pixels high.

   function Strip
     (Root_Width  : Natural;
      Root_Height : Natural;
      Height      : Natural;
      Along       : Edge)
      return Rectangle;
   --  The strip, Height high, along the edge Along of the root.

   -------------
   -- Toolbar --
   -------------

   type Toolbar is private;
   --  The toolbar's surfaces: two ordered lists of windows, one for each
   --  end, each with its width. It starts with none.

   function Is_Empty (T : Toolbar) return Boolean;

   function Count
     (T      : Toolbar;
      At_End : Toolbar_End)
      return Window_Count;

   function Window_At
     (T      : Toolbar;
      At_End : Toolbar_End;
      Place  : Window_Index)
      return Window_Index
     with Pre => Place <= Count (T, At_End);
   --  The window at Place in At_End's list, counting from 1 at the end.

   function Contains
     (T      : Toolbar;
      Window : Window_Index)
      return Boolean;

   function Width_Of
     (T      : Toolbar;
      Window : Window_Index)
      return Positive
     with Pre => Contains (T, Window);

   function Has_Room
     (T          : Toolbar;
      Width      : Rose.Words.Word;
      Root_Width : Natural)
      return Boolean;
   --  True if Width is more than 0, and a surface Width wide fits in a
   --  strip Root_Width wide, at either end, beside what is already at
   --  both: the widths, with a gutter between each two neighbours, are at
   --  most Root_Width. No value of Width can overflow.

   procedure Add
     (T      : in out Toolbar;
      Window : Window_Index;
      Width  : Positive;
      At_End : Toolbar_End)
     with Pre  => not Contains (T, Window)
                  and then Count (T, Left) + Count (T, Right)
                    < Trellis_Layout.Max_Windows,
          Post => Contains (T, Window) and then not Is_Empty (T);
   --  Put Window at At_End, after the windows already there. The caller
   --  checks Has_Room first.

   procedure Remove
     (T      : in out Toolbar;
      Window : Window_Index)
     with Post => not Contains (T, Window);
   --  Take Window out of the toolbar, if it is in it. The others at its
   --  end close up, and keep their widths.

   function Tile_Area
     (T           : Toolbar;
      Root_Width  : Natural;
      Root_Height : Natural;
      Height      : Natural;
      Along       : Edge)
      return Rectangle;
   --  Where the workspaces' layouts place the tiles: the whole root if the
   --  toolbar is empty, or else the root without the strip, Height high
   --  along Along, and a gutter beside it.

   function Place
     (T      : Toolbar;
      Window : Window_Index;
      Area   : Rectangle)
      return Rectangle
     with Pre => Contains (T, Window);
   --  Where Window is in the strip Area. The left end's windows are
   --  placed in order from Area's left edge, and the right end's from its
   --  right edge, each the strip's height. One that doesn't fit, which
   --  happens only when the root has narrowed, is empty, as is each after
   --  it at that end: a right end's window doesn't fit if it would reach
   --  the gutter after the left end's last.

   procedure Write_Toolbar
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      T      : Toolbar);
   --  Write T as trellis's handover state has it from format 8: for the
   --  left end and then the right, the number of its windows, and each
   --  one's index and width.

   procedure Read_Toolbar
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      T      : out Toolbar);
   --  Read what Write_Toolbar wrote. Raises Constraint_Error if a count,
   --  window or width is out of range, or a window is in it twice.

private

   type Item is
      record
         Window : Window_Count := 0;
         Width  : Natural := 0;
      end record;

   type Item_Array is array (Window_Index) of Item;

   type Side is
      record
         Items : Item_Array;
         Count : Window_Count := 0;
      end record;

   type Side_Array is array (Toolbar_End) of Side;

   type Toolbar is
      record
         Sides : Side_Array;
      end record;

end Trellis_Toolbar;
