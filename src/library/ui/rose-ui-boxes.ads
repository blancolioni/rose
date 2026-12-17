with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with Rose.UI.Styles;

package Rose.UI.Boxes is

   --  Where each node of a page is (ADR 0066, section 3, #1673), as
   --  Rose.UI.Layout gives it. Positions are in the page's pixels from
   --  the top left of the surface, before any scrolling: a box inside a
   --  scrolled element is drawn moved by its scroll offset, which
   --  Rose.UI.Layout.Screen_Box applies.

   type Rectangle is record
      X, Y   : Integer := 0;
      Width  : Natural := 0;
      Height : Natural := 0;
   end record;

   Empty : constant Rectangle := (others => <>);

   function Is_Empty (Item : Rectangle) return Boolean
   is (Item.Width = 0 or else Item.Height = 0);

   function Contains
     (Item : Rectangle;
      X, Y : Integer)
      return Boolean
   is (X >= Item.X and then Y >= Item.Y
       and then X < Item.X + Item.Width
       and then Y < Item.Y + Item.Height);

   function Union (Left, Right : Rectangle) return Rectangle;
   --  The smallest rectangle around both. An empty one is ignored.

   function Intersection (Left, Right : Rectangle) return Rectangle;
   --  Their overlap, or Empty.

   function Translate
     (Item   : Rectangle;
      DX, DY : Integer)
      return Rectangle
   is ((Item.X + DX, Item.Y + DY, Item.Width, Item.Height));

   function Image (Item : Rectangle) return String;
   --  "X,Y WxH", as "10,20 300x16".

   package Rectangle_Vectors is
     new Ada.Containers.Vectors (Positive, Rectangle);

   subtype Rectangle_List is Rectangle_Vectors.Vector;

   type Side_Pixels is array (Rose.UI.Styles.Side) of Integer;

   type Fragment is record
      X, Y  : Integer := 0;
      Width : Natural := 0;
      Text  : Ada.Strings.Unbounded.Unbounded_String;
   end record;
   --  A piece of a text node on one line: Text, as it is drawn, with
   --  its spaces collapsed unless white-space is pre, starting at X, Y.
   --  It is a line high (Rose.UI.Fonts.Line_Height).

   function Bounds (Item : Fragment) return Rectangle;

   package Fragment_Vectors is
     new Ada.Containers.Vectors (Positive, Fragment);

   subtype Fragment_List is Fragment_Vectors.Vector;

   Scroll_Bar_Size : constant := 12;
   --  The width of a vertical scroll bar, and the height of a
   --  horizontal one.

   type Box is record
      Shown          : Boolean := False;
      Border_Box     : Rectangle;
      Margin         : Side_Pixels := (others => 0);
      Border         : Side_Pixels := (others => 0);
      Padding        : Side_Pixels := (others => 0);
      Fragments      : Fragment_List;
      Clips          : Boolean := False;
      Scroll_Width   : Natural := 0;
      Scroll_Height  : Natural := 0;
      Scroll_X       : Natural := 0;
      Scroll_Y       : Natural := 0;
      Vertical_Bar   : Boolean := False;
      Horizontal_Bar : Boolean := False;
   end record;
   --  A node's place. Shown is False for a node that takes no space:
   --  one with display: none, one inside it, and the text of a control,
   --  which the control draws itself.
   --
   --  For an element, Border_Box is its border box, and Margin, Border
   --  and Padding its edges. For text, Fragments are its pieces, and
   --  Border_Box is the rectangle around them; an inline element, such
   --  as <span>, has only the rectangle around its contents.
   --
   --  Clips is True for an element that cuts its contents to its padding
   --  box: one with overflow hidden or auto, and a list box. Its contents
   --  reach Scroll_Width and Scroll_Height from the top left of its
   --  padding box, and are scrolled by Scroll_X and Scroll_Y. A scroll
   --  bar is inside the padding box, on the right or at the bottom.

   function Padding_Box (Item : Box) return Rectangle;
   function Content_Box (Item : Box) return Rectangle;

   function Client_Box (Item : Box) return Rectangle;
   --  The padding box without its scroll bars: what can be seen of the
   --  contents of an element that clips.

   function Max_Scroll_X (Item : Box) return Natural;
   function Max_Scroll_Y (Item : Box) return Natural;

   Min_Thumb : constant := 8;
   --  The shortest thumb of a scroll bar.

   function Vertical_Track (Item : Box) return Rectangle;
   function Vertical_Thumb (Item : Box) return Rectangle;
   function Horizontal_Track (Item : Box) return Rectangle;
   function Horizontal_Thumb (Item : Box) return Rectangle;
   --  Where a scroll bar's track is, and where its thumb is drawn in it,
   --  as Border_Box is, before any element around this one scrolls.
   --  Empty if the element hasn't that scroll bar. A thumb is as long, of
   --  the track, as the client box is of the contents, but at least
   --  Min_Thumb, and as far along it as the element is scrolled.

   package Box_Vectors is
     new Ada.Containers.Vectors (Positive, Box);

   subtype Box_List is Box_Vectors.Vector;
   --  Indexed by Node_Id.

end Rose.UI.Boxes;
