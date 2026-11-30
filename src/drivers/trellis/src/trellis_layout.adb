package body Trellis_Layout is

   use Rose.Words;

   type Node_Areas is array (Node_Index) of Rectangle;

   function First_Part
     (Length : Natural;
      Share  : Share_Value)
      return Natural;
   --  The length of the first side of a split of Length, with Share:
   --  Share thousandths of what is left after the gutter, but at least
   --  Min_Size, and leaving the second side Min_Size, where there is room.

   function Leaf_Of
     (Layout : Tree;
      Window : Window_Index)
      return Node_Count;
   --  The leaf of Window, or 0.

   procedure Lay
     (Layout : Tree;
      Index  : Node_Index;
      Area   : Rectangle;
      Result : in out Node_Areas);
   --  Give node Index Area, and its children their parts of it.

   function Lay_All
     (Layout : Tree;
      Width  : Natural;
      Height : Natural)
      return Node_Areas;
   --  The area of each node of Layout on a root of Width by Height.

   function Overlap
     (A_Start, A_Length : Natural;
      B_Start, B_Length : Natural)
      return Natural;
   --  How much of A_Start .. A_Start + A_Length - 1 is in B's range.

   procedure Share_Limits
     (Available : Natural;
      Low       : out Share_Value;
      High      : out Share_Value);
   --  The shares that leave each side of a split with Available pixels,
   --  after the gutter, at least Min_Size, if there is room for that.

   function Take_Node (Layout : in out Tree) return Node_Index;
   --  A node that isn't used, marked used.

   procedure Replace_Child
     (Layout   : in out Tree;
      Parent   : Node_Count;
      Old_Node : Node_Index;
      New_Node : Node_Index);
   --  Put New_Node where Old_Node was below Parent, or at the root if
   --  Parent is 0.

   -----------
   -- Areas --
   -----------

   function Areas
     (Layout : Tree;
      Width  : Natural;
      Height : Natural)
      return Window_Areas
   is
      Nodes  : constant Node_Areas := Lay_All (Layout, Width, Height);
      Result : Window_Areas := (others => (others => 0));
   begin
      for Index in Node_Index loop
         declare
            N : Node renames Layout.Nodes (Index);
         begin
            if N.Used and then N.Window /= 0 then
               Result (N.Window) := Nodes (Index);
            end if;
         end;
      end loop;
      return Result;
   end Areas;

   ----------
   -- Clip --
   ----------

   function Clip
     (X, Y          : Rose.Words.Word;
      Width, Height : Rose.Words.Word;
      Limit_Width   : Natural;
      Limit_Height  : Natural)
      return Rectangle
   is
      function Cut
        (Start, Length : Word;
         Limit         : Natural)
         return Natural;
      --  How much of Start .. Start + Length - 1 is below Limit

      ---------
      -- Cut --
      ---------

      function Cut
        (Start, Length : Word;
         Limit         : Natural)
         return Natural
      is
      begin
         if Word_64 (Start) >= Word_64 (Limit) then
            return 0;
         else
            return Natural
              (Word_64'Min (Word_64 (Length),
                            Word_64 (Limit) - Word_64 (Start)));
         end if;
      end Cut;

      Cut_Width  : constant Natural := Cut (X, Width, Limit_Width);
      Cut_Height : constant Natural := Cut (Y, Height, Limit_Height);
   begin
      if Cut_Width = 0 or else Cut_Height = 0 then
         return (others => 0);
      else
         return (Natural (X), Natural (Y), Cut_Width, Cut_Height);
      end if;
   end Clip;

   --------------
   -- Contains --
   --------------

   function Contains
     (Layout : Tree;
      Window : Window_Index)
      return Boolean
   is (Leaf_Of (Layout, Window) /= 0);

   ----------------
   -- Divider_At --
   ----------------

   function Divider_At
     (Layout : Tree;
      Width  : Natural;
      Height : Natural;
      X, Y   : Natural)
      return Node_Count
   is
      Nodes : constant Node_Areas := Lay_All (Layout, Width, Height);
   begin
      for Index in Node_Index loop
         declare
            N : Node renames Layout.Nodes (Index);
            A : Rectangle renames Nodes (Index);
         begin
            if N.Used and then N.Window = 0 then
               declare
                  Start : constant Natural :=
                            Divider_Start (Layout, Index, Width, Height);
               begin
                  if N.Split = Side_By_Side then
                     if X >= Start and then X < Start + Gutter
                       and then Y >= A.Y and then Y < A.Y + A.Height
                     then
                        return Index;
                     end if;
                  elsif Y >= Start and then Y < Start + Gutter
                    and then X >= A.X and then X < A.X + A.Width
                  then
                     return Index;
                  end if;
               end;
            end if;
         end;
      end loop;
      return 0;
   end Divider_At;

   -------------------
   -- Divider_Start --
   -------------------

   function Divider_Start
     (Layout : Tree;
      Split  : Node_Index;
      Width  : Natural;
      Height : Natural)
      return Natural
   is
      N : Node renames Layout.Nodes (Split);
      A : constant Rectangle := Lay_All (Layout, Width, Height) (Split);
   begin
      if N.Split = Side_By_Side then
         return A.X + First_Part (A.Width, N.Share);
      else
         return A.Y + First_Part (A.Height, N.Share);
      end if;
   end Divider_Start;

   ----------------
   -- First_Part --
   ----------------

   function First_Part
     (Length : Natural;
      Share  : Share_Value)
      return Natural
   is
      Available : constant Natural :=
                    (if Length > Gutter then Length - Gutter else 0);
      First     : Natural := Available * Share / Share_Scale;
   begin
      if Available >= 2 * Min_Size then
         First := Natural'Max
           (Min_Size, Natural'Min (First, Available - Min_Size));
      end if;
      return First;
   end First_Part;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Layout     : in out Tree;
      Window     : Window_Index;
      Beside     : Window_Count;
      Split      : Split_Kind;
      Width      : Natural;
      Height     : Natural;
      Check_Size : Boolean;
      Inserted   : out Boolean)
   is
      Target : Node_Count := 0;
   begin
      Inserted := False;

      if Layout.Root = 0 then
         declare
            Leaf : constant Node_Index := Take_Node (Layout);
         begin
            Layout.Nodes (Leaf) :=
              (Used => True, Parent => 0, Window => Window, others => <>);
            Layout.Root := Leaf;
            Inserted := True;
            return;
         end;
      end if;

      if Beside /= 0 then
         Target := Leaf_Of (Layout, Beside);
      end if;
      if Target = 0 then
         Target := Layout.Root;
      end if;

      if Check_Size then
         declare
            Area   : constant Rectangle :=
                       Lay_All (Layout, Width, Height) (Target);
            Length : constant Natural :=
                       (if Split = Side_By_Side
                        then Area.Width else Area.Height);
         begin
            if Length < 2 * Min_Size + Gutter then
               return;
            end if;
         end;
      end if;

      declare
         Parent : constant Node_Count := Layout.Nodes (Target).Parent;
         Split_Node : constant Node_Index := Take_Node (Layout);
         Leaf       : constant Node_Index := Take_Node (Layout);
      begin
         Layout.Nodes (Split_Node) :=
           (Used   => True,
            Parent => Parent,
            Window => 0,
            Split  => Split,
            Share  => Share_Scale / 2,
            First  => Target,
            Second => Leaf);
         Replace_Child (Layout, Parent, Target, Split_Node);
         Layout.Nodes (Target).Parent := Split_Node;
         Layout.Nodes (Leaf) :=
           (Used => True, Parent => Split_Node, Window => Window,
            others => <>);
      end;
      Inserted := True;
   end Insert;

   --------------
   -- Is_Weave --
   --------------

   function Is_Weave (X, Y : Natural) return Boolean is
      Weave : constant array (0 .. 3) of Word_8 :=
                (16#07#, 16#0D#, 16#0B#, 16#0E#);
      --  root_weave.xbm: a row each, the lowest bit leftmost, a set bit
      --  black.
   begin
      return (Weave (Y mod 4) / 2 ** (X mod 4)) mod 2 = 1;
   end Is_Weave;

   ---------
   -- Lay --
   ---------

   procedure Lay
     (Layout : Tree;
      Index  : Node_Index;
      Area   : Rectangle;
      Result : in out Node_Areas)
   is
      N : Node renames Layout.Nodes (Index);
   begin
      Result (Index) := Area;
      if N.Window /= 0 or else N.First = 0 or else N.Second = 0 then
         return;
      end if;

      declare
         Length    : constant Natural :=
                       (if N.Split = Side_By_Side
                        then Area.Width else Area.Height);
         Available : constant Natural :=
                       (if Length > Gutter then Length - Gutter else 0);
         First     : constant Natural := First_Part (Length, N.Share);
         Second    : constant Natural := Available - First;
         Start     : constant Natural :=
                       Natural'Min (First + Gutter, Length);
      begin
         if N.Split = Side_By_Side then
            Lay (Layout, N.First,
                 (Area.X, Area.Y, First, Area.Height), Result);
            Lay (Layout, N.Second,
                 (Area.X + Start, Area.Y, Second, Area.Height), Result);
         else
            Lay (Layout, N.First,
                 (Area.X, Area.Y, Area.Width, First), Result);
            Lay (Layout, N.Second,
                 (Area.X, Area.Y + Start, Area.Width, Second), Result);
         end if;
      end;
   end Lay;

   -------------
   -- Lay_All --
   -------------

   function Lay_All
     (Layout : Tree;
      Width  : Natural;
      Height : Natural)
      return Node_Areas
   is
      Result : Node_Areas := (others => (others => 0));
   begin
      if Layout.Root /= 0 then
         Lay (Layout, Layout.Root, (0, 0, Width, Height), Result);
      end if;
      return Result;
   end Lay_All;

   -------------
   -- Leaf_Of --
   -------------

   function Leaf_Of
     (Layout : Tree;
      Window : Window_Index)
      return Node_Count
   is
   begin
      for Index in Node_Index loop
         if Layout.Nodes (Index).Used
           and then Layout.Nodes (Index).Window = Window
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Leaf_Of;

   ------------------
   -- Move_Divider --
   ------------------

   procedure Move_Divider
     (Layout : in out Tree;
      Split  : Node_Index;
      Start  : Natural;
      Width  : Natural;
      Height : Natural;
      Moved  : out Boolean)
   is
      N         : Node renames Layout.Nodes (Split);
      A         : constant Rectangle :=
                    Lay_All (Layout, Width, Height) (Split);
      Origin    : constant Natural :=
                    (if N.Split = Side_By_Side then A.X else A.Y);
      Length    : constant Natural :=
                    (if N.Split = Side_By_Side then A.Width else A.Height);
      Available : constant Natural :=
                    (if Length > Gutter then Length - Gutter else 0);
      First     : constant Natural :=
                    (if Start > Origin then Start - Origin else 0);
      Low, High : Share_Value;
      Share     : Natural;
   begin
      Moved := False;
      if N.Window /= 0 or else Available = 0 then
         return;
      end if;

      --  The least share whose first side is First pixels: First_Part
      --  rounds down.

      Share := Natural'Min
        (Share_Scale, (First * Share_Scale + Available - 1) / Available);
      Share_Limits (Available, Low, High);
      Share := Natural'Max (Low, Natural'Min (High, Share));

      Moved := Share /= N.Share;
      N.Share := Share;
   end Move_Divider;

   ---------------
   -- Neighbour --
   ---------------

   function Neighbour
     (Areas  : Window_Areas;
      From   : Window_Index;
      Toward : Heading)
      return Window_Count
   is
      F             : constant Rectangle := Areas (From);
      Best          : Window_Count := 0;
      Best_Distance : Natural := Natural'Last;
      Best_Overlap  : Natural := 0;
   begin
      if Is_Empty (F) then
         return 0;
      end if;

      for Index in Window_Index loop
         declare
            O        : constant Rectangle := Areas (Index);
            Past     : Boolean := False;
            Distance : Natural := 0;
            Shared   : Natural := 0;
         begin
            if Index /= From and then not Is_Empty (O) then
               case Toward is
                  when Right =>
                     Past := O.X >= F.X + F.Width;
                     if Past then
                        Distance := O.X - (F.X + F.Width);
                     end if;
                  when Left =>
                     Past := O.X + O.Width <= F.X;
                     if Past then
                        Distance := F.X - (O.X + O.Width);
                     end if;
                  when Down =>
                     Past := O.Y >= F.Y + F.Height;
                     if Past then
                        Distance := O.Y - (F.Y + F.Height);
                     end if;
                  when Up =>
                     Past := O.Y + O.Height <= F.Y;
                     if Past then
                        Distance := F.Y - (O.Y + O.Height);
                     end if;
               end case;

               Shared :=
                 (if Toward in Left | Right
                  then Overlap (F.Y, F.Height, O.Y, O.Height)
                  else Overlap (F.X, F.Width, O.X, O.Width));

               if Past
                 and then Shared > 0
                 and then (Distance < Best_Distance
                           or else (Distance = Best_Distance
                                    and then Shared > Best_Overlap))
               then
                  Best := Index;
                  Best_Distance := Distance;
                  Best_Overlap := Shared;
               end if;
            end if;
         end;
      end loop;
      return Best;
   end Neighbour;

   -------------
   -- Overlap --
   -------------

   function Overlap
     (A_Start, A_Length : Natural;
      B_Start, B_Length : Natural)
      return Natural
   is
      Start  : constant Natural := Natural'Max (A_Start, B_Start);
      Finish : constant Natural :=
                 Natural'Min (A_Start + A_Length, B_Start + B_Length);
   begin
      return (if Finish > Start then Finish - Start else 0);
   end Overlap;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (Layout : in out Tree;
      Window : Window_Index)
   is
      Leaf : constant Node_Count := Leaf_Of (Layout, Window);
   begin
      if Leaf = 0 then
         return;
      end if;

      declare
         Parent : constant Node_Count := Layout.Nodes (Leaf).Parent;
      begin
         Layout.Nodes (Leaf) := (others => <>);
         if Parent = 0 then
            Layout.Root := 0;
            return;
         end if;

         declare
            P       : constant Node := Layout.Nodes (Parent);
            Sibling : constant Node_Index :=
                        (if P.First = Leaf then P.Second else P.First);
         begin
            Layout.Nodes (Sibling).Parent := P.Parent;
            Replace_Child (Layout, P.Parent, Parent, Sibling);
            Layout.Nodes (Parent) := (others => <>);
         end;
      end;
   end Remove;

   -------------------
   -- Replace_Child --
   -------------------

   procedure Replace_Child
     (Layout   : in out Tree;
      Parent   : Node_Count;
      Old_Node : Node_Index;
      New_Node : Node_Index)
   is
   begin
      if Parent = 0 then
         Layout.Root := New_Node;
      elsif Layout.Nodes (Parent).First = Old_Node then
         Layout.Nodes (Parent).First := New_Node;
      else
         Layout.Nodes (Parent).Second := New_Node;
      end if;
   end Replace_Child;

   ------------
   -- Resize --
   ------------

   procedure Resize
     (Layout : in out Tree;
      Window : Window_Index;
      Grow   : Boolean;
      Width  : Natural;
      Height : Natural)
   is
      Leaf : constant Node_Count := Leaf_Of (Layout, Window);
   begin
      if Leaf = 0 or else Layout.Nodes (Leaf).Parent = 0 then
         return;
      end if;

      declare
         Parent    : constant Node_Index := Layout.Nodes (Leaf).Parent;
         P         : Node renames Layout.Nodes (Parent);
         Area      : constant Rectangle :=
                       Lay_All (Layout, Width, Height) (Parent);
         Length    : constant Natural :=
                       (if P.Split = Side_By_Side
                        then Area.Width else Area.Height);
         Available : constant Natural :=
                       (if Length > Gutter then Length - Gutter else 0);
         Up        : constant Boolean := Grow = (P.First = Leaf);
         Low, High : Share_Value;
         Share     : Integer := P.Share;
      begin
         Share_Limits (Available, Low, High);
         Share := (if Up then Share + Share_Step else Share - Share_Step);
         Share := Integer'Max (Low, Integer'Min (High, Share));
         P.Share := Share;
      end;
   end Resize;

   ------------------
   -- Share_Limits --
   ------------------

   procedure Share_Limits
     (Available : Natural;
      Low       : out Share_Value;
      High      : out Share_Value)
   is
   begin
      if Available >= 2 * Min_Size then
         Low := (Min_Size * Share_Scale + Available - 1) / Available;
         High := Share_Scale - Low;
      else
         Low := 0;
         High := Share_Scale;
      end if;
   end Share_Limits;

   ----------
   -- Swap --
   ----------

   procedure Swap
     (Layout : in out Tree;
      A, B   : Window_Index)
   is
      Leaf_A : constant Node_Count := Leaf_Of (Layout, A);
      Leaf_B : constant Node_Count := Leaf_Of (Layout, B);
   begin
      if Leaf_A /= 0 and then Leaf_B /= 0 then
         Layout.Nodes (Leaf_A).Window := B;
         Layout.Nodes (Leaf_B).Window := A;
      end if;
   end Swap;

   ---------------
   -- Take_Node --
   ---------------

   function Take_Node (Layout : in out Tree) return Node_Index is
   begin
      for Index in Node_Index loop
         if not Layout.Nodes (Index).Used then
            Layout.Nodes (Index).Used := True;
            return Index;
         end if;
      end loop;
      raise Constraint_Error with "trellis layout: no node left";
   end Take_Node;

end Trellis_Layout;
