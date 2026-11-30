with Ada.Command_Line;
with Ada.Text_IO;

with Rose.Words;                 use Rose.Words;

with Trellis_Layout;             use Trellis_Layout;

procedure Test_Trellis_Layout is

   --  The tests of trellis's layout arithmetic (#583, #585), run on the host.
   --  Each check is reported, and the exit status is 1 if any failed.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   Last : constant Word := Word'Last;

begin

   --  Clipping a client's damage to its surface.

   Check ("inside is unchanged",
          Clip (10, 20, 30, 40, 320, 200) = (10, 20, 30, 40));
   Check ("cut at the right and the bottom",
          Clip (300, 190, 50, 50, 320, 200) = (300, 190, 20, 10));
   Check ("all of it", Clip (0, 0, 320, 200, 320, 200) = (0, 0, 320, 200));
   Check ("past the right edge is empty",
          Is_Empty (Clip (320, 0, 10, 10, 320, 200)));
   Check ("past the bottom edge is empty",
          Is_Empty (Clip (0, 200, 10, 10, 320, 200)));
   Check ("no width is empty", Is_Empty (Clip (5, 5, 0, 10, 320, 200)));
   Check ("the largest words don't overflow",
          Clip (300, 0, Last, Last, 320, 200) = (300, 0, 20, 200));
   Check ("a start past Natural'Last is empty",
          Is_Empty (Clip (Last, Last, Last, Last, 320, 200)));
   Check ("a surface of no size takes nothing",
          Is_Empty (Clip (0, 0, 10, 10, 0, 0)));

   --  Moving from a window's pixels to the root's.

   Check ("offset", Offset ((1, 2, 3, 4), 160, 0) = (161, 2, 3, 4));

   --  Tiles (#585): a tree of splits, with a gutter of Gutter pixels
   --  between the two sides of each.

   declare
      Layout   : Tree;
      Inserted : Boolean;
      A        : Window_Areas;
   begin
      Insert (Layout, 1, 0, Side_By_Side, 320, 200, True, Inserted);
      A := Areas (Layout, 320, 200);
      Check ("one window has the root",
             Inserted and then A (1) = (0, 0, 320, 200));
      Check ("a window not in the tree has no area", Is_Empty (A (2)));

      Insert (Layout, 2, 1, Side_By_Side, 320, 200, True, Inserted);
      A := Areas (Layout, 320, 200);
      Check ("side by side: the left, less half the gutter",
             Inserted and then A (1) = (0, 0, 158, 200));
      Check ("side by side: the right, past the gutter",
             A (2) = (162, 0, 158, 200));
      Check ("an odd width: the odd pixel is on the right",
             Areas (Layout, 321, 200) (1) = (0, 0, 158, 200)
             and then Areas (Layout, 321, 200) (2) = (162, 0, 159, 200));

      Insert (Layout, 3, 2, Above_And_Below, 320, 200, True, Inserted);
      A := Areas (Layout, 320, 200);
      Check ("above and below: the top",
             Inserted and then A (2) = (162, 0, 158, 98));
      Check ("above and below: the bottom",
             A (3) = (162, 102, 158, 98));
      Check ("the left is unchanged", A (1) = (0, 0, 158, 200));

      Check ("left of the bottom right is the left",
             Neighbour (A, 3, Left) = 1);
      Check ("right of the left, the nearest and first",
             Neighbour (A, 1, Right) = 2);
      Check ("below the top right is the bottom right",
             Neighbour (A, 2, Down) = 3);
      Check ("above the bottom right is the top right",
             Neighbour (A, 3, Up) = 2);
      Check ("nothing is left of the left",
             Neighbour (A, 1, Left) = 0);
      Check ("nothing is below the left",
             Neighbour (A, 1, Down) = 0);

      Swap (Layout, 1, 2);
      A := Areas (Layout, 320, 200);
      Check ("swapped: the first is top right",
             A (1) = (162, 0, 158, 98));
      Check ("swapped: the second is on the left",
             A (2) = (0, 0, 158, 200));

      Resize (Layout, 1, True, 320, 200);
      A := Areas (Layout, 320, 200);
      Check ("growing the top gives it a twentieth more",
             A (1) = (162, 0, 158, 107));
      Check ("and the bottom that much less",
             A (3) = (162, 111, 158, 89));

      for Step in 1 .. 20 loop
         Resize (Layout, 1, True, 320, 200);
      end loop;
      A := Areas (Layout, 320, 200);
      Check ("growing stops short of the least size",
             A (3).Height >= Min_Size
             and then A (1).Height + Gutter + A (3).Height = 200);

      for Step in 1 .. 40 loop
         Resize (Layout, 3, True, 320, 200);
      end loop;
      A := Areas (Layout, 320, 200);
      Check ("growing the second side stops there too",
             A (1).Height >= Min_Size);

      Resize (Layout, 2, True, 320, 200);
      A := Areas (Layout, 320, 200);
      Check ("a grown left is wider",
             A (2).Width = 173 and then A (1).X = 177);

      Remove (Layout, 2);
      A := Areas (Layout, 320, 200);
      Check ("removed: the right column has the root",
             A (1).X = 0 and then A (1).Width = 320
             and then A (3).Width = 320 and then Is_Empty (A (2)));
      Check ("removed: the window isn't in the tree",
             not Contains (Layout, 2) and then Contains (Layout, 1));

      Remove (Layout, 1);
      Check ("the last one left has the root",
             Areas (Layout, 320, 200) (3) = (0, 0, 320, 200));

      Remove (Layout, 3);
      Check ("an empty tree has no areas",
             (for all Area of Areas (Layout, 320, 200) => Is_Empty (Area)));
   end;

   declare
      Layout   : Tree;
      Inserted : Boolean;
   begin
      Insert (Layout, 1, 0, Side_By_Side, 60, 60, True, Inserted);
      Insert (Layout, 2, 1, Side_By_Side, 60, 60, True, Inserted);
      Check ("a split below the least size is refused",
             not Inserted and then not Contains (Layout, 2));
      Insert (Layout, 2, 1, Side_By_Side, 60, 60, False, Inserted);
      Check ("unless the size isn't checked",
             Inserted and then Contains (Layout, 2));
   end;

   declare
      Layout   : Tree;
      Inserted : Boolean := True;
   begin
      for Window in Window_Index loop
         Insert (Layout, Window, (if Window = 1 then 0 else Window - 1),
                 Longer_Split (Areas (Layout, 1024, 768)
                                 (if Window = 1 then 1 else Window - 1)),
                 1024, 768, True, Inserted);
         exit when not Inserted;
      end loop;
      Check ("eight windows fit on 1024 by 768", Inserted);
      Check ("none of them overlaps another",
             (for all I in Window_Index =>
                (for all J in Window_Index =>
                   I = J
                   or else Areas (Layout, 1024, 768) (I).X
                     + Areas (Layout, 1024, 768) (I).Width
                     <= Areas (Layout, 1024, 768) (J).X
                   or else Areas (Layout, 1024, 768) (J).X
                     + Areas (Layout, 1024, 768) (J).Width
                     <= Areas (Layout, 1024, 768) (I).X
                   or else Areas (Layout, 1024, 768) (I).Y
                     + Areas (Layout, 1024, 768) (I).Height
                     <= Areas (Layout, 1024, 768) (J).Y
                   or else Areas (Layout, 1024, 768) (J).Y
                     + Areas (Layout, 1024, 768) (J).Height
                     <= Areas (Layout, 1024, 768) (I).Y)));
   end;

   --  Dividers (#585).

   declare
      Layout   : Tree;
      Inserted : Boolean;
      Moved    : Boolean;
      A        : Window_Areas;
      Split    : Node_Count;
   begin
      Insert (Layout, 1, 0, Side_By_Side, 320, 200, True, Inserted);
      Check ("one window has no divider",
             Divider_At (Layout, 320, 200, 160, 100) = 0);
      Insert (Layout, 2, 1, Side_By_Side, 320, 200, True, Inserted);
      Split := Divider_At (Layout, 320, 200, 159, 50);
      Check ("the gutter is a divider", Split /= 0);
      Check ("the gutter's last column is the same divider",
             Divider_At (Layout, 320, 200, 161, 199) = Split);
      Check ("a tile isn't a divider",
             Divider_At (Layout, 320, 200, 157, 50) = 0
             and then Divider_At (Layout, 320, 200, 162, 50) = 0);
      Check ("the divider starts after the left tile",
             Divider_Start (Layout, Split, 320, 200) = 158);

      Move_Divider (Layout, Split, 198, 320, 200, Moved);
      A := Areas (Layout, 320, 200);
      Check ("moving the divider moves the gutter",
             Moved and then A (1) = (0, 0, 198, 200)
             and then A (2) = (202, 0, 118, 200));
      Move_Divider (Layout, Split, 198, 320, 200, Moved);
      Check ("moving it to where it is changes nothing", not Moved);

      Move_Divider (Layout, Split, 5, 320, 200, Moved);
      Check ("the left keeps its least width",
             Areas (Layout, 320, 200) (1).Width = Min_Size);
      Move_Divider (Layout, Split, 400, 320, 200, Moved);
      Check ("the right keeps its least width",
             Areas (Layout, 320, 200) (2).Width >= Min_Size
             and then Areas (Layout, 320, 200) (2).X
               + Areas (Layout, 320, 200) (2).Width = 320);

      Move_Divider (Layout, Split, 158, 320, 200, Moved);
      Insert (Layout, 3, 2, Above_And_Below, 320, 200, True, Inserted);
      Split := Divider_At (Layout, 320, 200, 200, 99);
      Check ("a gutter one above the other is a divider",
             Split /= 0 and then Divider_At (Layout, 320, 200, 100, 99) = 0);
      Check ("its start is a row",
             Divider_Start (Layout, Split, 320, 200) = 98);
      Move_Divider (Layout, Split, 150, 320, 200, Moved);
      A := Areas (Layout, 320, 200);
      Check ("moving it moves the row",
             A (2) = (162, 0, 158, 150) and then A (3) = (162, 154, 158, 46));
   end;

   Check ("the longer side of a wide area is split side by side",
          Longer_Split ((0, 0, 100, 50)) = Side_By_Side);
   Check ("and of a tall one, above and below",
          Longer_Split ((0, 0, 50, 100)) = Above_And_Below);

   --  The weave.

   declare
      Count : Natural := 0;
   begin
      for Y in 0 .. 3 loop
         for X in 0 .. 3 loop
            if Is_Weave (X, Y) then
               Count := Count + 1;
            end if;
         end loop;
      end loop;
      Check ("the weave is three quarters black", Count = 12);
   end;
   Check ("the weave's first row: black, black, black, white",
          Is_Weave (0, 0) and then Is_Weave (1, 0) and then Is_Weave (2, 0)
          and then not Is_Weave (3, 0));
   Check ("the weave repeats every four pixels",
          (for all Y in 0 .. 7 =>
             (for all X in 0 .. 7 =>
                Is_Weave (X, Y) = Is_Weave (X + 4, Y + 4))));

   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Trellis_Layout;
