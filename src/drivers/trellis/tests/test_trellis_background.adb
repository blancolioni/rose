with Ada.Command_Line;
with Ada.Text_IO;

with Interfaces;

with Trellis_Background;               use Trellis_Background;

procedure Test_Trellis_Background is

   --  The tests of Trellis_Background (#705): where each placement puts
   --  an image smaller than, the same size as and larger than the root,
   --  and one of another shape; that every root pixel that shows the
   --  image shows the image pixel that the rows and columns agree on;
   --  and blending.

   use type Interfaces.Unsigned_32;

   Failures : Natural := 0;

   Max_Side : constant := 64;

   type Row_Map is array (0 .. Max_Side - 1) of Integer;
   --  For each root row, the image row it shows, or -1.

   procedure Check
     (Description : String;
      Passed      : Boolean);

   function Rows_Of (Item : Image_Fit; Image_Height : Positive)
                     return Row_Map;
   --  Each root row's image row, from Iterate_Rows. A root row that two
   --  image rows give is -2.

   procedure Check_Fit
     (Description               : String;
      Root_Width, Root_Height   : Positive;
      Image_Width, Image_Height : Positive;
      Place                     : Placement;
      Column                    : not null access
        function (X : Natural) return Integer;
      Row                       : not null access
        function (Y : Natural) return Integer);
   --  Check that each root column and row shows the image column and row
   --  that Column and Row expect (-1 for none).

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if not Passed then
         Ada.Text_IO.Put_Line ("FAIL: " & Description);
         Failures := Failures + 1;
      end if;
   end Check;

   ---------------
   -- Check_Fit --
   ---------------

   procedure Check_Fit
     (Description               : String;
      Root_Width, Root_Height   : Positive;
      Image_Width, Image_Height : Positive;
      Place                     : Placement;
      Column                    : not null access
        function (X : Natural) return Integer;
      Row                       : not null access
        function (Y : Natural) return Integer)
   is
      Item  : constant Image_Fit :=
        Fit (Root_Width, Root_Height, Image_Width, Image_Height, Place);
      Rows  : constant Row_Map := Rows_Of (Item, Image_Height);
      Right : Boolean := True;
   begin
      for X in 0 .. Root_Width - 1 loop
         if Source_Column (Item, X) /= Column (X) then
            Ada.Text_IO.Put_Line
              ("  column" & Natural'Image (X) & ":"
               & Integer'Image (Source_Column (Item, X)) & ", not"
               & Integer'Image (Column (X)));
            Right := False;
         end if;
      end loop;

      for Y in 0 .. Root_Height - 1 loop
         if Rows (Y) /= Row (Y) then
            Ada.Text_IO.Put_Line
              ("  row" & Natural'Image (Y) & ":"
               & Integer'Image (Rows (Y)) & ", not"
               & Integer'Image (Row (Y)));
            Right := False;
         end if;
      end loop;

      Check (Description, Right);
      Check (Description & ": a column past the root",
             Source_Column (Item, Root_Width) = No_Column);
   end Check_Fit;

   -------------
   -- Rows_Of --
   -------------

   function Rows_Of (Item : Image_Fit; Image_Height : Positive)
                     return Row_Map
   is
      Result  : Row_Map := (others => -1);
      Current : Natural := 0;

      procedure Mark (Root_Row : Natural);

      ----------
      -- Mark --
      ----------

      procedure Mark (Root_Row : Natural) is
      begin
         Result (Root_Row) :=
           (if Result (Root_Row) = -1 then Current else -2);
      end Mark;

      procedure Mark_Rows is new Iterate_Rows (Mark);

   begin
      for Y in 0 .. Image_Height loop
         --  One more than the image's rows: that one shows nowhere.
         Current := Y;
         Mark_Rows (Item, Y);
      end loop;
      return Result;
   end Rows_Of;

   --  The expected columns and rows. Each is a function of the root
   --  pixel, written from ADR 0051's words rather than from the unit.

   function Centre_10_In_20 (X : Natural) return Integer
   is (if X in 5 .. 14 then X - 5 else -1);
   --  A side of 10 in a side of 20: in the middle, 5 from either edge.

   function Centre_30_In_20 (X : Natural) return Integer
   is (X + 5);
   --  A side of 30 in a side of 20: 5 cut off at either edge.

   function Centre_7_In_20 (X : Natural) return Integer
   is (if X in 6 .. 12 then X - 6 else -1);
   --  An odd side of 7 in 20: 13 left over, 6 on the left.

   function Same (X : Natural) return Integer is (X);

   function Tile_7 (X : Natural) return Integer is (X mod 7);

   function Twice (X : Natural) return Integer is (X / 2);
   --  An image scaled by 2.

   function Twice_Cut_5 (X : Natural) return Integer is ((X + 5) / 2);
   --  Scaled by 2, 10 too wide: 5 cut off on the left.

   function Half (X : Natural) return Integer is (X * 2);
   --  An image scaled by a half.

   function Three_Halves (X : Natural) return Integer is (X * 2 / 3);
   --  Scaled by 3/2: 4 to 6, so 0, 0, 1, 2, 2, 3.

begin
   Check_Fit ("centre, smaller", 20, 20, 10, 10, Centre,
              Centre_10_In_20'Access, Centre_10_In_20'Access);
   Check_Fit ("centre, larger", 20, 20, 30, 30, Centre,
              Centre_30_In_20'Access, Centre_30_In_20'Access);
   Check_Fit ("centre, odd", 20, 20, 7, 7, Centre,
              Centre_7_In_20'Access, Centre_7_In_20'Access);
   Check_Fit ("centre, same size", 20, 20, 20, 20, Centre,
              Same'Access, Same'Access);
   Check_Fit ("centre, wider and shorter", 20, 20, 30, 10, Centre,
              Centre_30_In_20'Access, Centre_10_In_20'Access);

   Check_Fit ("tile", 20, 20, 7, 7, Tile, Tile_7'Access, Tile_7'Access);
   Check_Fit ("tile, larger", 20, 20, 30, 30, Tile,
              Same'Access, Same'Access);

   Check_Fit ("fill, same size", 20, 20, 20, 20, Fill,
              Same'Access, Same'Access);
   Check_Fit ("fill, half the size", 20, 20, 10, 10, Fill,
              Twice'Access, Twice'Access);
   Check_Fit ("fill, wider", 20, 20, 15, 10, Fill,
              Twice_Cut_5'Access, Twice'Access);
   Check_Fit ("fill, taller", 20, 20, 10, 15, Fill,
              Twice'Access, Twice_Cut_5'Access);
   Check_Fit ("fill, twice the size", 20, 20, 40, 40, Fill,
              Half'Access, Half'Access);
   Check_Fit ("fill, by 3/2", 6, 6, 4, 4, Fill,
              Three_Halves'Access, Three_Halves'Access);

   --  A root wider than the image's shape, as in the self test: 4 by 2
   --  in 32 by 20 scales by 10, to 40 by 20, and cuts 4 off on the left.

   declare
      function Splash_Column (X : Natural) return Integer
      is ((X + 4) / 10);
      function Splash_Row (Y : Natural) return Integer is (Y / 10);
   begin
      Check_Fit ("fill, 4 by 2 in 32 by 20", 32, 20, 4, 2, Fill,
                 Splash_Column'Access, Splash_Row'Access);
   end;

   --  An odd overhang: 3 by 2 in 21 by 20 scales by 10, to 30 by 20, and
   --  the 9 columns left over are cut 4 on the left and 5 on the right.

   declare
      function Odd_Column (X : Natural) return Integer is ((X + 4) / 10);
      function Odd_Row (Y : Natural) return Integer is (Y / 10);
   begin
      Check_Fit ("fill, an odd overhang", 21, 20, 3, 2, Fill,
                 Odd_Column'Access, Odd_Row'Access);
   end;

   --  Blending.

   Check ("opaque", Blend (16#FF12_3456#, 16#00AB_CDEF#) = 16#0012_3456#);
   Check ("transparent",
          Blend (16#0012_3456#, 16#00AB_CDEF#) = 16#00AB_CDEF#);
   Check ("transparent, X byte cleared",
          Blend (16#0012_3456#, 16#FFAB_CDEF#) = 16#00AB_CDEF#);
   Check ("half white over #102030",
          Blend (16#80FF_FFFF#, 16#0010_2030#) = 16#0088_9098#);
   Check ("half black over white",
          Blend (16#8000_0000#, 16#00FF_FFFF#) = 16#007F_7F7F#);

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("PASS");
   else
      Ada.Text_IO.Put_Line ("FAILED:" & Natural'Image (Failures));
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Trellis_Background;
