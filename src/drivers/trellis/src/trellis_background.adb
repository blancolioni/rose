package body Trellis_Background is

   use type Interfaces.Unsigned_32;

   function Ceiling_Scaled
     (Item  : Image_Fit;
      Value : Natural)
      return Natural
   is ((Value * Item.Scale_Up + Item.Scale_Down - 1) / Item.Scale_Down);
   --  Value scaled up for Fill, rounded up: the first scaled pixel of
   --  image pixel Value.

   -----------
   -- Blend --
   -----------

   function Blend
     (Over  : Pixel;
      Under : Pixel)
      return Pixel
   is
      Alpha  : constant Pixel := Over / 2 ** 24;
      Result : Pixel := 0;
   begin
      for Shift in 0 .. 2 loop
         declare
            Place : constant Pixel := 2 ** (8 * Shift);
            O     : constant Pixel := Over / Place mod 256;
            U     : constant Pixel := Under / Place mod 256;
         begin
            Result := Result
              + (Alpha * O + (255 - Alpha) * U + 127) / 255 * Place;
         end;
      end loop;
      return Result;
   end Blend;

   ---------
   -- Fit --
   ---------

   function Fit
     (Root_Width, Root_Height   : Positive;
      Image_Width, Image_Height : Positive;
      Place                     : Placement)
      return Image_Fit
   is
      Result : Image_Fit :=
        (Root_Width   => Root_Width,
         Root_Height  => Root_Height,
         Image_Width  => Image_Width,
         Image_Height => Image_Height,
         Place        => Place,
         others       => <>);
   begin
      case Place is
         when Centre =>
            Result.Left := (Root_Width - Image_Width) / 2;
            Result.Top := (Root_Height - Image_Height) / 2;
         when Tile =>
            null;
         when Fill =>

            --  The larger of the two scales covers the root: compare
            --  Root_Width / Image_Width with Root_Height / Image_Height.

            if Root_Width * Image_Height >= Root_Height * Image_Width then
               Result.Scale_Up := Root_Width;
               Result.Scale_Down := Image_Width;
            else
               Result.Scale_Up := Root_Height;
               Result.Scale_Down := Image_Height;
            end if;

            Result.Left :=
              (Ceiling_Scaled (Result, Image_Width) - Root_Width) / 2;
            Result.Top :=
              (Ceiling_Scaled (Result, Image_Height) - Root_Height) / 2;
      end case;
      return Result;
   end Fit;

   ------------------
   -- Iterate_Rows --
   ------------------

   procedure Iterate_Rows
     (Item      : Image_Fit;
      Image_Row : Natural)
   is
   begin
      if Image_Row >= Item.Image_Height then
         return;
      end if;

      case Item.Place is
         when Centre =>
            declare
               Row : constant Integer := Image_Row + Item.Top;
            begin
               if Row in 0 .. Item.Root_Height - 1 then
                  Process (Row);
               end if;
            end;

         when Tile =>
            declare
               Row : Natural := Image_Row;
            begin
               while Row < Item.Root_Height loop
                  Process (Row);
                  Row := Row + Item.Image_Height;
               end loop;
            end;

         when Fill =>

            --  Root row R shows image row (R + Top) * Down / Up, so image
            --  row Y shows on the rows from the first scaled row of Y to
            --  the one before the first of Y + 1.

            declare
               First : constant Integer :=
                 Integer'Max
                   (0, Ceiling_Scaled (Item, Image_Row) - Item.Top);
               Last  : constant Integer :=
                 Integer'Min
                   (Item.Root_Height - 1,
                    Ceiling_Scaled (Item, Image_Row + 1) - Item.Top - 1);
            begin
               for Row in First .. Last loop
                  Process (Row);
               end loop;
            end;
      end case;
   end Iterate_Rows;

   -------------------
   -- Source_Column --
   -------------------

   function Source_Column
     (Item : Image_Fit;
      X    : Natural)
      return Integer
   is
   begin
      if X >= Item.Root_Width then
         return No_Column;
      end if;

      case Item.Place is
         when Centre =>
            declare
               Column : constant Integer := X - Item.Left;
            begin
               return (if Column in 0 .. Item.Image_Width - 1
                       then Column else No_Column);
            end;
         when Tile =>
            return X mod Item.Image_Width;
         when Fill =>
            return Integer'Min
              (Item.Image_Width - 1,
               (X + Item.Left) * Item.Scale_Down / Item.Scale_Up);
      end case;
   end Source_Column;

end Trellis_Background;
