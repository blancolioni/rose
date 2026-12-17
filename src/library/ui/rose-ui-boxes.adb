with Ada.Strings.Fixed;

with Rose.UI.Fonts;

package body Rose.UI.Boxes is

   use Rose.UI.Styles;

   function Trimmed (Value : Integer) return String
   is (Ada.Strings.Fixed.Trim (Integer'Image (Value), Ada.Strings.Left));

   ------------
   -- Bounds --
   ------------

   function Bounds (Item : Fragment) return Rectangle is
   begin
      return (Item.X, Item.Y, Item.Width, Rose.UI.Fonts.Line_Height);
   end Bounds;

   ----------------
   -- Client_Box --
   ----------------

   function Client_Box (Item : Box) return Rectangle is
      Result : Rectangle := Padding_Box (Item);
   begin
      if Item.Vertical_Bar then
         Result.Width := Natural'Max (Result.Width - Scroll_Bar_Size, 0);
      end if;
      if Item.Horizontal_Bar then
         Result.Height := Natural'Max (Result.Height - Scroll_Bar_Size, 0);
      end if;
      return Result;
   end Client_Box;

   -----------------
   -- Content_Box --
   -----------------

   function Content_Box (Item : Box) return Rectangle is
      Outer : constant Rectangle := Padding_Box (Item);
   begin
      return (Outer.X + Item.Padding (Left),
              Outer.Y + Item.Padding (Top),
              Natural'Max
                (Outer.Width - Item.Padding (Left) - Item.Padding (Right),
                 0),
              Natural'Max
                (Outer.Height - Item.Padding (Top) - Item.Padding (Bottom),
                 0));
   end Content_Box;

   ----------------------
   -- Horizontal_Thumb --
   ----------------------

   function Horizontal_Thumb (Item : Box) return Rectangle is
      Track : constant Rectangle := Horizontal_Track (Item);
   begin
      if Is_Empty (Track) then
         return Empty;
      end if;

      declare
         Client : constant Rectangle := Client_Box (Item);
         Size   : constant Natural :=
           Natural'Min
             (Natural'Max
                (Min_Thumb,
                 Track.Width * Client.Width
                 / Natural'Max (Item.Scroll_Width, 1)),
              Track.Width);
         Start  : constant Integer :=
           Track.X
           + (if Max_Scroll_X (Item) > 0
              then (Track.Width - Size) * Item.Scroll_X / Max_Scroll_X (Item)
              else 0);
      begin
         return (Start, Track.Y + 2, Size, Scroll_Bar_Size - 4);
      end;
   end Horizontal_Thumb;

   ----------------------
   -- Horizontal_Track --
   ----------------------

   function Horizontal_Track (Item : Box) return Rectangle is
      Inner  : constant Rectangle := Padding_Box (Item);
      Client : constant Rectangle := Client_Box (Item);
   begin
      if not Item.Horizontal_Bar then
         return Empty;
      end if;
      return (Inner.X, Client.Y + Client.Height, Client.Width,
              Scroll_Bar_Size);
   end Horizontal_Track;

   -----------
   -- Image --
   -----------

   function Image (Item : Rectangle) return String is
   begin
      return Trimmed (Item.X) & "," & Trimmed (Item.Y) & " "
        & Trimmed (Item.Width) & "x" & Trimmed (Item.Height);
   end Image;

   ------------------
   -- Intersection --
   ------------------

   function Intersection (Left, Right : Rectangle) return Rectangle is
      X1 : constant Integer := Integer'Max (Left.X, Right.X);
      Y1 : constant Integer := Integer'Max (Left.Y, Right.Y);
      X2 : constant Integer :=
        Integer'Min (Left.X + Left.Width, Right.X + Right.Width);
      Y2 : constant Integer :=
        Integer'Min (Left.Y + Left.Height, Right.Y + Right.Height);
   begin
      if X2 <= X1 or else Y2 <= Y1 then
         return Empty;
      end if;
      return (X1, Y1, X2 - X1, Y2 - Y1);
   end Intersection;

   ------------------
   -- Max_Scroll_X --
   ------------------

   function Max_Scroll_X (Item : Box) return Natural is
   begin
      return Natural'Max (Item.Scroll_Width - Client_Box (Item).Width, 0);
   end Max_Scroll_X;

   ------------------
   -- Max_Scroll_Y --
   ------------------

   function Max_Scroll_Y (Item : Box) return Natural is
   begin
      return Natural'Max (Item.Scroll_Height - Client_Box (Item).Height, 0);
   end Max_Scroll_Y;

   -----------------
   -- Padding_Box --
   -----------------

   function Padding_Box (Item : Box) return Rectangle is
      Outer : constant Rectangle := Item.Border_Box;
   begin
      return (Outer.X + Item.Border (Left),
              Outer.Y + Item.Border (Top),
              Natural'Max
                (Outer.Width - Item.Border (Left) - Item.Border (Right), 0),
              Natural'Max
                (Outer.Height - Item.Border (Top) - Item.Border (Bottom),
                 0));
   end Padding_Box;

   -----------
   -- Union --
   -----------

   function Union (Left, Right : Rectangle) return Rectangle is
   begin
      if Is_Empty (Left) then
         return Right;
      elsif Is_Empty (Right) then
         return Left;
      end if;

      declare
         X1 : constant Integer := Integer'Min (Left.X, Right.X);
         Y1 : constant Integer := Integer'Min (Left.Y, Right.Y);
         X2 : constant Integer :=
           Integer'Max (Left.X + Left.Width, Right.X + Right.Width);
         Y2 : constant Integer :=
           Integer'Max (Left.Y + Left.Height, Right.Y + Right.Height);
      begin
         return (X1, Y1, X2 - X1, Y2 - Y1);
      end;
   end Union;

   --------------------
   -- Vertical_Thumb --
   --------------------

   function Vertical_Thumb (Item : Box) return Rectangle is
      Track : constant Rectangle := Vertical_Track (Item);
   begin
      if Is_Empty (Track) then
         return Empty;
      end if;

      declare
         Client : constant Rectangle := Client_Box (Item);
         Size   : constant Natural :=
           Natural'Min
             (Natural'Max
                (Min_Thumb,
                 Track.Height * Client.Height
                 / Natural'Max (Item.Scroll_Height, 1)),
              Track.Height);
         Top    : constant Integer :=
           Track.Y
           + (if Max_Scroll_Y (Item) > 0
              then (Track.Height - Size) * Item.Scroll_Y
                   / Max_Scroll_Y (Item)
              else 0);
      begin
         return (Track.X + 2, Top, Scroll_Bar_Size - 4, Size);
      end;
   end Vertical_Thumb;

   --------------------
   -- Vertical_Track --
   --------------------

   function Vertical_Track (Item : Box) return Rectangle is
      Inner  : constant Rectangle := Padding_Box (Item);
      Client : constant Rectangle := Client_Box (Item);
   begin
      if not Item.Vertical_Bar then
         return Empty;
      end if;
      return (Client.X + Client.Width, Inner.Y, Scroll_Bar_Size,
              Client.Height);
   end Vertical_Track;

end Rose.UI.Boxes;
