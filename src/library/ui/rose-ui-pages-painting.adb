with Ada.Strings.Unbounded;

with Rose.Drawing.Text.Font;
with Rose.UI.Css;
with Rose.UI.Fonts;

package body Rose.UI.Pages.Painting is

   package Css renames Rose.UI.Css;
   package Font renames Rose.Drawing.Text.Font;

   use Rose.UI.Boxes;
   use Rose.UI.Documents;
   use Rose.UI.Styles;
   use type Css.Keyword;
   use type Css.Colour_Channel;
   use type Rose.Drawing.Pixel;
   use type Font.Glyph_Row;

   subtype Pixel is Rose.Drawing.Pixel;

   Track_Colour       : constant Pixel := Rose.Drawing.RGB (224, 224, 224);
   Thumb_Colour       : constant Pixel := Rose.Drawing.RGB (160, 160, 160);
   Placeholder_Colour : constant Pixel := Rose.Drawing.RGB (128, 128, 128);
   Min_Thumb          : constant := 8;
   Arrow_Width        : constant := 7;

   function To_Pixel (Item : Css.Colour) return Pixel
   is (Rose.Drawing.RGB
         (Natural (Item.Red), Natural (Item.Green), Natural (Item.Blue)));

   function Is_Opaque (Item : Css.Colour) return Boolean
   is (Item.Alpha > 0);

   function Collapse (Text : String) return String;
   --  Text's words, with one space between each.

   procedure Draw_Control
     (Item    : Page;
      Target  : Rose.Drawing.Bitmap;
      Node    : Node_Id;
      Content : Rectangle;
      Clip    : Rectangle);
   --  The parts of the control Node that CSS doesn't describe, in its
   --  content box Content, on the surface.

   procedure Draw_Node
     (Item   : Page;
      Target : Rose.Drawing.Bitmap;
      Node   : Node_Id;
      DX, DY : Integer;
      Clip   : Rectangle);
   --  Draw Node and its descendants, moved by DX, DY, and cut to Clip.

   procedure Draw_Raster
     (Target  : Rose.Drawing.Bitmap;
      Clip    : Rectangle;
      Area    : Rectangle;
      Picture : Raster);
   --  Picture, scaled to fill Area, and cut to Clip.

   procedure Draw_Scroll_Bars
     (Target : Rose.Drawing.Bitmap;
      Item   : Rose.UI.Boxes.Box;
      DX, DY : Integer;
      Clip   : Rectangle);

   procedure Draw_Text
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      X, Y   : Integer;
      Text   : String;
      Colour : Pixel;
      Bold   : Boolean;
      Italic : Boolean);
   --  Text, which is UTF-8, from X, Y, cut to Clip.

   function Element_Text (Doc : Document; Node : Node_Id) return String;
   --  The text in Node and its descendants, one after another.

   procedure Fill
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      Area   : Rectangle;
      Colour : Pixel);
   --  Fill Area, cut to Clip.

   function Hundredths_Of
     (Text    : String;
      Default : Integer)
      return Integer;
   --  The number Text, such as "0.5" or "40", in hundredths, or Default if
   --  it isn't a number.

   function Is_List_Box (Doc : Document; Node : Node_Id) return Boolean;
   --  Node, a <select>, has a size of 2 or more.

   procedure Plot
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      X, Y   : Integer;
      Colour : Pixel);
   --  Set the pixel at X, Y, if it is in Clip.

   --------------
   -- Collapse --
   --------------

   function Collapse (Text : String) return String is
      use Ada.Strings.Unbounded;
      Result  : Unbounded_String;
      Pending : Boolean := False;
   begin
      for Ch of Text loop
         if Ch in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF then
            Pending := Ada.Strings.Unbounded.Length (Result) > 0;
         else
            if Pending then
               Append (Result, ' ');
               Pending := False;
            end if;
            Append (Result, Ch);
         end if;
      end loop;
      return To_String (Result);
   end Collapse;

   ----------
   -- Draw --
   ----------

   procedure Draw
     (Item   : Page;
      Target : Rose.Drawing.Bitmap;
      Area   : Rose.UI.Boxes.Rectangle)
   is
      Clip       : constant Rectangle :=
        Intersection (Area, (0, 0, Target.Width, Target.Height));
      Root       : constant Node_Id := Item.Doc.Root;
      Background : Css.Colour := (255, 255, 255, 255);
   begin
      if not Item.Laid_Out or else Is_Empty (Clip) then
         return;
      end if;

      if Root /= No_Node then
         declare
            Body_Node : constant Node_Id :=
              Item.Doc.Child_Element (Root, Body_Element);
         begin
            if Is_Opaque (Item.Styles (Positive (Root)).Background_Color)
            then
               Background := Item.Styles (Positive (Root)).Background_Color;
            elsif Body_Node /= No_Node
              and then Is_Opaque
                (Item.Styles (Positive (Body_Node)).Background_Color)
            then
               Background :=
                 Item.Styles (Positive (Body_Node)).Background_Color;
            end if;
         end;
      end if;

      Fill (Target, Clip, Clip, To_Pixel (Background));

      if Root /= No_Node then
         Draw_Node (Item, Target, Root, 0, 0, Clip);
      end if;
   end Draw;

   ------------------
   -- Draw_Control --
   ------------------

   procedure Draw_Control
     (Item    : Page;
      Target  : Rose.Drawing.Bitmap;
      Node    : Node_Id;
      Content : Rectangle;
      Clip    : Rectangle)
   is
      S      : constant Computed_Style := Item.Styles (Positive (Node));
      Inner  : constant Rectangle := Intersection (Clip, Content);
      Ink    : constant Pixel := To_Pixel (S.Color);
      Bold   : constant Boolean := S.Font_Weight = Css.Bold;
      Italic : constant Boolean := S.Font_Style = Css.Italic;
      Line   : constant Positive := Rose.UI.Fonts.Line_Height;
      Text_Y : constant Integer :=
        Content.Y + (Content.Height - Line) / 2;
      States : constant Css.Pseudo_Class_Set := Item.States (Positive (Node));

      procedure Caret (X, Y : Integer);
      --  A caret before X, Y, if the control has the focus.

      -----------
      -- Caret --
      -----------

      procedure Caret (X, Y : Integer) is
      begin
         if States (Css.Focus) then
            Fill (Target, Inner, (X, Y, 1, Line), Ink);
         end if;
      end Caret;

   begin
      if Is_Empty (Inner) then
         return;
      end if;

      case Item.Doc.Kind (Node) is
         when Input_Element =>
            declare
               Kind  : constant String :=
                 Item.Doc.Attribute (Node, Type_Attribute);
               Value : constant String :=
                 Item.Doc.Attribute (Node, Value_Attribute);
            begin
               if Kind = "checkbox" then
                  if States (Css.Checked) then
                     for I in 0 .. 2 loop
                        Fill (Target, Inner,
                              (Content.X + 2 + I, Content.Y + 5 + I, 1, 2),
                              Ink);
                     end loop;
                     for I in 0 .. 5 loop
                        Fill (Target, Inner,
                              (Content.X + 5 + I, Content.Y + 7 - I, 1, 2),
                              Ink);
                     end loop;
                  end if;

               elsif Kind = "radio" then
                  if States (Css.Checked) then
                     declare
                        CX : constant Integer :=
                          Content.X + Content.Width / 2;
                        CY : constant Integer :=
                          Content.Y + Content.Height / 2;
                     begin
                        Fill (Target, Inner, (CX - 1, CY - 3, 2, 1), Ink);
                        Fill (Target, Inner, (CX - 2, CY - 2, 4, 1), Ink);
                        Fill (Target, Inner, (CX - 3, CY - 1, 6, 2), Ink);
                        Fill (Target, Inner, (CX - 2, CY + 1, 4, 1), Ink);
                        Fill (Target, Inner, (CX - 1, CY + 2, 2, 1), Ink);
                     end;
                  end if;

               elsif Value = "" then
                  Draw_Text
                    (Target, Inner, Content.X, Text_Y,
                     Item.Doc.Attribute (Node, Placeholder_Attribute),
                     Placeholder_Colour, Bold, Italic);
                  Caret (Content.X, Text_Y);

               else
                  declare
                     Shown : String (1 .. Rose.UI.Fonts.Width (Value)
                                     / Rose.UI.Fonts.Width ("*"));
                  begin
                     if Kind = "password" then
                        Shown := (others => '*');
                        Draw_Text (Target, Inner, Content.X, Text_Y, Shown,
                                   Ink, Bold, Italic);
                     else
                        Draw_Text (Target, Inner, Content.X, Text_Y, Value,
                                   Ink, Bold, Italic);
                     end if;
                  end;
                  Caret (Content.X + Rose.UI.Fonts.Width (Value), Text_Y);
               end if;
            end;

         when Textarea_Element =>
            declare
               Text  : constant String := Element_Text (Item.Doc, Node);
               First : Positive := Text'First;
               Y     : Integer := Content.Y;
               X     : Integer := Content.X;
            begin
               for I in Text'Range loop
                  if Text (I) = ASCII.LF then
                     Draw_Text (Target, Inner, Content.X, Y,
                                Text (First .. I - 1), Ink, Bold, Italic);
                     First := I + 1;
                     Y := Y + Line;
                  end if;
               end loop;
               Draw_Text (Target, Inner, Content.X, Y,
                          Text (First .. Text'Last), Ink, Bold, Italic);
               X := X + Rose.UI.Fonts.Width (Text (First .. Text'Last));
               Caret (X, Y);
            end;

         when Select_Element =>
            if not Is_List_Box (Item.Doc, Node) then
               declare
                  Child  : Node_Id := Item.Doc.First_Child (Node);
                  Chosen : Node_Id := No_Node;
               begin
                  while Child /= No_Node loop
                     if Item.Doc.Is_Element (Child)
                       and then Item.Doc.Kind (Child) = Option_Element
                     then
                        if Chosen = No_Node then
                           Chosen := Child;
                        end if;
                        if Item.States (Positive (Child)) (Css.Checked) then
                           Chosen := Child;
                           exit;
                        end if;
                     end if;
                     Child := Item.Doc.Next_Sibling (Child);
                  end loop;

                  if Chosen /= No_Node then
                     Draw_Text
                       (Target, Inner, Content.X, Text_Y,
                        Collapse (Element_Text (Item.Doc, Chosen)),
                        Ink, Bold, Italic);
                  end if;

                  declare
                     X0 : constant Integer :=
                       Content.X + Content.Width - Arrow_Width - 2;
                     Y0 : constant Integer :=
                       Content.Y + (Content.Height - 4) / 2;
                  begin
                     for Row in 0 .. 3 loop
                        Fill (Target, Inner,
                              (X0 + Row, Y0 + Row, Arrow_Width - 2 * Row, 1),
                              Ink);
                     end loop;
                  end;
               end;
            end if;

         when Progress_Element =>
            if Item.Doc.Has_Attribute (Node, Value_Attribute) then
               declare
                  Value   : constant Integer := Hundredths_Of
                    (Item.Doc.Attribute (Node, Value_Attribute), 0);
                  Maximum : constant Integer := Hundredths_Of
                    (Item.Doc.Attribute (Node, Max_Attribute), 100);
               begin
                  if Maximum > 0 and then Value > 0 then
                     Fill (Target, Inner,
                           (Content.X, Content.Y,
                            Integer
                              (Long_Long_Integer (Content.Width)
                               * Long_Long_Integer
                                   (Integer'Min (Value, Maximum))
                               / Long_Long_Integer (Maximum)),
                            Content.Height),
                           Ink);
                  end if;
               end;
            end if;

         when Img_Element | Canvas_Element =>
            if Item.Rasters.Contains (Node) then
               Draw_Raster (Target, Inner, Content,
                            Item.Rasters.Element (Node).all);
            end if;

         when others =>
            null;
      end case;
   end Draw_Control;

   ---------------
   -- Draw_Node --
   ---------------

   procedure Draw_Node
     (Item   : Page;
      Target : Rose.Drawing.Bitmap;
      Node   : Node_Id;
      DX, DY : Integer;
      Clip   : Rectangle)
   is
      B       : constant Rose.UI.Boxes.Box :=
        Item.Boxes (Positive (Node));
      S       : constant Computed_Style := Item.Styles (Positive (Node));
      Visible : constant Boolean := S.Visibility = Css.Visible;
   begin
      if not B.Shown or else Is_Empty (Clip) then
         return;
      end if;

      if not Item.Doc.Is_Element (Node) then
         if Visible then
            for F of B.Fragments loop
               Draw_Text
                 (Target, Clip, F.X + DX, F.Y + DY,
                  Ada.Strings.Unbounded.To_String (F.Text),
                  To_Pixel (S.Color), S.Font_Weight = Css.Bold,
                  S.Font_Style = Css.Italic);
            end loop;
         end if;
         return;
      end if;

      declare
         Outer : constant Rectangle := Translate (B.Border_Box, DX, DY);
      begin
         if Visible then
            if Is_Opaque (S.Background_Color) then
               Fill (Target, Clip, Outer, To_Pixel (S.Background_Color));
            end if;

            for Edge in Side loop
               if B.Border (Edge) > 0
                 and then S.Border_Style (Edge) = Css.Solid
                 and then Is_Opaque (S.Border_Color (Edge))
               then
                  Fill
                    (Target, Clip,
                     (case Edge is
                         when Top    =>
                           (Outer.X, Outer.Y, Outer.Width, B.Border (Top)),
                         when Bottom =>
                           (Outer.X,
                            Outer.Y + Outer.Height - B.Border (Bottom),
                            Outer.Width, B.Border (Bottom)),
                         when Left   =>
                           (Outer.X, Outer.Y, B.Border (Left), Outer.Height),
                         when Right  =>
                           (Outer.X + Outer.Width - B.Border (Right),
                            Outer.Y, B.Border (Right), Outer.Height)),
                     To_Pixel (S.Border_Color (Edge)));
               end if;
            end loop;

            Draw_Control
              (Item, Target, Node, Translate (Content_Box (B), DX, DY), Clip);
         end if;

         declare
            Child_Clip : Rectangle := Clip;
            Child_DX   : Integer := DX;
            Child_DY   : Integer := DY;
            Child      : Node_Id := Item.Doc.First_Child (Node);
         begin
            if B.Clips then
               Child_Clip := Intersection
                 (Clip, Translate (Client_Box (B), DX, DY));
               Child_DX := DX - B.Scroll_X;
               Child_DY := DY - B.Scroll_Y;
            end if;

            while Child /= No_Node loop
               Draw_Node (Item, Target, Child, Child_DX, Child_DY,
                          Child_Clip);
               Child := Item.Doc.Next_Sibling (Child);
            end loop;
         end;

         if Visible then
            Draw_Scroll_Bars (Target, B, DX, DY, Clip);
         end if;
      end;
   end Draw_Node;

   -----------------
   -- Draw_Raster --
   -----------------

   procedure Draw_Raster
     (Target  : Rose.Drawing.Bitmap;
      Clip    : Rectangle;
      Area    : Rectangle;
      Picture : Raster)
   is
      Visible : constant Rectangle := Intersection (Clip, Area);
   begin
      if Picture.Width = 0 or else Picture.Height = 0
        or else Is_Empty (Visible)
      then
         return;
      end if;

      for Y in Visible.Y .. Visible.Y + Visible.Height - 1 loop
         declare
            Source_Y : constant Natural :=
              (Y - Area.Y) * Picture.Height / Area.Height;
         begin
            for X in Visible.X .. Visible.X + Visible.Width - 1 loop
               declare
                  Source_X : constant Natural :=
                    (X - Area.X) * Picture.Width / Area.Width;
                  P        : constant Pixel :=
                    Picture.Pixels (Source_Y * Picture.Width + Source_X + 1);
                  Alpha    : constant Pixel :=
                    (if Picture.Alpha then P / 2 ** 24 else 255);
               begin
                  if Alpha = 255 then
                     Rose.Drawing.Set (Target, X, Y, P and 16#FF_FFFF#);
                  elsif Alpha > 0 then
                     declare
                        Back   : constant Pixel :=
                          Rose.Drawing.Get (Target, X, Y);
                        Result : Pixel := 0;
                     begin
                        for Shift in 0 .. 2 loop
                           declare
                              Unit : constant Pixel := 2 ** (8 * Shift);
                              Over : constant Pixel := P / Unit mod 256;
                              Under : constant Pixel := Back / Unit mod 256;
                           begin
                              Result := Result
                                + ((Over * Alpha + Under * (255 - Alpha)
                                    + 127) / 255) * Unit;
                           end;
                        end loop;
                        Rose.Drawing.Set (Target, X, Y, Result);
                     end;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Draw_Raster;

   ----------------------
   -- Draw_Scroll_Bars --
   ----------------------

   procedure Draw_Scroll_Bars
     (Target : Rose.Drawing.Bitmap;
      Item   : Rose.UI.Boxes.Box;
      DX, DY : Integer;
      Clip   : Rectangle)
   is
      Inner  : constant Rectangle := Translate (Padding_Box (Item), DX, DY);
      Client : constant Rectangle := Translate (Client_Box (Item), DX, DY);
   begin
      if Item.Vertical_Bar then
         declare
            Track : constant Rectangle :=
              (Client.X + Client.Width, Inner.Y, Scroll_Bar_Size,
               Client.Height);
            Size  : constant Natural :=
              Natural'Min
                (Natural'Max
                   (Min_Thumb,
                    Track.Height * Client.Height
                    / Natural'Max (Item.Scroll_Height, 1)),
                 Track.Height);
            Top   : constant Integer :=
              Track.Y
              + (if Max_Scroll_Y (Item) > 0
                 then (Track.Height - Size) * Item.Scroll_Y
                      / Max_Scroll_Y (Item)
                 else 0);
         begin
            Fill (Target, Clip, Track, Track_Colour);
            Fill (Target, Clip,
                  (Track.X + 2, Top, Scroll_Bar_Size - 4, Size),
                  Thumb_Colour);
         end;
      end if;

      if Item.Horizontal_Bar then
         declare
            Track : constant Rectangle :=
              (Inner.X, Client.Y + Client.Height, Client.Width,
               Scroll_Bar_Size);
            Size  : constant Natural :=
              Natural'Min
                (Natural'Max
                   (Min_Thumb,
                    Track.Width * Client.Width
                    / Natural'Max (Item.Scroll_Width, 1)),
                 Track.Width);
            Start : constant Integer :=
              Track.X
              + (if Max_Scroll_X (Item) > 0
                 then (Track.Width - Size) * Item.Scroll_X
                      / Max_Scroll_X (Item)
                 else 0);
         begin
            Fill (Target, Clip, Track, Track_Colour);
            Fill (Target, Clip,
                  (Start, Track.Y + 2, Size, Scroll_Bar_Size - 4),
                  Thumb_Colour);
         end;
      end if;

      if Item.Vertical_Bar and then Item.Horizontal_Bar then
         Fill (Target, Clip,
               (Client.X + Client.Width, Client.Y + Client.Height,
                Scroll_Bar_Size, Scroll_Bar_Size),
               Track_Colour);
      end if;
   end Draw_Scroll_Bars;

   ---------------
   -- Draw_Text --
   ---------------

   procedure Draw_Text
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      X, Y   : Integer;
      Text   : String;
      Colour : Pixel;
      Bold   : Boolean;
      Italic : Boolean)
   is
      Line : constant Positive := Rose.UI.Fonts.Line_Height;
      Pen  : Integer := X;
      I    : Positive := Text'First;
   begin
      if Is_Empty (Clip)
        or else Y >= Clip.Y + Clip.Height or else Y + Line <= Clip.Y
      then
         return;
      end if;

      while I <= Text'Last loop
         declare
            Lead   : constant Natural := Character'Pos (Text (I));
            Length : constant Positive :=
              (if Lead in 16#C0# .. 16#DF# then 2
               elsif Lead in 16#E0# .. 16#EF# then 3
               elsif Lead in 16#F0# .. 16#F7# then 4
               else 1);
            Last   : constant Positive :=
              Integer'Min (I + Length - 1, Text'Last);
            Code   : Natural :=
              (case Length is
                  when 2 => Lead mod 32,
                  when 3 => Lead mod 16,
                  when 4 => Lead mod 8,
                  when others => Lead);
            Width  : constant Natural :=
              Rose.UI.Fonts.Width (Text (I .. Last));
         begin
            for J in I + 1 .. Last loop
               Code := Code * 64 + Character'Pos (Text (J)) mod 64;
            end loop;

            if Width > 0
              and then Pen < Clip.X + Clip.Width
              and then Pen + Width + 4 > Clip.X
            then
               if Code <= 255 then
                  declare
                     Glyph : constant Font.Glyph :=
                       Font.Glyphs (Character'Val (Code));
                  begin
                     for Row in Glyph'Range loop
                        declare
                           Slant : constant Natural :=
                             (if Italic then (Glyph'Last - Row) / 5 else 0);
                        begin
                           for Column in 0 .. 7 loop
                              if (Glyph (Row) and 2 ** (7 - Column)) /= 0
                              then
                                 Plot (Target, Clip, Pen + Column + Slant,
                                       Y + Row, Colour);
                                 if Bold then
                                    Plot (Target, Clip,
                                          Pen + Column + Slant + 1,
                                          Y + Row, Colour);
                                 end if;
                              end if;
                           end loop;
                        end;
                     end loop;
                  end;
               else
                  Fill (Target, Clip, (Pen + 1, Y + 2, Width - 2, 1), Colour);
                  Fill (Target, Clip, (Pen + 1, Y + 13, Width - 2, 1),
                        Colour);
                  Fill (Target, Clip, (Pen + 1, Y + 2, 1, 12), Colour);
                  Fill (Target, Clip, (Pen + Width - 2, Y + 2, 1, 12),
                        Colour);
               end if;
            end if;

            Pen := Pen + Width;
            I := Last + 1;
         end;
      end loop;
   end Draw_Text;

   ------------------
   -- Element_Text --
   ------------------

   function Element_Text (Doc : Document; Node : Node_Id) return String is
      use Ada.Strings.Unbounded;
      Result : Unbounded_String;
      Child  : Node_Id := Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Doc.Is_Element (Child) then
            Append (Result, Element_Text (Doc, Child));
         else
            Append (Result, Doc.Text (Child));
         end if;
         Child := Doc.Next_Sibling (Child);
      end loop;
      return To_String (Result);
   end Element_Text;

   ----------
   -- Fill --
   ----------

   procedure Fill
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      Area   : Rectangle;
      Colour : Pixel)
   is
      Cut : constant Rectangle := Intersection (Area, Clip);
   begin
      if not Is_Empty (Cut) then
         Rose.Drawing.Fill
           (Target, (Cut.X, Cut.Y, Cut.Width, Cut.Height), Colour);
      end if;
   end Fill;

   -------------------
   -- Hundredths_Of --
   -------------------

   function Hundredths_Of
     (Text    : String;
      Default : Integer)
      return Integer
   is
      Result   : Integer := 0;
      Decimals : Integer := -1;
   begin
      if Text'Length = 0 or else Text'Length > 9 then
         return Default;
      end if;

      for Ch of Text loop
         if Ch = '.' and then Decimals < 0 then
            Decimals := 0;
         elsif Ch in '0' .. '9' then
            if Decimals < 2 then
               Result := Result * 10 + Character'Pos (Ch)
                 - Character'Pos ('0');
               if Decimals >= 0 then
                  Decimals := Decimals + 1;
               end if;
            end if;
         else
            return Default;
         end if;
      end loop;

      for I in Integer'Max (Decimals, 0) .. 1 loop
         Result := Result * 10;
      end loop;
      return Result;
   end Hundredths_Of;

   -----------------
   -- Is_List_Box --
   -----------------

   function Is_List_Box (Doc : Document; Node : Node_Id) return Boolean is
      Text : constant String := Doc.Attribute (Node, Size_Attribute);
   begin
      return Text'Length in 1 .. 6
        and then (for all Ch of Text => Ch in '0' .. '9')
        and then Natural'Value (Text) > 1;
   end Is_List_Box;

   ----------
   -- Plot --
   ----------

   procedure Plot
     (Target : Rose.Drawing.Bitmap;
      Clip   : Rectangle;
      X, Y   : Integer;
      Colour : Pixel)
   is
   begin
      if Contains (Clip, X, Y) then
         Rose.Drawing.Set (Target, X, Y, Colour);
      end if;
   end Plot;

   ------------
   -- Redraw --
   ------------

   procedure Redraw
     (Item   : in out Page;
      Target : Rose.Drawing.Bitmap;
      Drawn  : out Rose.UI.Boxes.Rectangle_List)
   is
   begin
      Take_Damage (Item, Drawn);
      for Area of Drawn loop
         Draw (Item, Target, Area);
      end loop;
   end Redraw;

end Rose.UI.Pages.Painting;
