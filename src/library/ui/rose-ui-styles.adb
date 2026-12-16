package body Rose.UI.Styles is

   -----------
   -- Image --
   -----------

   function Image (Item : Length) return String is
   begin
      case Item.Kind is
         when Pixels =>
            return Image (Value'(Length_Value,
                                 Hundredths (Item.Size) * 100));
         when Percentage =>
            return Image (Value'(Percentage_Value, Item.Percent));
         when Auto =>
            return "auto";
         when None =>
            return "none";
      end case;
   end Image;

   -------------
   -- Inherit --
   -------------

   function Inherit (Parent : Computed_Style) return Computed_Style is
      Result : Computed_Style := Initial;
   begin
      Result.Color := Parent.Color;
      Result.Font_Weight := Parent.Font_Weight;
      Result.Font_Style := Parent.Font_Style;
      Result.Text_Align := Parent.Text_Align;
      Result.White_Space := Parent.White_Space;
      Result.Cursor := Parent.Cursor;
      Result.Visibility := Parent.Visibility;
      return Result;
   end Inherit;

   ---------------
   -- To_Pixels --
   ---------------

   function To_Pixels (Amount : Hundredths) return Integer is
   begin
      if Amount >= 0 then
         return Integer ((Amount + 50) / 100);
      else
         return -Integer ((50 - Amount) / 100);
      end if;
   end To_Pixels;

end Rose.UI.Styles;
