package body Rose.UI.Fonts is

   -----------
   -- Width --
   -----------

   function Width (Text : String) return Natural is
      Count : Natural := 0;
   begin
      for Ch of Text loop
         --  Every byte of UTF-8 starts a character, except the bytes
         --  that continue one, 2#10xx_xxxx#.

         if Character'Pos (Ch) not in 16#80# .. 16#BF# then
            Count := Count + 1;
         end if;
      end loop;
      return Count * 8;
   end Width;

end Rose.UI.Fonts;
