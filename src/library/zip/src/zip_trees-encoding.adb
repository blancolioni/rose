package body Zip_Trees.Encoding is

   -----------------
   -- Valid_UTF_8 --
   -----------------

   function Valid_UTF_8 (Text : String) return Boolean is
      Index : Natural := Text'First;
   begin
      while Index <= Text'Last loop
         declare
            Lead  : constant Natural := Character'Pos (Text (Index));
            Count : Natural;
            Point : Natural;
            Least : Natural;
         begin
            if Lead < 16#80# then
               Count := 0;
               Point := Lead;
               Least := 0;
            elsif Lead in 16#C0# .. 16#DF# then
               Count := 1;
               Point := Lead - 16#C0#;
               Least := 16#80#;
            elsif Lead in 16#E0# .. 16#EF# then
               Count := 2;
               Point := Lead - 16#E0#;
               Least := 16#800#;
            elsif Lead in 16#F0# .. 16#F4# then
               Count := 3;
               Point := Lead - 16#F0#;
               Least := 16#1_0000#;
            else
               return False;
            end if;

            if Index + Count > Text'Last then
               return False;
            end if;

            for Next in Index + 1 .. Index + Count loop
               declare
                  Byte : constant Natural := Character'Pos (Text (Next));
               begin
                  if Byte not in 16#80# .. 16#BF# then
                     return False;
                  end if;
                  Point := Point * 64 + Byte - 16#80#;
               end;
            end loop;

            if Point < Least
              or else Point in 16#D800# .. 16#DFFF#
              or else Point > 16#10_FFFF#
            then
               return False;
            end if;

            Index := Index + Count + 1;
         end;
      end loop;
      return True;
   end Valid_UTF_8;

end Zip_Trees.Encoding;
