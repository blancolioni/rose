package body Rose.UI.Text is

   ------------
   -- Encode --
   ------------

   function Encode (Code : Code_Point) return String is
      C : constant Natural := Natural (Code);
   begin
      if C < 16#80# then
         return (1 => Character'Val (C));
      elsif C < 16#800# then
         return (Character'Val (16#C0# + C / 64),
                 Character'Val (16#80# + C mod 64));
      elsif C < 16#1_0000# then
         return (Character'Val (16#E0# + C / 4096),
                 Character'Val (16#80# + C / 64 mod 64),
                 Character'Val (16#80# + C mod 64));
      else
         return (Character'Val (16#F0# + C / 262_144),
                 Character'Val (16#80# + C / 4096 mod 64),
                 Character'Val (16#80# + C / 64 mod 64),
                 Character'Val (16#80# + C mod 64));
      end if;
   end Encode;

   -------------------
   -- First_Invalid --
   -------------------

   function First_Invalid (Text : String) return Natural is
      Index : Positive := Text'First;
   begin
      while Index <= Text'Last loop
         declare
            Lead   : constant Natural := Character'Pos (Text (Index));
            Length : Natural;
            Code   : Natural;
            Least  : Natural;
         begin
            if Lead < 16#80# then
               Length := 1;
               Code := Lead;
               Least := 0;
            elsif Lead in 16#C0# .. 16#DF# then
               Length := 2;
               Code := Lead - 16#C0#;
               Least := 16#80#;
            elsif Lead in 16#E0# .. 16#EF# then
               Length := 3;
               Code := Lead - 16#E0#;
               Least := 16#800#;
            elsif Lead in 16#F0# .. 16#F4# then
               Length := 4;
               Code := Lead - 16#F0#;
               Least := 16#1_0000#;
            else
               return Index;
            end if;

            if Index > Text'Last - Length + 1 then
               return Index;
            end if;

            for I in Index + 1 .. Index + Length - 1 loop
               declare
                  Next : constant Natural := Character'Pos (Text (I));
               begin
                  if Next not in 16#80# .. 16#BF# then
                     return Index;
                  end if;
                  Code := Code * 64 + Next - 16#80#;
               end;
            end loop;

            if Code < Least
              or else Code > 16#10_FFFF#
              or else Code in 16#D800# .. 16#DFFF#
            then
               return Index;
            end if;

            exit when Index > Text'Last - Length;
            Index := Index + Length;
         end;
      end loop;
      return 0;
   end First_Invalid;

end Rose.UI.Text;
