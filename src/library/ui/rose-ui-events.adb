package body Rose.UI.Events is

   use Rose.Words;

   function Signed (Word : Rose.Words.Word_32) return Integer
   is (if Word < 2 ** 31 then Integer (Word)
       else Integer (Word - 2 ** 31) - 2 ** 30 - 2 ** 30);
   --  Word as an Integer_32.

   ------------
   -- Decode --
   ------------

   function Decode
     (Kind, First, Second, Third : Rose.Words.Word_32)
      return Input
   is
   begin
      case Kind is
         when 1 =>
            if Word (First) > Rose.Keys.Key_Code'Last then
               return (others => <>);
            end if;
            return Key (Rose.Keys.Key_Code (First),
                        Rose.Keys.Modifier_Set (Second mod 8));
         when 2 =>
            return Pointer
              (Signed (First), Signed (Second),
               Natural (Third mod 2 ** 16));
         when 3 =>
            return Focus (First /= 0);
         when 4 =>
            return Size (Natural (First mod 2 ** 16),
                         Natural (Second mod 2 ** 16));
         when 5 =>
            return Wheel (Signed (First));
         when 6 =>
            return Close;
         when others =>
            return (others => <>);
      end case;
   end Decode;

end Rose.UI.Events;
