package body Z_Machine is

   ---------
   -- Hex --
   ---------

   function Hex (Value : Natural) return String is
      Digits_Text : constant String := "0123456789ABCDEF";
      Result      : String (1 .. 8);
      First       : Positive := Result'Last + 1;
      Rest        : Natural := Value;
   begin
      loop
         First := First - 1;
         Result (First) := Digits_Text (Rest mod 16 + 1);
         Rest := Rest / 16;
         exit when Rest = 0;
      end loop;
      return "$" & Result (First .. Result'Last);
   end Hex;

end Z_Machine;
