package body Net.Checksums is

   use Interfaces;

   function Fold (Total : Sum) return Sum;
   --  The carry out of the low 16 bits added back in.

   ---------
   -- Add --
   ---------

   function Add (Total : Sum; Data : Octets) return Sum is
      Words  : constant Index := (Data'Length + 1) / 2;
      Result : Sum := Total;
   begin
      for Word in 0 .. Words - 1 loop
         declare
            I    : constant Index := Data'First + 2 * Word;
            High : constant Sum := Sum (Data (I));
            Low  : constant Sum :=
              (if I < Data'Last then Sum (Data (I + 1)) else 0);
         begin
            Result := Fold (Result + High * 256 + Low);
         end;
      end loop;
      return Result;
   end Add;

   ------------
   -- Finish --
   ------------

   function Finish (Total : Sum) return Unsigned_16 is
   begin
      return not Unsigned_16 (Fold (Fold (Total)) and 16#FFFF#);
   end Finish;

   ----------
   -- Fold --
   ----------

   function Fold (Total : Sum) return Sum is
   begin
      return (Total and 16#FFFF#) + Total / 2 ** 16;
   end Fold;

end Net.Checksums;
