package body Delve.Dice is

   -----------
   -- Reset --
   -----------

   procedure Reset
     (Dice : in out Generator;
      Seed : Natural)
   is
   begin
      Natural_Random.Reset (Dice.Numbers, Seed);
   end Reset;

   ----------
   -- Roll --
   ----------

   function Roll
     (Dice : in out Generator;
      Low  : Integer;
      High : Integer)
      return Integer
   is
      Span  : constant Positive := High - Low + 1;
      Limit : constant Natural := Natural'Last - Natural'Last mod Span;
      --  The draws below Limit fall evenly on each of the Span numbers.
      --  The few at or above it would favour the low ones, so they are
      --  drawn again.
      Draw  : Natural;
   begin
      loop
         Draw := Natural_Random.Random (Dice.Numbers);
         exit when Draw < Limit;
      end loop;
      return Low + Draw mod Span;
   end Roll;

end Delve.Dice;
