package body Delve.Combat is

   ------------
   -- Attack --
   ------------

   function Attack
     (Dice      : in out Delve.Dice.Generator;
      To_Hit    : Integer;
      Defence   : Integer;
      Damage    : Delve.Dice.Throw;
      Damage_Up : Integer)
      return Outcome
   is
      D20      : constant Positive := Delve.Dice.Roll (Dice, 1, 20);
      Critical : constant Boolean := D20 = 20;
      Total    : Integer := Damage_Up;
   begin
      if D20 = 1
        or else (not Critical and then D20 + To_Hit < Defence)
      then
         return (Hit => False, Critical => False, Damage => 0);
      end if;

      for Die in 1 .. (if Critical then 2 else 1) * Damage.Count loop
         Total := Total + Delve.Dice.Roll (Dice, 1, Damage.Sides);
      end loop;

      return (Hit      => True,
              Critical => Critical,
              Damage   => Integer'Max (1, Total));
   end Attack;

end Delve.Combat;
