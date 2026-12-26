with Delve.Dice;

package Delve.Combat is

   --  Melee (#1040, #1273). An attack hits if d20 plus the attacker's
   --  bonus to hit is at least the target's Defence. A natural 1 always
   --  misses, and a natural 20 always hits, with twice the dice of damage.
   --  Damage is the dice plus the attacker's bonus to damage, and at
   --  least 1.

   type Outcome is record
      Hit      : Boolean := False;
      Critical : Boolean := False;
      Damage   : Natural := 0;
   end record;
   --  Whether an attack hit, whether it was a natural 20, and the damage
   --  it did: 0 for a miss, and at least 1 for a hit.

   function Attack
     (Dice      : in out Delve.Dice.Generator;
      To_Hit    : Integer;
      Defence   : Integer;
      Damage    : Delve.Dice.Throw;
      Damage_Up : Integer)
      return Outcome;
   --  Roll an attack with numbers from Dice: To_Hit is added to the d20,
   --  and Damage_Up to the dice of Damage.

end Delve.Combat;
