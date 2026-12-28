with Ada.Containers.Vectors;

with Delve.Dice;
with Delve.Levels;

package Delve.Monsters is

   --  The monsters of a level (#1273). For now the only kind is the rat,
   --  which comes in packs.

   type Monster_Kind is (Rat);

   type Monster_Stats is record
      Hit_Points : Positive;
      Defence    : Positive;
      To_Hit     : Integer;
      Damage     : Delve.Dice.Throw;
      Speed      : Positive;
   end record;
   --  What a kind of monster starts with: its hit points, the Defence an
   --  attack on it must roll, what it adds to its own attack rolls, the
   --  dice of its damage, and the energy it gains each tick.

   Stats : constant array (Monster_Kind) of Monster_Stats :=
     (Rat => (Hit_Points => 3,
              Defence    => 11,
              To_Hit     => 2,
              Damage     => (Count => 1, Sides => 3),
              Speed      => 100));

   function Name (Kind : Monster_Kind) return String
   is (case Kind is
          when Rat => "rat");
   --  What Kind is called in a message: "the rat".

   function Symbol (Kind : Monster_Kind) return Character
   is (case Kind is
          when Rat => 'r');
   --  The character a monster of Kind is drawn with.

   function Attack_Verb (Kind : Monster_Kind) return String
   is (case Kind is
          when Rat => "bites");
   --  What a monster of Kind does when it hits: "the rat bites you".

   type Monster is record
      Kind       : Monster_Kind := Rat;
      Place      : Delve.Levels.Position;
      Hit_Points : Natural := 0;
      Energy     : Natural := 0;
      Awake      : Boolean := False;
   end record;
   --  A monster on the level. It acts when its Energy reaches 100. Until
   --  it is Awake it wanders; once it has seen the player, it comes for
   --  them.

   package Monster_Vectors is
     new Ada.Containers.Vectors (Positive, Monster);

   subtype Monster_List is Monster_Vectors.Vector;

   Packs         : constant := 2;
   Min_Pack_Size : constant := 3;
   Max_Pack_Size : constant := 5;

   procedure Place
     (Map      : Delve.Levels.Level;
      Dice     : in out Delve.Dice.Generator;
      Monsters : out Monster_List);
   --  Put the monsters of Map in Monsters, with numbers from Dice: Packs
   --  packs of rats, each of Min_Pack_Size to Max_Pack_Size rats on the
   --  floor of a room of its own. No rat is in the room the player starts
   --  in, on the stairs, or on another rat. The same numbers place the
   --  same monsters.

   function Monster_At
     (Monsters : Monster_List;
      Place    : Delve.Levels.Position)
      return Natural;
   --  The index in Monsters of the monster on Place, or 0 if there is
   --  none.

end Delve.Monsters;
