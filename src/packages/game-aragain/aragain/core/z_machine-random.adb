package body Z_Machine.Random is

   use Interfaces;

   procedure Step (State : in out Unsigned_32);
   --  Move State on by one step of xorshift32.

   ----------------------
   -- Make_Predictable --
   ----------------------

   procedure Make_Predictable
     (Item : in out Generator;
      Seed : Positive)
   is
   begin
      if Item.Mode = Random_Mode then
         Item.Random_State := Item.State;
      end if;

      if Seed < 1000 then
         Item.Mode := Counting_Mode;
         Item.Counter := 0;
         Item.Count_Limit := Seed;
      else
         Item.Mode := Seeded_Mode;
         Item.State := Unsigned_32 (Seed);
      end if;
   end Make_Predictable;

   -----------------
   -- Make_Random --
   -----------------

   procedure Make_Random (Item : in out Generator) is
   begin
      if Item.Mode /= Random_Mode then
         Item.State := Item.Random_State;
         Item.Mode := Random_Mode;
      end if;
   end Make_Random;

   ----------
   -- Next --
   ----------

   procedure Next
     (Item  : in out Generator;
      Limit : Positive;
      Value : out Positive)
   is
   begin
      case Item.Mode is
         when Counting_Mode =>
            Item.Counter := Item.Counter mod Item.Count_Limit + 1;
            Value := (Item.Counter - 1) mod Limit + 1;
         when Random_Mode | Seeded_Mode =>
            Step (Item.State);
            Value := Natural (Item.State mod Unsigned_32 (Limit)) + 1;
      end case;
   end Next;

   -----------
   -- Reset --
   -----------

   procedure Reset
     (Item : out Generator;
      Seed : Positive)
   is
   begin
      Item := (Mode         => Random_Mode,
               State        => Unsigned_32 (Seed),
               Random_State => Unsigned_32 (Seed),
               Counter      => 0,
               Count_Limit  => 1);
   end Reset;

   ----------
   -- Step --
   ----------

   procedure Step (State : in out Unsigned_32) is
   begin
      State := State xor Shift_Left (State, 13);
      State := State xor Shift_Right (State, 17);
      State := State xor Shift_Left (State, 5);
   end Step;

end Z_Machine.Random;
