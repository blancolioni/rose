with Ada.Command_Line;
with Ada.Text_IO;

with Interfaces;
with System.Storage_Elements;

with Random.Engines;
with Rose.Random;
with Test_Random_Feed;

--  The tests of the random driver's pool and generator (#1873, ADR
--  0016), with fixed input, on the host: "make test-random" at the top.

procedure Test_Random is

   use Interfaces;
   use System.Storage_Elements;
   use Random.Engines;

   Failures : Natural := 0;

   subtype Bytes_32 is Storage_Array (1 .. 32);

   procedure Check
     (Name   : String;
      Passed : Boolean);

   function Filled (Value : Storage_Element) return Bytes_32
   is ((others => Value));

   function Next (Item : in out Engine) return Bytes_32;
   --  Read 32 bytes.

   function Seeded_Engine (Value : Storage_Element) return Engine;
   --  An engine seeded with 32 bytes of Value from the processor.

   -----------
   -- Check --
   -----------

   procedure Check
     (Name   : String;
      Passed : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS random-" & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL random-" & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   ----------
   -- Next --
   ----------

   function Next (Item : in out Engine) return Bytes_32 is
      Result : Bytes_32;
   begin
      Read (Item, Result);
      return Result;
   end Next;

   -------------------
   -- Seeded_Engine --
   -------------------

   function Seeded_Engine (Value : Storage_Element) return Engine is
      Result : Engine;
      Seeded : Boolean;
   begin
      Add_Trusted (Result, Filled (Value), 256, 1, Seeded);
      return Result;
   end Seeded_Engine;

begin

   --  A feed's credit: one bit for each four bytes, and 64 bits a second.

   declare
      E      : Engine;
      Seeded : Boolean;
      Seen   : Boolean := False;
   begin
      Check ("new-unseeded", not Is_Seeded (E) and then Credit (E) = 0);

      Add_Credited (E, 1, (1 .. 8 => 7), 100, 1, 0, Seeded);
      Check ("clamp-by-bytes", Credit (E) = 2 and then not Seeded);

      for I in 1 .. 100 loop
         Add_Credited
           (E, 1, (1 .. 64 => Storage_Element (I)), 16, 2, 50, Seeded);
         Seen := Seen or else Seeded;
      end loop;
      Check ("clamp-per-second", Credit (E) = 64 and then not Seen);

      for Second in 1 .. 2 loop
         for I in 1 .. 4 loop
            Add_Credited
              (E, 1, (1 .. 64 => 1), 16, 3,
               Unsigned_64 (Second) * 100 + Unsigned_64 (I), Seeded);
            Seen := Seen or else Seeded;
         end loop;
      end loop;
      Check ("not-seeded-at-192", Credit (E) = 192 and then not Seen
             and then not Is_Seeded (E));

      for I in 1 .. 4 loop
         Add_Credited
           (E, 2, (1 .. 64 => 1), 16, 4, 250 + Unsigned_64 (I), Seeded);
         Seen := Seen or else Seeded;
      end loop;
      Check ("seeded-at-256", Seen and then Is_Seeded (E)
             and then Credit (E) = 0);
      Check ("first-interval", Interval (E) = First_Interval);
   end;

   --  Four feeds in the same second seed it; one can't.

   declare
      E      : Engine;
      Seeded : Boolean := False;
   begin
      for Feed in Feed_Number range 1 .. 4 loop
         Add_Credited (E, Feed, (1 .. 256 => 9), 64, 5, 10, Seeded);
      end loop;
      Check ("four-feeds-seed", Seeded and then Is_Seeded (E));
   end;

   --  The sink and the driver's own input are never credited.

   declare
      E      : Engine;
   begin
      for I in 1 .. 1000 loop
         Add (E, 0, (1 .. 64 => Storage_Element (I mod 256)),
              Unsigned_64 (I));
      end loop;
      Check ("sink-uncredited", Credit (E) = 0 and then not Is_Seeded (E));
   end;

   --  The processor's generator: up to 8 bits a byte.

   declare
      E      : Engine;
      Seeded : Boolean;
   begin
      Add_Trusted (E, (1 .. 31 => 1), 256, 1, Seeded);
      Check ("trusted-clamped", Credit (E) = 248 and then not Seeded);
      Add_Trusted (E, (1 .. 1 => 2), 8, 2, Seeded);
      Check ("trusted-seeds", Seeded and then Is_Seeded (E));
   end;

   --  Reading: never the same bytes twice, and the same input gives the
   --  same output, so that the other tests mean something.

   declare
      A : Engine := Seeded_Engine (1);
      B : Engine := Seeded_Engine (1);
      C : Engine := Seeded_Engine (2);
      A1 : constant Bytes_32 := Next (A);
      A2 : constant Bytes_32 := Next (A);
      B1 : constant Bytes_32 := Next (B);
      C1 : constant Bytes_32 := Next (C);
   begin
      Check ("reads-differ", A1 /= A2);
      Check ("deterministic", A1 = B1);
      Check ("input-matters", A1 /= C1);
      Check ("not-zeros", A1 /= Filled (0));
   end;

   declare
      A    : Engine := Seeded_Engine (1);
      Big  : Storage_Array (1 .. Max_Read);
      Big2 : Storage_Array (1 .. Max_Read);
   begin
      Read (A, Big);
      Read (A, Big2);
      Check ("max-read", Big /= Big2
             and then Big (1 .. 32) /= Big (Max_Read - 31 .. Max_Read));
   end;

   --  A restore: what the checkpoint's copy gives after it is not what
   --  the running engine gave, even with the same input.

   declare
      Running    : Engine := Seeded_Engine (3);
      Checkpoint : Engine := Running;
      Other      : Engine := Running;
      Seeded     : Boolean;
      Before     : constant Bytes_32 := Next (Running);
   begin
      Restored (Checkpoint, Filled (5));
      Check ("restore-unseeded",
             not Is_Seeded (Checkpoint) and then Credit (Checkpoint) = 0
             and then Generation (Checkpoint) = Generation (Running) + 1);
      Add_Trusted (Checkpoint, Filled (3), 256, 1, Seeded);
      Check ("restore-reseeds", Seeded);
      Check ("restore-differs", Next (Checkpoint) /= Before);

      Restored (Other, Filled (6));
      Add_Trusted (Other, Filled (3), 256, 1, Seeded);
      Restored (Running, Filled (5));
      Add_Trusted (Running, Filled (3), 256, 1, Seeded);
      Check ("restore-fresh-matters", Next (Other) /= Next (Running));
   end;

   --  A restore takes the credit that was in the pool too.

   declare
      E      : Engine;
      Seeded : Boolean;
   begin
      Add_Trusted (E, (1 .. 16 => 1), 128, 1, Seeded);
      Restored (E, Filled (1));
      Add_Trusted (E, (1 .. 16 => 1), 128, 1, Seeded);
      Check ("restore-clears-credit", not Seeded and then Credit (E) = 128);
   end;

   --  Reseeding and mixing change the key.

   declare
      A : Engine := Seeded_Engine (4);
      B : Engine := A;
      C : Engine := A;
   begin
      Add (B, 0, (1 .. 4 => 1), 1);
      Reseed (B);
      Mix (C, Filled (8));
      declare
         A1 : constant Bytes_32 := Next (A);
      begin
         Check ("reseed-differs", Next (B) /= A1);
         Check ("mix-differs", Next (C) /= A1);
      end;
   end;

   --  The schedule: one second, doubling, up to a minute.

   declare
      E        : Engine := Seeded_Engine (1);
      Expected : constant array (1 .. 8) of Natural :=
                   (1_000, 2_000, 4_000, 8_000, 16_000, 32_000,
                    60_000, 60_000);
      Good     : Boolean := True;
   begin
      for I in Expected'Range loop
         Good := Good and then Interval (E) = Expected (I);
         Reseed (E);
      end loop;
      Check ("schedule", Good);

      Restored (E, Filled (1));
      Check ("restore-schedule", Interval (E) = First_Interval);
   end;

   --  Rose.Random with a source (#1876): Fill_Secret reads it, and
   --  fails without it; Fill falls back when it refuses.

   declare
      Item    : Storage_Array (1 .. 4);
      Success : Boolean;
   begin
      Rose.Random.Fill_Secret (Item, Success);
      Check ("secret-needs-source",
             not Success and then Item = (1 .. 4 => 0)
             and then not Rose.Random.Has_Service);

      Rose.Random.Set_Source (Test_Random_Feed.Read'Access);
      Test_Random_Feed.Give ((1, 2, 3, 4));
      Rose.Random.Fill_Secret (Item, Success);
      Check ("secret-reads-source",
             Success and then Item = (1, 2, 3, 4)
             and then Rose.Random.Has_Service);

      Test_Random_Feed.Refuse;
      Rose.Random.Fill_Secret (Item, Success);
      Check ("secret-refused", not Success and then Item = (1 .. 4 => 0));
      Rose.Random.Fill (Item);
      Check ("fill-falls-back", True);
   end;

   --  Uniform: a word that would favour some values is drawn again. For
   --  3 values, 2 ** 32 mod 3 = 1, so the word 0 is drawn again, and 5
   --  gives 5 mod 3 = 2.

   Test_Random_Feed.Give ((0, 0, 0, 0, 0, 0, 0, 5));
   Check ("uniform-rejects", Rose.Random.Uniform (10, 12) = 12);

   Test_Random_Feed.Give ((16#FF#, 16#FF#, 16#FF#, 16#FF#));
   Check ("uniform-top", Rose.Random.Uniform (10, 12) = 10);
   --  2 ** 32 - 1 = 3 * 1_431_655_765, so its remainder is 0.

   Test_Random_Feed.Give ((16#12#, 16#34#, 16#56#, 16#78#));
   Check ("uniform-whole-range",
          Rose.Random.Uniform (0, Unsigned_32'Last) = 16#1234_5678#);

   Test_Random_Feed.Give ((0, 0, 0, 9));
   Check ("uniform-one-value", Rose.Random.Uniform (7, 7) = 7);

   --  Each value of a small range turns up.

   declare
      Seen  : array (Unsigned_32 range 0 .. 5) of Natural := (others => 0);
      Value : Unsigned_32;
   begin
      for I in 0 .. 59 loop
         Test_Random_Feed.Give
           ((0, 0, 0, Storage_Element (16 + I)));
         Value := Rose.Random.Uniform (0, 5);
         Seen (Value) := Seen (Value) + 1;
      end loop;
      Check ("uniform-even", (for all Count of Seen => Count = 10));
   end;

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Random;
