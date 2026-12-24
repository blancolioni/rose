with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.Big_Numbers;

procedure Big_Number_Tests (Failures : in out Natural) is

   use System.Storage_Elements;
   use Rose.Crypto;
   use Rose.Crypto.Big_Numbers;

   procedure Check
     (Name   : String;
      Passed : Boolean);

   procedure Check_Prime
     (Name  : String;
      Prime : Storage_Array);
   --  Check Fermat's little theorem, and Add and Subtract, modulo Prime.

   function Make
     (Data   : Storage_Array;
      Length : Limb_Count)
      return Number;

   function Same (X, Y : Number) return Boolean
   is (not Less_Than (X, Y) and then not Less_Than (Y, X));

   -----------
   -- Check --
   -----------

   procedure Check
     (Name   : String;
      Passed : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   -----------------
   -- Check_Prime --
   -----------------

   procedure Check_Prime
     (Name  : String;
      Prime : Storage_Array)
   is
      Length  : constant Limb_Count := Limbs_For (Prime'Length);
      P       : constant Number := Make (Prime, Length);
      M       : constant Modulus := To_Modulus (P);
      Two     : constant Number := Make ((1 => 2), Length);
      A       : constant Number :=
                  Make ((16#12#, 16#34#, 16#56#, 16#78#, 16#9A#, 16#BC#,
                         16#DE#, 16#F0#, 16#0F#, 16#ED#, 16#CB#), Length);
      P_Less_1 : constant Number := Subtract (Zero (Length), One (Length), M);
      P_Less_2 : constant Number := Subtract (P_Less_1, One (Length), M);
   begin
      Check (Name & "-p-1",
             Equal (To_Bytes (Add (P_Less_1, One (Length), M), 4),
                    (0, 0, 0, 0)));
      Check (Name & "-wrap-add",
             Same (Add (P_Less_1, Two, M), One (Length)));
      Check (Name & "-wrap-subtract",
             Same (Subtract (One (Length), Two, M), P_Less_1));
      Check (Name & "-fermat", Same (Power (A, P_Less_1, M), One (Length)));
      Check (Name & "-fermat-a", Same (Power (A, P, M), A));
      Check (Name & "-inverse",
             Same (From_Montgomery
                     (Multiply (To_Montgomery (A, M),
                                To_Montgomery (Power (A, P_Less_2, M), M),
                                M),
                      M),
                   One (Length)));
      Check (Name & "-montgomery",
             Same (From_Montgomery (To_Montgomery (A, M), M), A));
      Check (Name & "-power-zero", Same (Power (A, Zero (1), M),
                                         One (Length)));
      Check (Name & "-reduce",
             Same (Reduce (P, M), Zero (Length))
             and then Same (Reduce (P_Less_1, M), P_Less_1)
             and then Same (Reduce (Add (P_Less_1, P_Less_1, M), M),
                            P_Less_2));
      Check (Name & "-bytes",
             Equal (To_Bytes (P, Prime'Length), Prime));
   end Check_Prime;

   ----------
   -- Make --
   ----------

   function Make
     (Data   : Storage_Array;
      Length : Limb_Count)
      return Number
   is
      Result : Number (Length);
      Fits   : Boolean;
   begin
      From_Bytes (Data, Result, Fits);
      pragma Assert (Fits);
      return Result;
   end Make;

   Mersenne_127 : constant Storage_Array :=
                    (1 => 16#7F#) & (1 .. 15 => 16#FF#);
   P_256        : constant Storage_Array :=
                    (16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#00#, 16#00#,
                     16#00#, 16#01#)
                    & (1 .. 12 => 16#00#) & (1 .. 12 => 16#FF#);

begin
   Check_Prime ("big-m127", Mersenne_127);
   Check_Prime ("big-p256", P_256);

   declare
      Item : Number (2);
      Fits : Boolean;
   begin
      From_Bytes ((0, 0, 1, 2, 3, 4, 5, 6, 7, 8), Item, Fits);
      Check ("big-from-bytes-leading-zeros",
             Fits and then Bit_Length (Item) = 57
             and then Equal (To_Bytes (Item, 9), (0, 1, 2, 3, 4, 5, 6, 7, 8)));
      From_Bytes ((1, 0, 0, 0, 0, 0, 0, 0, 0), Item, Fits);
      Check ("big-from-bytes-too-large", not Fits);
      Check ("big-zero", Is_Zero (Zero (3)) and then Bit_Length (Zero (3)) = 0
             and then not Is_Zero (One (3)) and then Is_Odd (One (3)));
   end;
end Big_Number_Tests;
