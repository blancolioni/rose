package body Rose.Crypto.Big_Numbers is

   use Interfaces;
   use System.Storage_Elements;

   function Low (Value : Unsigned_64) return Unsigned_32;
   function High (Value : Unsigned_64) return Unsigned_32;
   --  The lower and upper halves of Value.

   procedure Subtract_In_Place
     (Item   : in out Limb_Array;
      Right  : Limb_Array;
      Borrow : out Unsigned_32);
   --  Item := Item - Right, modulo 2 ** (Limb_Bits * Item'Length); Borrow
   --  is 1 if Right was the larger.

   procedure Add_In_Place
     (Item  : in out Limb_Array;
      Right : Limb_Array;
      Carry : out Unsigned_32);
   --  Item := Item + Right, modulo 2 ** (Limb_Bits * Item'Length); Carry
   --  is 1 if the sum did not fit.

   procedure Double_In_Place
     (Item  : in out Limb_Array;
      Carry : out Unsigned_32);
   --  Item := 2 * Item, modulo 2 ** (Limb_Bits * Item'Length); Carry is
   --  the bit shifted out.

   function Not_Less (Left, Right : Limb_Array) return Boolean;

   ---------
   -- Add --
   ---------

   function Add
     (Left, Right : Number;
      M           : Modulus)
      return Number
   is
      Result : Number := Left;
      Carry  : Unsigned_32;
      Borrow : Unsigned_32;
   begin
      Add_In_Place (Result.Limbs, Right.Limbs, Carry);
      if Carry /= 0 or else Not_Less (Result.Limbs, M.N.Limbs) then
         Subtract_In_Place (Result.Limbs, M.N.Limbs, Borrow);
      end if;
      return Result;
   end Add;

   ------------------
   -- Add_In_Place --
   ------------------

   procedure Add_In_Place
     (Item  : in out Limb_Array;
      Right : Limb_Array;
      Carry : out Unsigned_32)
   is
      Sum : Unsigned_64;
   begin
      Carry := 0;
      for I in Item'Range loop
         Sum := Unsigned_64 (Item (I)) + Unsigned_64 (Right (I))
           + Unsigned_64 (Carry);
         Item (I) := Low (Sum);
         Carry := High (Sum);
      end loop;
   end Add_In_Place;

   ---------
   -- Bit --
   ---------

   function Bit
     (Item  : Number;
      Index : Natural)
      return Boolean
   is
      Limb : constant Unsigned_32 :=
               Item.Limbs (Limb_Count (Index / Limb_Bits + 1));
   begin
      return (Shift_Right (Limb, Index mod Limb_Bits) and 1) = 1;
   end Bit;

   ----------------
   -- Bit_Length --
   ----------------

   function Bit_Length (Item : Number) return Natural is
   begin
      for I in reverse Item.Limbs'Range loop
         if Item.Limbs (I) /= 0 then
            declare
               Limb : Unsigned_32 := Item.Limbs (I);
               Bits : Natural := 0;
            begin
               while Limb /= 0 loop
                  Bits := Bits + 1;
                  Limb := Shift_Right (Limb, 1);
               end loop;
               return Limb_Bits * Natural (I - 1) + Bits;
            end;
         end if;
      end loop;
      return 0;
   end Bit_Length;

   ---------------------
   -- Double_In_Place --
   ---------------------

   procedure Double_In_Place
     (Item  : in out Limb_Array;
      Carry : out Unsigned_32)
   is
      Next : Unsigned_32;
   begin
      Carry := 0;
      for I in Item'Range loop
         Next := Shift_Right (Item (I), Limb_Bits - 1);
         Item (I) := Shift_Left (Item (I), 1) or Carry;
         Carry := Next;
      end loop;
   end Double_In_Place;

   ----------------
   -- From_Bytes --
   ----------------

   procedure From_Bytes
     (Data   : Storage_Array;
      Result : out Number;
      Fits   : out Boolean)
   is
   begin
      Result.Limbs := (others => 0);
      Fits := True;
      for I in 0 .. Storage_Offset'(Data'Length) - 1 loop
         declare
            Element : constant Storage_Element := Data (Data'Last - I);
            Limb    : constant Storage_Offset := I / 4 + 1;
         begin
            if Limb > Storage_Offset (Result.Length) then
               if Element /= 0 then
                  Fits := False;
                  return;
               end if;
            else
               Result.Limbs (Limb_Count (Limb)) :=
                 Result.Limbs (Limb_Count (Limb))
                 or Shift_Left (Unsigned_32 (Element),
                                8 * Natural (I mod 4));
            end if;
         end;
      end loop;
   end From_Bytes;

   ---------------------
   -- From_Montgomery --
   ---------------------

   function From_Montgomery
     (Item : Number;
      M    : Modulus)
      return Number
   is
   begin
      return Multiply (Item, One (M.Length), M);
   end From_Montgomery;

   ----------
   -- High --
   ----------

   function High (Value : Unsigned_64) return Unsigned_32 is
   begin
      return Unsigned_32 (Shift_Right (Value, 32));
   end High;

   ------------
   -- Is_Odd --
   ------------

   function Is_Odd (Item : Number) return Boolean is
   begin
      return (Item.Limbs (1) and 1) = 1;
   end Is_Odd;

   -------------
   -- Is_Zero --
   -------------

   function Is_Zero (Item : Number) return Boolean is
   begin
      return (for all Limb of Item.Limbs => Limb = 0);
   end Is_Zero;

   ---------------
   -- Less_Than --
   ---------------

   function Less_Than (Left, Right : Number) return Boolean is
   begin
      return not Not_Less (Left.Limbs, Right.Limbs);
   end Less_Than;

   ---------------
   -- Limbs_For --
   ---------------

   function Limbs_For (Length : Storage_Count) return Limb_Count is
   begin
      return Limb_Count ((Length + 3) / 4);
   end Limbs_For;

   ---------
   -- Low --
   ---------

   function Low (Value : Unsigned_64) return Unsigned_32 is
   begin
      return Unsigned_32 (Value and 16#FFFF_FFFF#);
   end Low;

   --------------
   -- Multiply --
   --------------

   --  Montgomery multiplication, coarsely integrated operand scanning:
   --  for each limb of Right, add Left times that limb to T, and then add
   --  the multiple of N that makes T's lowest limb zero, and shift T down
   --  a limb. T stays below 2 * N.

   function Multiply
     (Left, Right : Number;
      M           : Modulus)
      return Number
   is
      Length : constant Limb_Count := M.Length;
      T      : Limb_Array (1 .. Length) := (others => 0);
      Extra  : Unsigned_32 := 0;
      --  The limb above T.
      Top    : Unsigned_32 := 0;
      --  The limb above Extra.
   begin
      for I in 1 .. Length loop
         declare
            B     : constant Unsigned_64 := Unsigned_64 (Right.Limbs (I));
            Carry : Unsigned_64 := 0;
            Sum   : Unsigned_64;
            Q     : Unsigned_64;
         begin
            for J in 1 .. Length loop
               Sum := Unsigned_64 (T (J))
                 + Unsigned_64 (Left.Limbs (J)) * B + Carry;
               T (J) := Low (Sum);
               Carry := Unsigned_64 (High (Sum));
            end loop;
            Sum := Unsigned_64 (Extra) + Carry;
            Extra := Low (Sum);
            Top := High (Sum);

            Q := Unsigned_64 (T (1) * M.N_Inverse);
            Sum := Unsigned_64 (T (1)) + Q * Unsigned_64 (M.N.Limbs (1));
            Carry := Unsigned_64 (High (Sum));
            for J in 2 .. Length loop
               Sum := Unsigned_64 (T (J))
                 + Q * Unsigned_64 (M.N.Limbs (J)) + Carry;
               T (J - 1) := Low (Sum);
               Carry := Unsigned_64 (High (Sum));
            end loop;
            Sum := Unsigned_64 (Extra) + Carry;
            T (Length) := Low (Sum);
            Extra := Top + High (Sum);
         end;
      end loop;

      declare
         Result : Number (Length);
         Borrow : Unsigned_32;
      begin
         Result.Limbs := T;
         if Extra /= 0
           or else Not_Less (Result.Limbs, M.N.Limbs)
         then
            Subtract_In_Place (Result.Limbs, M.N.Limbs, Borrow);
         end if;
         return Result;
      end;
   end Multiply;

   --------------
   -- Not_Less --
   --------------

   function Not_Less (Left, Right : Limb_Array) return Boolean is
   begin
      for I in reverse Left'Range loop
         if Left (I) /= Right (I) then
            return Left (I) > Right (I);
         end if;
      end loop;
      return True;
   end Not_Less;

   ---------
   -- One --
   ---------

   function One (Length : Limb_Count) return Number is
      Result : Number := Zero (Length);
   begin
      Result.Limbs (1) := 1;
      return Result;
   end One;

   -----------
   -- Power --
   -----------

   function Power
     (Base     : Number;
      Exponent : Number;
      M        : Modulus)
      return Number
   is
      X      : constant Number := To_Montgomery (Base, M);
      Result : Number := To_Montgomery (One (M.Length), M);
   begin
      for I in reverse 0 .. Bit_Length (Exponent) - 1 loop
         Result := Multiply (Result, Result, M);
         if Bit (Exponent, I) then
            Result := Multiply (Result, X, M);
         end if;
      end loop;
      return From_Montgomery (Result, M);
   end Power;

   ------------
   -- Reduce --
   ------------

   function Reduce
     (Item : Number;
      M    : Modulus)
      return Number
   is
      Result : Number := Item;
      Borrow : Unsigned_32;
   begin
      if Not_Less (Result.Limbs, M.N.Limbs) then
         Subtract_In_Place (Result.Limbs, M.N.Limbs, Borrow);
      end if;
      return Result;
   end Reduce;

   --------------
   -- Subtract --
   --------------

   function Subtract
     (Left, Right : Number;
      M           : Modulus)
      return Number
   is
      Result : Number := Left;
      Borrow : Unsigned_32;
      Carry  : Unsigned_32;
   begin
      Subtract_In_Place (Result.Limbs, Right.Limbs, Borrow);
      if Borrow /= 0 then
         Add_In_Place (Result.Limbs, M.N.Limbs, Carry);
      end if;
      return Result;
   end Subtract;

   -----------------------
   -- Subtract_In_Place --
   -----------------------

   procedure Subtract_In_Place
     (Item   : in out Limb_Array;
      Right  : Limb_Array;
      Borrow : out Unsigned_32)
   is
      Difference : Unsigned_64;
   begin
      Borrow := 0;
      for I in Item'Range loop
         Difference := Unsigned_64 (Item (I)) - Unsigned_64 (Right (I))
           - Unsigned_64 (Borrow);
         Item (I) := Low (Difference);
         Borrow := High (Difference) and 1;
      end loop;
   end Subtract_In_Place;

   --------------
   -- To_Bytes --
   --------------

   function To_Bytes
     (Item   : Number;
      Length : Storage_Count)
      return Storage_Array
   is
      Result : Storage_Array (1 .. Length) := (others => 0);
   begin
      for I in 0 .. Length - 1 loop
         declare
            Limb : constant Storage_Offset := I / 4 + 1;
         begin
            exit when Limb > Storage_Offset (Item.Length);
            Result (Length - I) :=
              Storage_Element
                (Shift_Right (Item.Limbs (Limb_Count (Limb)),
                              8 * Natural (I mod 4))
                 and 16#FF#);
         end;
      end loop;
      return Result;
   end To_Bytes;

   ----------------
   -- To_Modulus --
   ----------------

   function To_Modulus (Value : Number) return Modulus is
      Length  : constant Limb_Count := Value.Length;
      N0      : constant Unsigned_32 := Value.Limbs (1);
      Inverse : Unsigned_32 := N0;
      --  Right in the lowest three bits, since N0 * N0 = 1 mod 8 for an
      --  odd N0; each step of Newton's method doubles that.
      Square  : Limb_Array (1 .. Length) := (others => 0);
      Carry   : Unsigned_32;
      Borrow  : Unsigned_32;
   begin
      for Step in 1 .. 4 loop
         Inverse := Inverse * (2 - N0 * Inverse);
      end loop;

      --  R * R mod N, by doubling one 2 * Limb_Bits * Length times.

      Square (1) := 1;
      for Step in 1 .. 2 * Limb_Bits * Natural (Length) loop
         Double_In_Place (Square, Carry);
         if Carry /= 0 or else Not_Less (Square, Value.Limbs) then
            Subtract_In_Place (Square, Value.Limbs, Borrow);
         end if;
      end loop;

      return (Length    => Length,
              N         => Value,
              N_Inverse => -Inverse,
              R_Squared => (Length => Length, Limbs => Square));
   end To_Modulus;

   -------------------
   -- To_Montgomery --
   -------------------

   function To_Montgomery
     (Item : Number;
      M    : Modulus)
      return Number
   is
   begin
      return Multiply (Item, M.R_Squared, M);
   end To_Montgomery;

   -----------
   -- Value --
   -----------

   function Value (Item : Modulus) return Number is
   begin
      return Item.N;
   end Value;

   ----------
   -- Zero --
   ----------

   function Zero (Length : Limb_Count) return Number is
   begin
      return (Length => Length, Limbs => (others => 0));
   end Zero;

end Rose.Crypto.Big_Numbers;
