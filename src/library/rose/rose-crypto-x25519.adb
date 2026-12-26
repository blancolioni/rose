with Interfaces;

package body Rose.Crypto.X25519
  with SPARK_Mode
is

   pragma Assertion_Policy (Ignore);
   --  The contracts below are proved by gnatprove (make prove), and not
   --  checked as the program runs: checking them would compare secret
   --  limbs, and Swap's would branch on a secret bit.

   use System.Storage_Elements;

   type Limb is mod 2 ** 64
     with Annotate => (GNATprove, No_Wrap_Around);
   --  A modular type, for the masks, whose arithmetic gnatprove proves
   --  never wraps around.

   subtype Index is Natural range 0 .. 15;

   type Field is array (Index) of Limb;
   --  An element of GF(2 ** 255 - 19): the sum of X (I) * 2 ** (16 * I).
   --  A limb may hold more than 16 bits, and the sum may be p or more:
   --  only Pack makes it the least value mod p.

   Radix : constant := 2 ** 16;

   function Below
     (X     : Field;
      Bound : Limb)
      return Boolean
   is (for all I in Index => X (I) < Bound)
     with Ghost;

   function Settled (X : Field) return Boolean
   is ((for all I in 1 .. 15 => X (I) < Radix)
       and then X (0) < Radix + 38)
     with Ghost;
   --  As Mul leaves a product: every limb in 16 bits but the lowest,
   --  which may be a little more.

   function Normal (X : Field) return Boolean
   is (Below (X, Radix))
     with Ghost;
   --  Every limb in 16 bits, so that the sum is less than 2 ** 256.

   Zero : constant Field := (others => 0);
   One  : constant Field := (1, others => 0);

   A24 : constant Field := (16#DB41#, 1, others => 0);
   --  121665, RFC 7748's a24 for X25519.

   P : constant Field :=
         (0 => 16#FFED#, 1 .. 14 => 16#FFFF#, 15 => 16#7FFF#);
   --  2 ** 255 - 19.

   Eight_P : constant Field :=
               (0       => 16#7_FF68#,
                1 .. 14 => 16#7_FFF8#,
                15      => 16#3_FFF8#);
   --  8 * P, limb by limb: Sub adds it so that no limb goes below zero.

   function Add (A, B : Field) return Field
     with Pre  => Below (A, 2 ** 19) and then Below (B, 2 ** 19),
          Post => Below (Add'Result, 2 ** 20);

   function Sub (A, B : Field) return Field
     with Pre  => Below (A, 2 ** 17) and then Below (B, 2 ** 17),
          Post => Below (Sub'Result, 2 ** 20);
   --  A - B + 8 * P.

   function Mul (A, B : Field) return Field
     with Pre  => Below (A, 2 ** 20) and then Below (B, 2 ** 20),
          Post => Settled (Mul'Result);

   procedure Carry (X : in out Field)
     with Pre  => Below (X, 2 ** 55),
          Post => (for all I in 1 .. 15 => X (I) < Radix)
                  and then X (0) < 2 ** 46;
   --  Carry each limb into the next, and the top one into the lowest
   --  times 38, since 2 ** 256 = 38 mod p.

   procedure Settle (X : in out Field)
     with Pre  => (for all I in 1 .. 15 => X (I) < Radix)
                  and then X (0) < 2 ** 46,
          Post => Settled (X);
   --  Carry again, after Carry.

   procedure Normalize (X : in out Field)
     with Pre  => Settled (X),
          Post => Normal (X);
   --  Carry the lowest limb's extra bits through.

   procedure Subtract_P (X : in out Field)
     with Pre  => Normal (X),
          Post => Normal (X);
   --  X - P if that isn't below zero, and otherwise X, without a branch.

   procedure Swap
     (Bit  : Limb;
      A, B : in out Field)
     with Pre  => Bit <= 1,
          Post => (if Bit = 1 then A = B'Old and then B = A'Old
                   else A = A'Old and then B = B'Old);
   --  Swap A and B if Bit is 1, by mask.

   function Invert (Z : Field) return Field
     with Pre  => Settled (Z),
          Post => Settled (Invert'Result);
   --  Z ** (p - 2), which is 1 / Z, or 0 if Z is 0.

   function Unpack (U : Point) return Field
     with Post => Normal (Unpack'Result);
   --  U without its top bit.

   function Pack (X : Field) return Point
     with Pre => Settled (X);
   --  The least value of X mod p, little-endian.

   ---------
   -- Add --
   ---------

   function Add (A, B : Field) return Field is
      Result : Field := Zero;
   begin
      for I in Index loop
         pragma Loop_Invariant (Below (Result, 2 ** 20));
         Result (I) := A (I) + B (I);
      end loop;
      return Result;
   end Add;

   -----------
   -- Carry --
   -----------

   procedure Carry (X : in out Field) is
      C : Limb;
   begin
      for I in 0 .. 14 loop
         pragma Loop_Invariant (for all K in 0 .. I - 1 => X (K) < Radix);
         pragma Loop_Invariant (X (I) < 2 ** 55 + 2 ** 40);
         pragma Loop_Invariant
           (for all K in I + 1 .. 15 => X (K) < 2 ** 55);
         C := X (I) / Radix;
         X (I) := X (I) mod Radix;
         X (I + 1) := X (I + 1) + C;
      end loop;
      C := X (15) / Radix;
      X (15) := X (15) mod Radix;
      X (0) := X (0) + 38 * C;
   end Carry;

   ------------
   -- Invert --
   ------------

   function Invert (Z : Field) return Field is
      Result : Field := Z;
   begin

      --  p - 2 is 2 ** 255 - 21: bits 254 to 5 are set, and 3, 1 and 0.

      for Bit in reverse 0 .. 253 loop
         pragma Loop_Invariant (Settled (Result));
         Result := Mul (Result, Result);
         if Bit /= 2 and then Bit /= 4 then
            Result := Mul (Result, Z);
         end if;
      end loop;
      return Result;
   end Invert;

   ---------
   -- Mul --
   ---------

   function Mul (A, B : Field) return Field is
      type Column is range 0 .. 2 ** 62;
      type Product is array (0 .. 30) of Column;
      --  The sums of the limbs' products, in a signed type so that their
      --  bounds are integer arithmetic for the provers.

      T      : Product := (others => 0);
      Result : Field := Zero;
   begin
      for I in Index loop
         for J in Index loop
            pragma Loop_Invariant
              (for all K in Product'Range =>
                 T (K) <= Column (16 * I + J) * 2 ** 40);
            declare
               X : constant Column := Column (A (I));
               Y : constant Column := Column (B (J));
            begin
               pragma Assert (X * Y <= 2 ** 40);
               T (I + J) := T (I + J) + X * Y;
            end;
         end loop;
         pragma Loop_Invariant
           (for all K in Product'Range =>
              T (K) <= Column (16 * I + 16) * 2 ** 40);
      end loop;

      --  T (I + 16) * 2 ** (16 * (I + 16)) is T (I + 16) * 38 * 2 ** (16
      --  * I), mod p.

      for I in 0 .. 14 loop
         pragma Loop_Invariant (Below (Result, 39 * 2 ** 48 + 1));
         Result (I) := Limb (T (I) + 38 * T (I + 16));
      end loop;
      Result (15) := Limb (T (15));

      Carry (Result);
      Settle (Result);
      return Result;
   end Mul;

   ---------------
   -- Normalize --
   ---------------

   procedure Normalize (X : in out Field) is
      C : Limb;
   begin
      for I in 0 .. 14 loop
         pragma Loop_Invariant (for all K in 0 .. I - 1 => X (K) < Radix);
         pragma Loop_Invariant
           (for all K in I + 1 .. 15 => X (K) < Radix);
         pragma Loop_Invariant
           (X (I) < Radix + (if I = 0 then 38 else 1));
         pragma Loop_Invariant
           (if I > 0 and then X (I) >= Radix then X (0) < 38);
         C := X (I) / Radix;
         X (I) := X (I) mod Radix;
         X (I + 1) := X (I + 1) + C;
      end loop;

      --  A carry out of the top limb comes only from a lowest limb that
      --  had carried, and so is now less than 38.

      C := X (15) / Radix;
      X (15) := X (15) mod Radix;
      X (0) := X (0) + 38 * C;
   end Normalize;

   ----------
   -- Pack --
   ----------

   function Pack (X : Field) return Point is
      Y      : Field := X;
      Result : Point := (others => 0);
   begin
      Normalize (Y);

      --  Y is less than 2 ** 256, which is less than 3 * p.

      Subtract_P (Y);
      Subtract_P (Y);

      for I in Index loop
         Result (Storage_Offset (2 * I + 1)) :=
           Storage_Element (Y (I) mod 256);
         Result (Storage_Offset (2 * I + 2)) :=
           Storage_Element (Y (I) / 256);
      end loop;
      return Result;
   end Pack;

   ------------
   -- Settle --
   ------------

   procedure Settle (X : in out Field) is
      C : Limb;
   begin
      for I in 0 .. 14 loop
         pragma Loop_Invariant (for all K in 0 .. I - 1 => X (K) < Radix);
         pragma Loop_Invariant
           (for all K in I + 1 .. 15 => X (K) < Radix);
         pragma Loop_Invariant
           (X (I) < (if I = 0 then 2 ** 46
                     elsif I = 1 then Radix + 2 ** 30
                     elsif I = 2 then Radix + 2 ** 14 + 1
                     else Radix + 1));
         C := X (I) / Radix;
         X (I) := X (I) mod Radix;
         X (I + 1) := X (I + 1) + C;
      end loop;
      C := X (15) / Radix;
      X (15) := X (15) mod Radix;
      X (0) := X (0) + 38 * C;
   end Settle;

   -------------------
   -- Shared_Secret --
   -------------------

   procedure Shared_Secret
     (Private_Key : Scalar;
      Peer        : Point;
      Secret      : out Point;
      Valid       : out Boolean)
   is
      Any : Storage_Element := 0;
   begin
      Secret := X25519 (Private_Key, Peer);
      for Byte of Secret loop
         Any := Any or Byte;
      end loop;
      Valid := Any /= 0;
   end Shared_Secret;

   ---------
   -- Sub --
   ---------

   function Sub (A, B : Field) return Field is
      Result : Field := Zero;
   begin
      for I in Index loop
         pragma Loop_Invariant (Below (Result, 2 ** 20));
         Result (I) := A (I) + Eight_P (I) - B (I);
      end loop;
      return Result;
   end Sub;

   ----------------
   -- Subtract_P --
   ----------------

   procedure Subtract_P (X : in out Field) is
      Difference : Field := Zero;
      Borrow     : Limb := 0;
      Take       : Limb;
      T          : Limb;
   begin
      for I in Index loop
         pragma Loop_Invariant (Borrow <= 1);
         pragma Loop_Invariant (Normal (Difference));
         T := X (I) + Radix - P (I) - Borrow;
         Difference (I) := T mod Radix;
         Borrow := 1 - T / Radix;
      end loop;

      --  No borrow out of the top limb: X is P or more, so take the
      --  difference.

      Take := Limb'Last * (1 - Borrow);
      pragma Assert (Take = 0 or else Take = Limb'Last);
      for I in Index loop
         pragma Loop_Invariant (Normal (X));
         X (I) := (X (I) and not Take) or (Difference (I) and Take);
      end loop;
   end Subtract_P;

   ----------
   -- Swap --
   ----------

   procedure Swap
     (Bit  : Limb;
      A, B : in out Field)
   is
      Mask : constant Limb := Limb'Last * Bit;
      T    : Limb;
   begin
      for I in Index loop
         pragma Loop_Invariant
           (for all K in 0 .. I - 1 =>
              (if Bit = 1
               then A (K) = B'Loop_Entry (K)
                    and then B (K) = A'Loop_Entry (K)
               else A (K) = A'Loop_Entry (K)
                    and then B (K) = B'Loop_Entry (K)));
         pragma Loop_Invariant
           (for all K in I .. 15 =>
              A (K) = A'Loop_Entry (K) and then B (K) = B'Loop_Entry (K));
         T := Mask and (A (I) xor B (I));
         A (I) := A (I) xor T;
         B (I) := B (I) xor T;
      end loop;
   end Swap;

   ------------
   -- Unpack --
   ------------

   function Unpack (U : Point) return Field is
      Result : Field := Zero;
   begin
      for I in Index loop
         pragma Loop_Invariant (Normal (Result));
         Result (I) :=
           Limb (U (Storage_Offset (2 * I + 1)))
           + 256 * Limb (U (Storage_Offset (2 * I + 2)));
      end loop;
      Result (15) := Result (15) mod 2 ** 15;
      return Result;
   end Unpack;

   ------------
   -- X25519 --
   ------------

   function X25519
     (K : Scalar;
      U : Point)
      return Point
   is
      use Interfaces;

      Clamped : Scalar := K;
      X1      : constant Field := Unpack (U);
      X2      : Field := One;
      Z2      : Field := Zero;
      X3      : Field := X1;
      Z3      : Field := One;
      Swapped : Limb := 0;
      Bit     : Limb;
   begin
      Clamped (1) := Clamped (1) and 248;
      Clamped (32) := (Clamped (32) and 127) or 64;

      for T in reverse 0 .. 254 loop
         pragma Loop_Invariant
           (Settled (X2) and then Settled (Z2)
            and then Settled (X3) and then Settled (Z3)
            and then Swapped <= 1);

         Bit := Limb (Shift_Right
                        (Unsigned_8 (Clamped (Storage_Offset (T / 8 + 1))),
                         T mod 8)
                      and 1);
         Swapped := Swapped xor Bit;
         Swap (Swapped, X2, X3);
         Swap (Swapped, Z2, Z3);
         Swapped := Bit;

         declare
            A  : constant Field := Add (X2, Z2);
            AA : constant Field := Mul (A, A);
            B  : constant Field := Sub (X2, Z2);
            BB : constant Field := Mul (B, B);
            E  : constant Field := Sub (AA, BB);
            C  : constant Field := Add (X3, Z3);
            D  : constant Field := Sub (X3, Z3);
            DA : constant Field := Mul (D, A);
            CB : constant Field := Mul (C, B);
            S  : constant Field := Add (DA, CB);
            M  : constant Field := Sub (DA, CB);
         begin
            X3 := Mul (S, S);
            Z3 := Mul (X1, Mul (M, M));
            X2 := Mul (AA, BB);
            Z2 := Mul (E, Add (AA, Mul (A24, E)));
         end;
      end loop;

      --  Only X2 and Z2 are wanted after the last swap, but a swap by
      --  mask writes both sides.

      pragma Warnings
        (GNATprove, Off, """X3"" is set by ""Swap"" but not used*",
         Reason => "the swap takes the same time either way");
      pragma Warnings
        (GNATprove, Off, """Z3"" is set by ""Swap"" but not used*",
         Reason => "the swap takes the same time either way");
      Swap (Swapped, X2, X3);
      Swap (Swapped, Z2, Z3);
      pragma Warnings
        (GNATprove, On, """X3"" is set by ""Swap"" but not used*");
      pragma Warnings
        (GNATprove, On, """Z3"" is set by ""Swap"" but not used*");
      return Pack (Mul (X2, Invert (Z2)));
   end X25519;

end Rose.Crypto.X25519;
