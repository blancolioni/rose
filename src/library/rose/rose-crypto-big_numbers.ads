private with Interfaces;

with System.Storage_Elements;

package Rose.Crypto.Big_Numbers is

   --  Fixed-width natural numbers and arithmetic modulo an odd number, in
   --  Montgomery form (#1859), for verifying RSA and ECDSA signatures.
   --  Nothing here takes the same time whatever the values: it is for
   --  public values only, such as keys, signatures and digests, and never
   --  for a secret.

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   Limb_Bits : constant := 32;
   Max_Limbs : constant := 128;
   --  4096 bits.

   type Limb_Count is range 1 .. Max_Limbs;

   function Limbs_For
     (Length : System.Storage_Elements.Storage_Count)
      return Limb_Count
     with Pre => Length in 1 .. Max_Limbs * Limb_Bits / 8;
   --  The number of limbs that holds a number of Length bytes.

   type Number (Length : Limb_Count) is private;
   --  A natural number below 2 ** (Limb_Bits * Length).

   function Zero (Length : Limb_Count) return Number;
   function One (Length : Limb_Count) return Number;

   procedure From_Bytes
     (Data   : System.Storage_Elements.Storage_Array;
      Result : out Number;
      Fits   : out Boolean);
   --  Result is the number that Data holds, most significant byte first.
   --  Fits is False, and Result undefined, if it is too large for Result.

   function To_Bytes
     (Item   : Number;
      Length : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Array
     with Pre => Bit_Length (Item) <= 8 * Natural (Length);
   --  Item in Length bytes, most significant first, with leading zeros.

   function Bit_Length (Item : Number) return Natural;
   --  The number of bits up to and including the highest bit set: zero for
   --  zero.

   function Is_Zero (Item : Number) return Boolean;
   function Is_Odd (Item : Number) return Boolean;

   function Bit
     (Item  : Number;
      Index : Natural)
      return Boolean
     with Pre => Index < Limb_Bits * Natural (Item.Length);
   --  Bit Index of Item, counting from the least significant bit, 0.

   function Less_Than (Left, Right : Number) return Boolean
     with Pre => Left.Length = Right.Length;

   type Modulus (Length : Limb_Count) is private;
   --  An odd number N above 1, with what Montgomery multiplication needs.
   --  The arithmetic below is modulo N, on numbers of N's length that are
   --  less than N. R is 2 ** (Limb_Bits * Length).

   function To_Modulus (Value : Number) return Modulus
     with Pre => Is_Odd (Value) and then Bit_Length (Value) > 1;

   function Value (Item : Modulus) return Number;
   --  N.

   function Add
     (Left, Right : Number;
      M           : Modulus)
      return Number
     with Pre => Left.Length = M.Length and then Right.Length = M.Length
                 and then Less_Than (Left, Value (M))
                 and then Less_Than (Right, Value (M));
   --  (Left + Right) mod N, in either form.

   function Subtract
     (Left, Right : Number;
      M           : Modulus)
      return Number
     with Pre => Left.Length = M.Length and then Right.Length = M.Length
                 and then Less_Than (Left, Value (M))
                 and then Less_Than (Right, Value (M));
   --  (Left - Right) mod N, in either form.

   function Reduce
     (Item : Number;
      M    : Modulus)
      return Number
     with Pre => Item.Length = M.Length
                 and then Bit_Length (Item) <= Bit_Length (Value (M));
   --  Item mod N, for an Item with no more bits than N, which is less than
   --  2 * N: an ECDSA digest, for instance (#1860).

   function To_Montgomery
     (Item : Number;
      M    : Modulus)
      return Number
     with Pre => Item.Length = M.Length
                 and then Less_Than (Item, Value (M));
   --  Item * R mod N.

   function From_Montgomery
     (Item : Number;
      M    : Modulus)
      return Number
     with Pre => Item.Length = M.Length
                 and then Less_Than (Item, Value (M));
   --  Item / R mod N.

   function Multiply
     (Left, Right : Number;
      M           : Modulus)
      return Number
     with Pre => Left.Length = M.Length and then Right.Length = M.Length
                 and then Less_Than (Left, Value (M))
                 and then Less_Than (Right, Value (M));
   --  Left * Right / R mod N: the product of two numbers in Montgomery
   --  form, in Montgomery form.

   function Power
     (Base     : Number;
      Exponent : Number;
      M        : Modulus)
      return Number
     with Pre => Base.Length = M.Length
                 and then Less_Than (Base, Value (M));
   --  Base ** Exponent mod N, of numbers in the ordinary form. Exponent
   --  may have any length.

private

   type Limb_Array is array (Limb_Count range <>) of Interfaces.Unsigned_32;
   --  The least significant limb first.

   type Number (Length : Limb_Count) is
      record
         Limbs : Limb_Array (1 .. Length);
      end record;

   type Modulus (Length : Limb_Count) is
      record
         N         : Number (Length);
         N_Inverse : Interfaces.Unsigned_32;
         --  -1 / N mod 2 ** Limb_Bits.
         R_Squared : Number (Length);
         --  R * R mod N.
      end record;

end Rose.Crypto.Big_Numbers;
