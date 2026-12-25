with Interfaces;

package body Rose.Crypto.AES_GCM is

   use Interfaces;
   use System.Storage_Elements;

   type Element is array (0 .. 3) of Unsigned_32;
   --  An element of GF(2 ** 128), bit-reflected: bit I of word K is the
   --  coefficient of x ** (32 * K + I). GCM writes a block with the
   --  coefficient of x ** 0 in the most significant bit of its first
   --  byte (SP 800-38D, 6.3), so a block is loaded by reversing the bits
   --  of each big-endian word, and the multiplication is then the usual
   --  one.

   Reduction_Shifts : constant array (1 .. 3) of Natural := (1, 2, 7);
   --  x ** 128 = x ** 7 + x ** 2 + x + 1 in GCM's field.

   procedure Absorb
     (H    : Element;
      Y    : in out Element;
      Data : Storage_Array);
   --  GHASH: Y := (Y + X) * H for each block X of Data, the last padded
   --  with zeros.

   procedure Compute_Tag
     (Key    : Rose.Crypto.AES.Expanded_Key;
      N      : Nonce;
      AAD    : Storage_Array;
      Cipher : Storage_Array;
      Tag    : out Tag_Type);

   procedure Crypt
     (Key  : Rose.Crypto.AES.Expanded_Key;
      N    : Nonce;
      Data : in out Storage_Array);
   --  Xor Data with the keystream of CTR mode from block counter 2 (SP
   --  800-38D, 7.1): it encrypts, and the same call decrypts.

   function Load (Data : Storage_Array) return Element
     with Pre => Data'Length = 16;

   function Multiply (A, B : Element) return Element;

   function Multiply_32 (X, Y : Unsigned_32) return Unsigned_64;
   --  The product of X and Y as polynomials over GF(2).

   procedure Open_Expanded
     (Key   : in out Rose.Crypto.AES.Expanded_Key;
      N     : Nonce;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean);
   --  Open with the expanded Key, and then wipe it.

   function Reverse_Bits (X : Unsigned_32) return Unsigned_32;

   procedure Seal_Expanded
     (Key  : in out Rose.Crypto.AES.Expanded_Key;
      N    : Nonce;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type);
   --  Seal with the expanded Key, and then wipe it.

   procedure Store
     (Item : Element;
      Data : out Storage_Array)
     with Pre => Data'Length = 16;

   procedure Wipe (Item : in out Element)
     with No_Inline;

   procedure Wipe (Item : in out Storage_Array)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again.

   ------------
   -- Absorb --
   ------------

   procedure Absorb
     (H    : Element;
      Y    : in out Element;
      Data : Storage_Array)
   is
      Block : Storage_Array (1 .. 16);
      Next  : Storage_Offset := Data'First;
   begin
      while Next <= Data'Last loop
         declare
            Count : constant Storage_Count :=
                      Storage_Count'Min (16, Data'Last - Next + 1);
            X     : Element;
         begin
            Block := (others => 0);
            Block (1 .. Count) := Data (Next .. Next + Count - 1);
            X := Load (Block);
            for K in Y'Range loop
               Y (K) := Y (K) xor X (K);
            end loop;
            Y := Multiply (Y, H);
            Next := Next + Count;
         end;
      end loop;
      Wipe (Block);
   end Absorb;

   -----------------
   -- Compute_Tag --
   -----------------

   procedure Compute_Tag
     (Key    : Rose.Crypto.AES.Expanded_Key;
      N      : Nonce;
      AAD    : Storage_Array;
      Cipher : Storage_Array;
      Tag    : out Tag_Type)
   is
      Buffer  : Storage_Array (1 .. 32) := (others => 0);
      H       : Element;
      Y       : Element := (others => 0);
      Lengths : Storage_Array (1 .. 16);
      AAD_Bits    : constant Unsigned_64 := 8 * Unsigned_64 (AAD'Length);
      Cipher_Bits : constant Unsigned_64 := 8 * Unsigned_64 (Cipher'Length);
   begin

      --  The hash key H is the encryption of a zero block, and the tag is
      --  masked with the encryption of the first counter block, nonce |
      --  1: both in one call (SP 800-38D, 7.1).

      Buffer (17 .. 28) := N;
      Buffer (32) := 1;
      Rose.Crypto.AES.Encrypt (Key, Buffer);
      H := Load (Buffer (1 .. 16));

      Absorb (H, Y, AAD);
      Absorb (H, Y, Cipher);
      for I in 0 .. 7 loop
         Lengths (Storage_Offset (8 - I)) :=
           Storage_Element (Shift_Right (AAD_Bits, 8 * I) and 16#FF#);
         Lengths (Storage_Offset (16 - I)) :=
           Storage_Element (Shift_Right (Cipher_Bits, 8 * I) and 16#FF#);
      end loop;
      Absorb (H, Y, Lengths);

      Store (Y, Tag);
      for I in Tag'Range loop
         Tag (I) := Tag (I) xor Buffer (16 + I);
      end loop;

      Wipe (Buffer);
      Wipe (H);
      Wipe (Y);
   end Compute_Tag;

   -----------
   -- Crypt --
   -----------

   procedure Crypt
     (Key  : Rose.Crypto.AES.Expanded_Key;
      N    : Nonce;
      Data : in out Storage_Array)
   is
      Buffer  : Storage_Array (1 .. 32);
      Counter : Unsigned_32 := 2;
      Next    : Storage_Offset := Data'First;
   begin
      while Next <= Data'Last loop

         --  Two counter blocks, nonce | counter, encrypted together.

         for Half in Storage_Offset range 0 .. 1 loop
            declare
               First : constant Storage_Offset := 16 * Half + 1;
            begin
               Buffer (First .. First + 11) := N;
               for I in Storage_Offset range 0 .. 3 loop
                  Buffer (First + 12 + I) :=
                    Storage_Element
                      (Shift_Right (Counter, 8 * Natural (3 - I)) and 16#FF#);
               end loop;
               Counter := Counter + 1;
            end;
         end loop;
         Rose.Crypto.AES.Encrypt (Key, Buffer);

         declare
            Count : constant Storage_Count :=
                      Storage_Count'Min (32, Data'Last - Next + 1);
         begin
            for I in 0 .. Count - 1 loop
               Data (Next + I) := Data (Next + I) xor Buffer (1 + I);
            end loop;
            Next := Next + Count;
         end;
      end loop;
      Wipe (Buffer);
   end Crypt;

   ----------
   -- Load --
   ----------

   function Load (Data : Storage_Array) return Element is
      Result : Element;
   begin
      for K in Result'Range loop
         declare
            First : constant Storage_Offset :=
                      Data'First + Storage_Offset (4 * K);
         begin
            Result (K) :=
              Reverse_Bits
                (Shift_Left (Unsigned_32 (Data (First)), 24)
                 or Shift_Left (Unsigned_32 (Data (First + 1)), 16)
                 or Shift_Left (Unsigned_32 (Data (First + 2)), 8)
                 or Unsigned_32 (Data (First + 3)));
         end;
      end loop;
      return Result;
   end Load;

   --------------
   -- Multiply --
   --------------

   function Multiply (A, B : Element) return Element is
      P        : array (0 .. 7) of Unsigned_32 := (others => 0);
      S        : array (0 .. 4) of Unsigned_32;
      Overflow : Unsigned_32;
      Fold     : Unsigned_32;
   begin

      --  The 255-bit product, schoolbook, from 32-bit products.

      for I in A'Range loop
         for J in B'Range loop
            declare
               Z : constant Unsigned_64 := Multiply_32 (A (I), B (J));
            begin
               P (I + J) := P (I + J) xor Unsigned_32 (Z and 16#FFFF_FFFF#);
               P (I + J + 1) :=
                 P (I + J + 1) xor Unsigned_32 (Shift_Right (Z, 32));
            end;
         end loop;
      end loop;

      --  The high half, of degree at most 126, times x ** 128 is that
      --  half times x ** 7 + x ** 2 + x + 1. Its own overflow, of degree
      --  at most 5, is folded in the same way, and then fits.

      S := (P (4), P (5), P (6), P (7), 0);
      for Amount of Reduction_Shifts loop
         for K in 0 .. 3 loop
            S (K) := S (K) xor Shift_Left (P (4 + K), Amount);
            S (K + 1) := S (K + 1) xor Shift_Right (P (4 + K), 32 - Amount);
         end loop;
      end loop;

      Overflow := S (4);
      Fold := Overflow xor Shift_Left (Overflow, 1)
        xor Shift_Left (Overflow, 2) xor Shift_Left (Overflow, 7);

      return (P (0) xor S (0) xor Fold,
              P (1) xor S (1),
              P (2) xor S (2),
              P (3) xor S (3));
   end Multiply;

   -----------------
   -- Multiply_32 --
   -----------------

   function Multiply_32 (X, Y : Unsigned_32) return Unsigned_64 is

      --  Each part keeps every fourth bit, so an integer product of two
      --  parts adds at most eight one-bit products at any bit, and the
      --  sum, at most 8, can't carry into the next bit that is kept. The
      --  lowest bit of each sum is the bit of the product over GF(2).

      Masks : constant array (0 .. 3) of Unsigned_32 :=
                (16#1111_1111#, 16#2222_2222#,
                 16#4444_4444#, 16#8888_8888#);
      Keep  : constant array (0 .. 3) of Unsigned_64 :=
                (16#1111_1111_1111_1111#, 16#2222_2222_2222_2222#,
                 16#4444_4444_4444_4444#, 16#8888_8888_8888_8888#);

      XS, YS : array (0 .. 3) of Unsigned_64;
      Z      : array (0 .. 3) of Unsigned_64 := (others => 0);
      Result : Unsigned_64 := 0;
   begin
      for I in Masks'Range loop
         XS (I) := Unsigned_64 (X and Masks (I));
         YS (I) := Unsigned_64 (Y and Masks (I));
      end loop;

      for I in XS'Range loop
         for J in YS'Range loop
            Z ((I + J) mod 4) := Z ((I + J) mod 4) xor (XS (I) * YS (J));
         end loop;
      end loop;

      for K in Z'Range loop
         Result := Result or (Z (K) and Keep (K));
      end loop;
      return Result;
   end Multiply_32;

   ----------
   -- Open --
   ----------

   procedure Open
     (K     : Key_128;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
      Key : Rose.Crypto.AES.Expanded_Key;
   begin
      Rose.Crypto.AES.Expand (K, Key);
      Open_Expanded (Key, N, AAD, Data, Tag, Valid);
   end Open;

   ----------
   -- Open --
   ----------

   procedure Open
     (K     : Key_256;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
      Key : Rose.Crypto.AES.Expanded_Key;
   begin
      Rose.Crypto.AES.Expand (K, Key);
      Open_Expanded (Key, N, AAD, Data, Tag, Valid);
   end Open;

   -------------------
   -- Open_Expanded --
   -------------------

   procedure Open_Expanded
     (Key   : in out Rose.Crypto.AES.Expanded_Key;
      N     : Nonce;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
      Expected : Tag_Type;
   begin
      Compute_Tag (Key, N, AAD, Data, Expected);
      Valid := Equal (Expected, Tag);
      if Valid then
         Crypt (Key, N, Data);
      end if;
      Rose.Crypto.AES.Wipe (Key);
   end Open_Expanded;

   ------------------
   -- Reverse_Bits --
   ------------------

   function Reverse_Bits (X : Unsigned_32) return Unsigned_32 is
      Y : Unsigned_32 := X;
   begin
      Y := Shift_Right (Y and 16#AAAA_AAAA#, 1)
        or Shift_Left (Y and 16#5555_5555#, 1);
      Y := Shift_Right (Y and 16#CCCC_CCCC#, 2)
        or Shift_Left (Y and 16#3333_3333#, 2);
      Y := Shift_Right (Y and 16#F0F0_F0F0#, 4)
        or Shift_Left (Y and 16#0F0F_0F0F#, 4);
      return Shift_Right (Y, 24)
        or (Shift_Right (Y, 8) and 16#0000_FF00#)
        or (Shift_Left (Y, 8) and 16#00FF_0000#)
        or Shift_Left (Y, 24);
   end Reverse_Bits;

   ----------
   -- Seal --
   ----------

   procedure Seal
     (K    : Key_128;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
   is
      Key : Rose.Crypto.AES.Expanded_Key;
   begin
      Rose.Crypto.AES.Expand (K, Key);
      Seal_Expanded (Key, N, AAD, Data, Tag);
   end Seal;

   ----------
   -- Seal --
   ----------

   procedure Seal
     (K    : Key_256;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
   is
      Key : Rose.Crypto.AES.Expanded_Key;
   begin
      Rose.Crypto.AES.Expand (K, Key);
      Seal_Expanded (Key, N, AAD, Data, Tag);
   end Seal;

   -------------------
   -- Seal_Expanded --
   -------------------

   procedure Seal_Expanded
     (Key  : in out Rose.Crypto.AES.Expanded_Key;
      N    : Nonce;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type)
   is
   begin
      Crypt (Key, N, Data);
      Compute_Tag (Key, N, AAD, Data, Tag);
      Rose.Crypto.AES.Wipe (Key);
   end Seal_Expanded;

   -----------
   -- Store --
   -----------

   procedure Store
     (Item : Element;
      Data : out Storage_Array)
   is
   begin
      for K in Item'Range loop
         declare
            Word  : constant Unsigned_32 := Reverse_Bits (Item (K));
            First : constant Storage_Offset :=
                      Data'First + Storage_Offset (4 * K);
         begin
            for I in 0 .. 3 loop
               Data (First + Storage_Offset (I)) :=
                 Storage_Element (Shift_Right (Word, 8 * (3 - I)) and 16#FF#);
            end loop;
         end;
      end loop;
   end Store;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Element) is
      View : Element
        with Import, Volatile, Address => Item'Address;
   begin
      for K in View'Range loop
         View (K) := 0;
      end loop;
   end Wipe;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Storage_Array) is
      View : Storage_Array (Item'Range)
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

end Rose.Crypto.AES_GCM;
