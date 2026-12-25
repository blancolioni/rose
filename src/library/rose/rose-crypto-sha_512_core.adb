package body Rose.Crypto.SHA_512_Core is

   use Interfaces;
   use System.Storage_Elements;

   K : constant array (0 .. 79) of Unsigned_64 :=
         (16#428A2F98D728AE22#, 16#7137449123EF65CD#,
          16#B5C0FBCFEC4D3B2F#, 16#E9B5DBA58189DBBC#,
          16#3956C25BF348B538#, 16#59F111F1B605D019#,
          16#923F82A4AF194F9B#, 16#AB1C5ED5DA6D8118#,
          16#D807AA98A3030242#, 16#12835B0145706FBE#,
          16#243185BE4EE4B28C#, 16#550C7DC3D5FFB4E2#,
          16#72BE5D74F27B896F#, 16#80DEB1FE3B1696B1#,
          16#9BDC06A725C71235#, 16#C19BF174CF692694#,
          16#E49B69C19EF14AD2#, 16#EFBE4786384F25E3#,
          16#0FC19DC68B8CD5B5#, 16#240CA1CC77AC9C65#,
          16#2DE92C6F592B0275#, 16#4A7484AA6EA6E483#,
          16#5CB0A9DCBD41FBD4#, 16#76F988DA831153B5#,
          16#983E5152EE66DFAB#, 16#A831C66D2DB43210#,
          16#B00327C898FB213F#, 16#BF597FC7BEEF0EE4#,
          16#C6E00BF33DA88FC2#, 16#D5A79147930AA725#,
          16#06CA6351E003826F#, 16#142929670A0E6E70#,
          16#27B70A8546D22FFC#, 16#2E1B21385C26C926#,
          16#4D2C6DFC5AC42AED#, 16#53380D139D95B3DF#,
          16#650A73548BAF63DE#, 16#766A0ABB3C77B2A8#,
          16#81C2C92E47EDAEE6#, 16#92722C851482353B#,
          16#A2BFE8A14CF10364#, 16#A81A664BBC423001#,
          16#C24B8B70D0F89791#, 16#C76C51A30654BE30#,
          16#D192E819D6EF5218#, 16#D69906245565A910#,
          16#F40E35855771202A#, 16#106AA07032BBD1B8#,
          16#19A4C116B8D2D0C8#, 16#1E376C085141AB53#,
          16#2748774CDF8EEB99#, 16#34B0BCB5E19B48A8#,
          16#391C0CB3C5C95A63#, 16#4ED8AA4AE3418ACB#,
          16#5B9CCA4F7763E373#, 16#682E6FF3D6B2B8A3#,
          16#748F82EE5DEFB2FC#, 16#78A5636F43172F60#,
          16#84C87814A1F0AB72#, 16#8CC702081A6439EC#,
          16#90BEFFFA23631E28#, 16#A4506CEBDE82BDE9#,
          16#BEF9A3F7B2C67915#, 16#C67178F2E372532B#,
          16#CA273ECEEA26619C#, 16#D186B8C721C0C207#,
          16#EADA7DD6CDE0EB1E#, 16#F57D4F7FEE6ED178#,
          16#06F067AA72176FBA#, 16#0A637DC5A2C898A6#,
          16#113F9804BEF90DAE#, 16#1B710B35131C471B#,
          16#28DB77F523047D84#, 16#32CAAB7B40C72493#,
          16#3C9EBE0A15C9BEBC#, 16#431D67C49C100D4C#,
          16#4CC5D4BECB3E42B6#, 16#597F299CFC657E2A#,
          16#5FCB6FAB3AD6FAEC#, 16#6C44198C4A475817#);

   procedure Compress
     (State : in out State_Array;
      Block : Storage_Array);
   --  Mix the 128 bytes of Block into State.

   procedure Put_Byte
     (Item    : in out Context;
      Element : Storage_Element);
   --  Add one byte to the block, and compress the block when it is full.

   --------------
   -- Compress --
   --------------

   procedure Compress
     (State : in out State_Array;
      Block : Storage_Array)
   is
      W : array (0 .. 79) of Unsigned_64;
      A : Unsigned_64 := State (0);
      B : Unsigned_64 := State (1);
      C : Unsigned_64 := State (2);
      D : Unsigned_64 := State (3);
      E : Unsigned_64 := State (4);
      F : Unsigned_64 := State (5);
      G : Unsigned_64 := State (6);
      H : Unsigned_64 := State (7);
   begin
      for I in 0 .. 15 loop
         declare
            First : constant Storage_Offset :=
                      Block'First + Storage_Offset (8 * I);
            Word  : Unsigned_64 := 0;
         begin
            for J in Storage_Offset range 0 .. 7 loop
               Word := Shift_Left (Word, 8)
                 or Unsigned_64 (Block (First + J));
            end loop;
            W (I) := Word;
         end;
      end loop;

      for I in 16 .. 79 loop
         declare
            S0 : constant Unsigned_64 :=
                   Rotate_Right (W (I - 15), 1)
                   xor Rotate_Right (W (I - 15), 8)
                   xor Shift_Right (W (I - 15), 7);
            S1 : constant Unsigned_64 :=
                   Rotate_Right (W (I - 2), 19)
                   xor Rotate_Right (W (I - 2), 61)
                   xor Shift_Right (W (I - 2), 6);
         begin
            W (I) := W (I - 16) + S0 + W (I - 7) + S1;
         end;
      end loop;

      for I in 0 .. 79 loop
         declare
            S1    : constant Unsigned_64 :=
                      Rotate_Right (E, 14) xor Rotate_Right (E, 18)
                      xor Rotate_Right (E, 41);
            Ch    : constant Unsigned_64 := (E and F) xor ((not E) and G);
            Temp1 : constant Unsigned_64 := H + S1 + Ch + K (I) + W (I);
            S0    : constant Unsigned_64 :=
                      Rotate_Right (A, 28) xor Rotate_Right (A, 34)
                      xor Rotate_Right (A, 39);
            Maj   : constant Unsigned_64 :=
                      (A and B) xor (A and C) xor (B and C);
            Temp2 : constant Unsigned_64 := S0 + Maj;
         begin
            H := G;
            G := F;
            F := E;
            E := D + Temp1;
            D := C;
            C := B;
            B := A;
            A := Temp1 + Temp2;
         end;
      end loop;

      State (0) := State (0) + A;
      State (1) := State (1) + B;
      State (2) := State (2) + C;
      State (3) := State (3) + D;
      State (4) := State (4) + E;
      State (5) := State (5) + F;
      State (6) := State (6) + G;
      State (7) := State (7) + H;
   end Compress;

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Item   : in out Context;
      Result : out System.Storage_Elements.Storage_Array)
   is
      High : constant Unsigned_64 := Shift_Right (Item.Length, 61);
      Low  : constant Unsigned_64 := Shift_Left (Item.Length, 3);
      --  The length in bits, as a 128-bit number.

      procedure Put_Word (Word : Unsigned_64);
      --  Add the eight bytes of Word, big-endian.

      --------------
      -- Put_Word --
      --------------

      procedure Put_Word (Word : Unsigned_64) is
      begin
         for I in reverse 0 .. 7 loop
            Put_Byte
              (Item, Storage_Element (Shift_Right (Word, 8 * I) and 16#FF#));
         end loop;
      end Put_Word;

   begin

      --  Padding: a one bit, zeros up to 16 bytes before the end of a
      --  block, and then the length in bits, big-endian.

      Put_Byte (Item, 16#80#);
      while Item.Filled /= Block_Length - 16 loop
         Put_Byte (Item, 0);
      end loop;
      Put_Word (High);
      Put_Word (Low);

      for I in 0 .. Result'Length - 1 loop
         Result (Result'First + Storage_Offset (I)) :=
           Storage_Element
             (Shift_Right (Item.State (I / 8), 8 * (7 - I mod 8))
              and 16#FF#);
      end loop;
   end Finish;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Item    : out Context;
      Initial : State_Array)
   is
   begin
      Item := (State  => Initial,
               Block  => (others => 0),
               Filled => 0,
               Length => 0);
   end Initialize;

   --------------
   -- Put_Byte --
   --------------

   procedure Put_Byte
     (Item    : in out Context;
      Element : Storage_Element)
   is
   begin
      Item.Filled := Item.Filled + 1;
      Item.Block (Item.Filled) := Element;
      if Item.Filled = Block_Length then
         Compress (Item.State, Item.Block);
         Item.Filled := 0;
      end if;
   end Put_Byte;

   ------------
   -- Update --
   ------------

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array)
   is
   begin
      for Element of Data loop
         Put_Byte (Item, Element);
      end loop;
      Item.Length := Item.Length + Unsigned_64 (Data'Length);
   end Update;

end Rose.Crypto.SHA_512_Core;
