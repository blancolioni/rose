package body Rose.Crypto.Poly1305 is

   use Interfaces;
   use System.Storage_Elements;

   Mask_26 : constant := 16#3FF_FFFF#;

   Full_Block : constant Unsigned_32 := 2 ** 24;
   --  The bit above a full block's 128, in its top limb: RFC 8439 adds a
   --  one byte after every block, and a short last block has it in the
   --  block itself.

   procedure Add_Block
     (Item     : in out Context;
      Block    : Storage_Array;
      High_Bit : Unsigned_32)
     with Pre => Block'Length = Block_Length;
   --  H := (H + Block + High_Bit * 2 ** 104) * R, reduced mod 2 ** 130 - 5
   --  enough that every limb fits in 26 bits and a little more.

   procedure Carry (H : in out Limbs);
   --  Carry each limb into the next, and the top one back into the first
   --  times 5, since 2 ** 130 = 5 mod 2 ** 130 - 5.

   procedure Wipe (Item : in out Context)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again.

   function Word_At
     (Data  : Storage_Array;
      First : Storage_Offset)
      return Unsigned_32
   is (Unsigned_32 (Data (First))
       or Shift_Left (Unsigned_32 (Data (First + 1)), 8)
       or Shift_Left (Unsigned_32 (Data (First + 2)), 16)
       or Shift_Left (Unsigned_32 (Data (First + 3)), 24));
   --  The little-endian word at Data (First .. First + 3).

   ---------------
   -- Add_Block --
   ---------------

   procedure Add_Block
     (Item     : in out Context;
      Block    : Storage_Array;
      High_Bit : Unsigned_32)
   is
      F  : constant Storage_Offset := Block'First;
      R0 : constant Unsigned_64 := Unsigned_64 (Item.R (0));
      R1 : constant Unsigned_64 := Unsigned_64 (Item.R (1));
      R2 : constant Unsigned_64 := Unsigned_64 (Item.R (2));
      R3 : constant Unsigned_64 := Unsigned_64 (Item.R (3));
      R4 : constant Unsigned_64 := Unsigned_64 (Item.R (4));
      S1 : constant Unsigned_64 := R1 * 5;
      S2 : constant Unsigned_64 := R2 * 5;
      S3 : constant Unsigned_64 := R3 * 5;
      S4 : constant Unsigned_64 := R4 * 5;
      H0 : constant Unsigned_64 :=
             Unsigned_64
               (Item.H (0) + (Word_At (Block, F) and Mask_26));
      H1 : constant Unsigned_64 :=
             Unsigned_64
               (Item.H (1)
                + (Shift_Right (Word_At (Block, F + 3), 2) and Mask_26));
      H2 : constant Unsigned_64 :=
             Unsigned_64
               (Item.H (2)
                + (Shift_Right (Word_At (Block, F + 6), 4) and Mask_26));
      H3 : constant Unsigned_64 :=
             Unsigned_64
               (Item.H (3)
                + (Shift_Right (Word_At (Block, F + 9), 6) and Mask_26));
      H4 : constant Unsigned_64 :=
             Unsigned_64
               (Item.H (4)
                + (Shift_Right (Word_At (Block, F + 12), 8) or High_Bit));

      --  The product, with the parts above 2 ** 130 folded back in times
      --  5 (S1 to S4).

      D0 : Unsigned_64 := H0 * R0 + H1 * S4 + H2 * S3 + H3 * S2 + H4 * S1;
      D1 : Unsigned_64 := H0 * R1 + H1 * R0 + H2 * S4 + H3 * S3 + H4 * S2;
      D2 : Unsigned_64 := H0 * R2 + H1 * R1 + H2 * R0 + H3 * S4 + H4 * S3;
      D3 : Unsigned_64 := H0 * R3 + H1 * R2 + H2 * R1 + H3 * R0 + H4 * S4;
      D4 : Unsigned_64 := H0 * R4 + H1 * R3 + H2 * R2 + H3 * R1 + H4 * R0;
   begin
      D1 := D1 + Shift_Right (D0, 26);
      D0 := D0 and Mask_26;
      D2 := D2 + Shift_Right (D1, 26);
      D1 := D1 and Mask_26;
      D3 := D3 + Shift_Right (D2, 26);
      D2 := D2 and Mask_26;
      D4 := D4 + Shift_Right (D3, 26);
      D3 := D3 and Mask_26;
      D0 := D0 + Shift_Right (D4, 26) * 5;
      D4 := D4 and Mask_26;
      D1 := D1 + Shift_Right (D0, 26);
      D0 := D0 and Mask_26;

      Item.H := (Unsigned_32 (D0), Unsigned_32 (D1), Unsigned_32 (D2),
                 Unsigned_32 (D3), Unsigned_32 (D4));
   end Add_Block;

   ------------------
   -- Authenticate --
   ------------------

   function Authenticate
     (K       : Key;
      Message : System.Storage_Elements.Storage_Array)
      return Tag_Type
   is
      Item   : Context;
      Result : Tag_Type;
   begin
      Initialize (Item, K);
      Update (Item, Message);
      Finish (Item, Result);
      return Result;
   end Authenticate;

   -----------
   -- Carry --
   -----------

   procedure Carry (H : in out Limbs) is
   begin
      for I in 1 .. 4 loop
         H (I) := H (I) + Shift_Right (H (I - 1), 26);
         H (I - 1) := H (I - 1) and Mask_26;
      end loop;
      H (0) := H (0) + Shift_Right (H (4), 26) * 5;
      H (4) := H (4) and Mask_26;
      H (1) := H (1) + Shift_Right (H (0), 26);
      H (0) := H (0) and Mask_26;
   end Carry;

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Item   : in out Context;
      Result : out Tag_Type)
   is
      H      : Limbs;
      G      : Limbs;
      Take_G : Unsigned_32;
      W      : Words;
      Sum    : Unsigned_64 := 0;
   begin
      if Item.Filled > 0 then
         declare
            Last : Storage_Array (1 .. Block_Length) := (others => 0);
         begin
            Last (1 .. Item.Filled) := Item.Buffer (1 .. Item.Filled);
            Last (Item.Filled + 1) := 1;
            Add_Block (Item, Last, 0);
         end;
      end if;

      --  Twice, so that no limb is left above 26 bits: H is then below
      --  2 ** 130, and so below twice the prime.

      H := Item.H;
      Carry (H);
      Carry (H);

      --  G := H + 5 - 2 ** 130, which is H mod 2 ** 130 - 5 if H is at
      --  least the prime. The top limb's sign bit says whether it is,
      --  and is turned into a mask that picks G or H without a branch.

      G (0) := H (0) + 5;
      for I in 1 .. 4 loop
         G (I) := H (I) + Shift_Right (G (I - 1), 26);
         G (I - 1) := G (I - 1) and Mask_26;
      end loop;
      G (4) := G (4) - 2 ** 26;

      Take_G := Shift_Right (G (4), 31) - 1;
      for I in H'Range loop
         H (I) := (H (I) and not Take_G) or (G (I) and Take_G);
      end loop;

      --  The low 128 bits, in 32-bit words, plus S, mod 2 ** 128.

      W (0) := H (0) or Shift_Left (H (1), 26);
      W (1) := Shift_Right (H (1), 6) or Shift_Left (H (2), 20);
      W (2) := Shift_Right (H (2), 12) or Shift_Left (H (3), 14);
      W (3) := Shift_Right (H (3), 18) or Shift_Left (H (4), 8);

      for I in W'Range loop
         Sum := Unsigned_64 (W (I)) + Unsigned_64 (Item.S (I))
           + Shift_Right (Sum, 32);
         for J in 0 .. 3 loop
            Result (Result'First + Storage_Offset (4 * I + J)) :=
              Storage_Element (Shift_Right (Sum, 8 * J) and 16#FF#);
         end loop;
      end loop;

      Wipe (Item);
   end Finish;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Item : out Context;
      K    : Key)
   is
      F : constant Storage_Offset := K'First;
   begin

      --  R is clamped (RFC 8439, 2.5): the top four bits of every fourth
      --  byte and the bottom two of bytes 4, 8 and 12 are cleared. The
      --  masks do that while splitting it into limbs.

      Item.R :=
        (Word_At (K, F) and 16#3FF_FFFF#,
         Shift_Right (Word_At (K, F + 3), 2) and 16#3FF_FF03#,
         Shift_Right (Word_At (K, F + 6), 4) and 16#3FF_C0FF#,
         Shift_Right (Word_At (K, F + 9), 6) and 16#3F0_3FFF#,
         Shift_Right (Word_At (K, F + 12), 8) and 16#00F_FFFF#);

      for I in Item.S'Range loop
         Item.S (I) := Word_At (K, F + 16 + Storage_Offset (4 * I));
      end loop;

      Item.H := (others => 0);
      Item.Buffer := (others => 0);
      Item.Filled := 0;
   end Initialize;

   ---------
   -- Pad --
   ---------

   procedure Pad (Item : in out Context) is
   begin
      if Item.Filled > 0 then
         Update (Item, (1 .. Block_Length - Item.Filled => 0));
      end if;
   end Pad;

   ------------
   -- Update --
   ------------

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array)
   is
      Next : Storage_Offset := Data'First;
   begin
      while Next <= Data'Last loop
         if Item.Filled = 0 and then Data'Last - Next >= Block_Length - 1
         then
            Add_Block
              (Item, Data (Next .. Next + Block_Length - 1), Full_Block);
            Next := Next + Block_Length;
         else
            Item.Filled := Item.Filled + 1;
            Item.Buffer (Item.Filled) := Data (Next);
            Next := Next + 1;
            if Item.Filled = Block_Length then
               declare
                  Block : constant Storage_Array := Item.Buffer;
               begin
                  Add_Block (Item, Block, Full_Block);
               end;
               Item.Filled := 0;
            end if;
         end if;
      end loop;
   end Update;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Context) is
      View : Context
        with Import, Volatile, Address => Item'Address;
   begin
      View.R := (others => 0);
      View.S := (others => 0);
      View.H := (others => 0);
      View.Buffer := (others => 0);
      View.Filled := 0;
   end Wipe;

end Rose.Crypto.Poly1305;
