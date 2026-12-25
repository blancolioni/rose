package body Rose.Crypto.ChaCha20 is

   use Interfaces;
   use System.Storage_Elements;

   type State is array (0 .. 15) of Unsigned_32;

   Sigma : constant State :=
             (16#6170_7865#, 16#3320_646E#, 16#7962_2D32#, 16#6B20_6574#,
              others => 0);
   --  "expand 32-byte k", the first four words of every block.

   procedure Quarter_Round
     (S          : in out State;
      A, B, C, D : Natural)
     with Inline;

   function Word_At
     (Data  : Storage_Array;
      First : Storage_Offset)
      return Unsigned_32
   is (Unsigned_32 (Data (First))
       or Shift_Left (Unsigned_32 (Data (First + 1)), 8)
       or Shift_Left (Unsigned_32 (Data (First + 2)), 16)
       or Shift_Left (Unsigned_32 (Data (First + 3)), 24));
   --  The little-endian word at Data (First .. First + 3).

   procedure Wipe (Item : in out State)
     with No_Inline;

   procedure Wipe (Item : in out Block)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again.

   --------------------
   -- Block_Function --
   --------------------

   procedure Block_Function
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Result  : out Block)
   is
      Input : State := Sigma;
      Work  : State;
   begin
      for I in 0 .. 7 loop
         Input (4 + I) := Word_At (K, K'First + Storage_Offset (4 * I));
      end loop;
      Input (12) := Counter;
      for I in 0 .. 2 loop
         Input (13 + I) := Word_At (N, N'First + Storage_Offset (4 * I));
      end loop;

      Work := Input;
      for Double_Round in 1 .. 10 loop
         Quarter_Round (Work, 0, 4, 8, 12);
         Quarter_Round (Work, 1, 5, 9, 13);
         Quarter_Round (Work, 2, 6, 10, 14);
         Quarter_Round (Work, 3, 7, 11, 15);
         Quarter_Round (Work, 0, 5, 10, 15);
         Quarter_Round (Work, 1, 6, 11, 12);
         Quarter_Round (Work, 2, 7, 8, 13);
         Quarter_Round (Work, 3, 4, 9, 14);
      end loop;

      for I in State'Range loop
         declare
            Word  : constant Unsigned_32 := Work (I) + Input (I);
            First : constant Storage_Offset :=
                      Result'First + Storage_Offset (4 * I);
         begin
            Result (First) := Storage_Element (Word and 16#FF#);
            Result (First + 1) :=
              Storage_Element (Shift_Right (Word, 8) and 16#FF#);
            Result (First + 2) :=
              Storage_Element (Shift_Right (Word, 16) and 16#FF#);
            Result (First + 3) := Storage_Element (Shift_Right (Word, 24));
         end;
      end loop;

      Wipe (Input);
      Wipe (Work);
   end Block_Function;

   ----------
   -- Fits --
   ----------

   function Fits
     (Counter : Block_Counter;
      Length  : Storage_Count)
      return Boolean
   is
      Blocks : constant Unsigned_64 :=
                 (Unsigned_64 (Length) + Block_Length - 1) / Block_Length;
   begin
      return Blocks <= 2 ** 32 - Unsigned_64 (Counter);
   end Fits;

   ---------------
   -- Keystream --
   ---------------

   procedure Keystream
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Result  : out Storage_Array)
   is
   begin
      Result := (others => 0);
      Xor_Keystream (K, Counter, N, Result);
   end Keystream;

   -------------------
   -- Quarter_Round --
   -------------------

   procedure Quarter_Round
     (S          : in out State;
      A, B, C, D : Natural)
   is
   begin
      S (A) := S (A) + S (B);
      S (D) := Rotate_Left (S (D) xor S (A), 16);
      S (C) := S (C) + S (D);
      S (B) := Rotate_Left (S (B) xor S (C), 12);
      S (A) := S (A) + S (B);
      S (D) := Rotate_Left (S (D) xor S (A), 8);
      S (C) := S (C) + S (D);
      S (B) := Rotate_Left (S (B) xor S (C), 7);
   end Quarter_Round;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out State) is
      View : State
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Block) is
      View : Block
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

   -------------------
   -- Xor_Keystream --
   -------------------

   procedure Xor_Keystream
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Data    : in out Storage_Array)
   is
      Stream : Block;
      Next   : Block_Counter := Counter;
      First  : Storage_Offset := Data'First;
   begin
      while First <= Data'Last loop
         Block_Function (K, Next, N, Stream);
         declare
            Last : constant Storage_Offset :=
                     Storage_Offset'Min (Data'Last, First + Block_Length - 1);
         begin
            for I in First .. Last loop
               Data (I) := Data (I) xor Stream (Stream'First + (I - First));
            end loop;
            First := Last + 1;
         end;

         --  The precondition says that a block after the last one that
         --  the counter can number is never needed, so the counter wraps
         --  only after the last block, and is not used again.

         Next := Next + 1;
      end loop;
      Wipe (Stream);
   end Xor_Keystream;

end Rose.Crypto.ChaCha20;
