package body Rose.Crypto.AES is

   use Interfaces;
   use System.Storage_Elements;

   --  A byte's place in a block is 4 * column + row (FIPS 197, 3.4), so
   --  in each half of a word of Sliced, the bits of row R are R, R + 4,
   --  R + 8 and R + 12, and those of column C are 4 * C to 4 * C + 3.

   Row : constant array (0 .. 3) of Unsigned_32 :=
           (16#1111_1111#, 16#2222_2222#, 16#4444_4444#, 16#8888_8888#);

   Low_Columns  : constant array (1 .. 3) of Unsigned_32 :=
                    (16#0FFF_0FFF#, 16#00FF_00FF#, 16#000F_000F#);
   High_Columns : constant array (1 .. 3) of Unsigned_32 :=
                    (16#F000_F000#, 16#FF00_FF00#, 16#FFF0_FFF0#);
   --  For ShiftRows by R: the columns 0 .. 3 - R, which take the byte R
   --  columns to their right, and the columns 4 - R .. 3, which take one
   --  from the left of the block.

   Round_Constants : constant array (1 .. 10) of Unsigned_32 :=
                       (16#01#, 16#02#, 16#04#, 16#08#, 16#10#,
                        16#20#, 16#40#, 16#80#, 16#1B#, 16#36#);

   Pair_Length : constant := 2 * Block_Length;

   subtype Pair is Storage_Array (1 .. Pair_Length);

   type Word_Array is array (0 .. 59) of Unsigned_32;
   --  The words of the key schedule (FIPS 197, 5.2).

   procedure Add_Round_Key
     (Q   : in out Sliced;
      Key : Sliced);

   procedure Encrypt_Sliced
     (Key : Expanded_Key;
      Q   : in out Sliced);
   --  The cipher (FIPS 197, 5.1) on both blocks of Q.

   procedure Expand_Key
     (K      : Storage_Array;
      Result : out Expanded_Key)
     with Pre => K'Length in 16 | 32;

   procedure Mix_Columns (Q : in out Sliced);

   procedure Pack
     (Data : Pair;
      Q    : out Sliced);

   function Rotate_Rows (X : Unsigned_32) return Unsigned_32;
   --  Row R of each column takes the byte of row R + 1, and row 3 that
   --  of row 0.

   procedure Shift_Rows (Q : in out Sliced);

   procedure Sub_Bytes (Q : in out Sliced);

   function Sub_Word (W : Unsigned_32) return Unsigned_32;
   --  The S-box of each byte of W.

   procedure Unpack
     (Q    : Sliced;
      Data : out Pair);

   procedure Wipe (Item : in out Sliced)
     with No_Inline;

   procedure Wipe (Item : in out Storage_Array)
     with No_Inline;

   procedure Wipe (Item : in out Word_Array)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again.

   -------------------
   -- Add_Round_Key --
   -------------------

   procedure Add_Round_Key
     (Q   : in out Sliced;
      Key : Sliced)
   is
   begin
      for J in Q'Range loop
         Q (J) := Q (J) xor Key (J);
      end loop;
   end Add_Round_Key;

   -------------
   -- Encrypt --
   -------------

   procedure Encrypt
     (Key  : Expanded_Key;
      Data : in out System.Storage_Elements.Storage_Array)
   is
      Buffer : Pair;
      Q      : Sliced;
      Next   : Storage_Offset := Data'First;
   begin
      while Next <= Data'Last loop
         declare
            Count : constant Storage_Count :=
                      Storage_Count'Min (Pair_Length, Data'Last - Next + 1);
         begin
            Buffer := (others => 0);
            Buffer (1 .. Count) := Data (Next .. Next + Count - 1);
            Pack (Buffer, Q);
            Encrypt_Sliced (Key, Q);
            Unpack (Q, Buffer);
            Data (Next .. Next + Count - 1) := Buffer (1 .. Count);
            Next := Next + Count;
         end;
      end loop;
      Wipe (Buffer);
      Wipe (Q);
   end Encrypt;

   --------------------
   -- Encrypt_Sliced --
   --------------------

   procedure Encrypt_Sliced
     (Key : Expanded_Key;
      Q   : in out Sliced)
   is
   begin
      Add_Round_Key (Q, Key.Keys (0));
      for Round in 1 .. Key.Rounds - 1 loop
         Sub_Bytes (Q);
         Shift_Rows (Q);
         Mix_Columns (Q);
         Add_Round_Key (Q, Key.Keys (Round));
      end loop;
      Sub_Bytes (Q);
      Shift_Rows (Q);
      Add_Round_Key (Q, Key.Keys (Key.Rounds));
   end Encrypt_Sliced;

   ------------
   -- Expand --
   ------------

   procedure Expand
     (K      : Key_128;
      Result : out Expanded_Key)
   is
   begin
      Expand_Key (Storage_Array (K), Result);
   end Expand;

   ------------
   -- Expand --
   ------------

   procedure Expand
     (K      : Key_256;
      Result : out Expanded_Key)
   is
   begin
      Expand_Key (Storage_Array (K), Result);
   end Expand;

   ----------------
   -- Expand_Key --
   ----------------

   procedure Expand_Key
     (K      : Storage_Array;
      Result : out Expanded_Key)
   is
      Nk     : constant Natural := Natural (K'Length) / 4;
      Rounds : constant Natural := Nk + 6;
      W      : Word_Array := (others => 0);
      Buffer : Pair;
   begin

      --  FIPS 197, 5.2.

      for I in 0 .. Nk - 1 loop
         declare
            First : constant Storage_Offset :=
                      K'First + Storage_Offset (4 * I);
         begin
            W (I) := Shift_Left (Unsigned_32 (K (First)), 24)
              or Shift_Left (Unsigned_32 (K (First + 1)), 16)
              or Shift_Left (Unsigned_32 (K (First + 2)), 8)
              or Unsigned_32 (K (First + 3));
         end;
      end loop;

      for I in Nk .. 4 * (Rounds + 1) - 1 loop
         declare
            Temp : Unsigned_32 := W (I - 1);
         begin
            if I mod Nk = 0 then
               Temp := Sub_Word (Rotate_Left (Temp, 8))
                 xor Shift_Left (Round_Constants (I / Nk), 24);
            elsif Nk > 6 and then I mod Nk = 4 then
               Temp := Sub_Word (Temp);
            end if;
            W (I) := W (I - Nk) xor Temp;
         end;
      end loop;

      --  Each round key goes into both blocks.

      Result.Rounds := Rounds;
      Result.Keys := (others => (others => 0));
      for Round in 0 .. Rounds loop
         for I in 0 .. 3 loop
            for J in 0 .. 3 loop
               declare
                  Byte : constant Storage_Element :=
                           Storage_Element
                             (Shift_Right (W (4 * Round + I), 8 * (3 - J))
                              and 16#FF#);
                  Place : constant Storage_Offset :=
                            Storage_Offset (4 * I + J + 1);
               begin
                  Buffer (Place) := Byte;
                  Buffer (Place + Block_Length) := Byte;
               end;
            end loop;
         end loop;
         Pack (Buffer, Result.Keys (Round));
      end loop;

      Wipe (W);
      Wipe (Buffer);
   end Expand_Key;

   -----------------
   -- Mix_Columns --
   -----------------

   procedure Mix_Columns (Q : in out Sliced) is
      R1, R2, R3, T, X : Sliced;
   begin

      --  Each byte of a column becomes 2 * (A0 + A1) + A1 + A2 + A3,
      --  where A0 is the byte and A1 to A3 those below it, cyclically
      --  (FIPS 197, 5.1.3).

      for J in Q'Range loop
         R1 (J) := Rotate_Rows (Q (J));
         R2 (J) := Rotate_Rows (R1 (J));
         R3 (J) := Rotate_Rows (R2 (J));
         T (J) := Q (J) xor R1 (J);
      end loop;

      --  X is 2 * T in GF(2 ** 8), modulo x ** 8 + x ** 4 + x ** 3 + x + 1.

      X := (0 => T (7),
            1 => T (0) xor T (7),
            2 => T (1),
            3 => T (2) xor T (7),
            4 => T (3) xor T (7),
            5 => T (4),
            6 => T (5),
            7 => T (6));

      for J in Q'Range loop
         Q (J) := X (J) xor R1 (J) xor R2 (J) xor R3 (J);
      end loop;
   end Mix_Columns;

   ----------
   -- Pack --
   ----------

   procedure Pack
     (Data : Pair;
      Q    : out Sliced)
   is
   begin
      Q := (others => 0);
      for P in 0 .. Pair_Length - 1 loop
         declare
            Byte : constant Unsigned_32 :=
                     Unsigned_32 (Data (Storage_Offset (P + 1)));
         begin
            for J in Q'Range loop
               Q (J) := Q (J) or Shift_Left (Shift_Right (Byte, J) and 1, P);
            end loop;
         end;
      end loop;
   end Pack;

   -----------------
   -- Rotate_Rows --
   -----------------

   function Rotate_Rows (X : Unsigned_32) return Unsigned_32 is
   begin
      return (Shift_Right (X, 1) and not Row (3))
        or (Shift_Left (X, 3) and Row (3));
   end Rotate_Rows;

   ----------------
   -- Shift_Rows --
   ----------------

   procedure Shift_Rows (Q : in out Sliced) is
   begin

      --  Row R moves R columns to the left, cyclically (FIPS 197,
      --  5.1.2). A bit that a shift carries into the other block is
      --  always outside the columns that take it.

      for J in Q'Range loop
         declare
            X      : constant Unsigned_32 := Q (J);
            Result : Unsigned_32 := X and Row (0);
         begin
            for R in 1 .. 3 loop
               Result := Result
                 or (Shift_Right (X and Row (R), 4 * R) and Low_Columns (R))
                 or (Shift_Left (X and Row (R), 16 - 4 * R)
                     and High_Columns (R));
            end loop;
            Q (J) := Result;
         end;
      end loop;
   end Shift_Rows;

   ---------------
   -- Sub_Bytes --
   ---------------

   procedure Sub_Bytes (Q : in out Sliced) is

      --  The S-box circuit of Boyar and Peralta, "A depth-16 circuit for
      --  the AES S-box" (2011): a linear layer, a nonlinear middle and a
      --  linear layer, with U0 the most significant bit of each byte and
      --  S0 that of its S-box.

      U0 : constant Unsigned_32 := Q (7);
      U1 : constant Unsigned_32 := Q (6);
      U2 : constant Unsigned_32 := Q (5);
      U3 : constant Unsigned_32 := Q (4);
      U4 : constant Unsigned_32 := Q (3);
      U5 : constant Unsigned_32 := Q (2);
      U6 : constant Unsigned_32 := Q (1);
      U7 : constant Unsigned_32 := Q (0);

      T1  : constant Unsigned_32 := U0 xor U3;
      T2  : constant Unsigned_32 := U0 xor U5;
      T3  : constant Unsigned_32 := U0 xor U6;
      T4  : constant Unsigned_32 := U3 xor U5;
      T5  : constant Unsigned_32 := U4 xor U6;
      T6  : constant Unsigned_32 := T1 xor T5;
      T7  : constant Unsigned_32 := U1 xor U2;
      T8  : constant Unsigned_32 := U7 xor T6;
      T9  : constant Unsigned_32 := U7 xor T7;
      T10 : constant Unsigned_32 := T6 xor T7;
      T11 : constant Unsigned_32 := U1 xor U5;
      T12 : constant Unsigned_32 := U2 xor U5;
      T13 : constant Unsigned_32 := T3 xor T4;
      T14 : constant Unsigned_32 := T6 xor T11;
      T15 : constant Unsigned_32 := T5 xor T11;
      T16 : constant Unsigned_32 := T5 xor T12;
      T17 : constant Unsigned_32 := T9 xor T16;
      T18 : constant Unsigned_32 := U3 xor U7;
      T19 : constant Unsigned_32 := T7 xor T18;
      T20 : constant Unsigned_32 := T1 xor T19;
      T21 : constant Unsigned_32 := U6 xor U7;
      T22 : constant Unsigned_32 := T7 xor T21;
      T23 : constant Unsigned_32 := T2 xor T22;
      T24 : constant Unsigned_32 := T2 xor T10;
      T25 : constant Unsigned_32 := T20 xor T17;
      T26 : constant Unsigned_32 := T3 xor T16;
      T27 : constant Unsigned_32 := T1 xor T12;

      M1  : constant Unsigned_32 := T13 and T6;
      M2  : constant Unsigned_32 := T23 and T8;
      M3  : constant Unsigned_32 := T14 xor M1;
      M4  : constant Unsigned_32 := T19 and U7;
      M5  : constant Unsigned_32 := M4 xor M1;
      M6  : constant Unsigned_32 := T3 and T16;
      M7  : constant Unsigned_32 := T22 and T9;
      M8  : constant Unsigned_32 := T26 xor M6;
      M9  : constant Unsigned_32 := T20 and T17;
      M10 : constant Unsigned_32 := M9 xor M6;
      M11 : constant Unsigned_32 := T1 and T15;
      M12 : constant Unsigned_32 := T4 and T27;
      M13 : constant Unsigned_32 := M12 xor M11;
      M14 : constant Unsigned_32 := T2 and T10;
      M15 : constant Unsigned_32 := M14 xor M11;
      M16 : constant Unsigned_32 := M3 xor M2;
      M17 : constant Unsigned_32 := M5 xor T24;
      M18 : constant Unsigned_32 := M8 xor M7;
      M19 : constant Unsigned_32 := M10 xor M15;
      M20 : constant Unsigned_32 := M16 xor M13;
      M21 : constant Unsigned_32 := M17 xor M15;
      M22 : constant Unsigned_32 := M18 xor M13;
      M23 : constant Unsigned_32 := M19 xor T25;
      M24 : constant Unsigned_32 := M22 xor M23;
      M25 : constant Unsigned_32 := M22 and M20;
      M26 : constant Unsigned_32 := M21 xor M25;
      M27 : constant Unsigned_32 := M20 xor M21;
      M28 : constant Unsigned_32 := M23 xor M25;
      M29 : constant Unsigned_32 := M28 and M27;
      M30 : constant Unsigned_32 := M26 and M24;
      M31 : constant Unsigned_32 := M20 and M23;
      M32 : constant Unsigned_32 := M27 and M31;
      M33 : constant Unsigned_32 := M27 xor M25;
      M34 : constant Unsigned_32 := M21 and M22;
      M35 : constant Unsigned_32 := M24 and M34;
      M36 : constant Unsigned_32 := M24 xor M25;
      M37 : constant Unsigned_32 := M21 xor M29;
      M38 : constant Unsigned_32 := M32 xor M33;
      M39 : constant Unsigned_32 := M23 xor M30;
      M40 : constant Unsigned_32 := M35 xor M36;
      M41 : constant Unsigned_32 := M38 xor M40;
      M42 : constant Unsigned_32 := M37 xor M39;
      M43 : constant Unsigned_32 := M37 xor M38;
      M44 : constant Unsigned_32 := M39 xor M40;
      M45 : constant Unsigned_32 := M42 xor M41;
      M46 : constant Unsigned_32 := M44 and T6;
      M47 : constant Unsigned_32 := M40 and T8;
      M48 : constant Unsigned_32 := M39 and U7;
      M49 : constant Unsigned_32 := M43 and T16;
      M50 : constant Unsigned_32 := M38 and T9;
      M51 : constant Unsigned_32 := M37 and T17;
      M52 : constant Unsigned_32 := M42 and T15;
      M53 : constant Unsigned_32 := M45 and T27;
      M54 : constant Unsigned_32 := M41 and T10;
      M55 : constant Unsigned_32 := M44 and T13;
      M56 : constant Unsigned_32 := M40 and T23;
      M57 : constant Unsigned_32 := M39 and T19;
      M58 : constant Unsigned_32 := M43 and T3;
      M59 : constant Unsigned_32 := M38 and T22;
      M60 : constant Unsigned_32 := M37 and T20;
      M61 : constant Unsigned_32 := M42 and T1;
      M62 : constant Unsigned_32 := M45 and T4;
      M63 : constant Unsigned_32 := M41 and T2;

      L0  : constant Unsigned_32 := M61 xor M62;
      L1  : constant Unsigned_32 := M50 xor M56;
      L2  : constant Unsigned_32 := M46 xor M48;
      L3  : constant Unsigned_32 := M47 xor M55;
      L4  : constant Unsigned_32 := M54 xor M58;
      L5  : constant Unsigned_32 := M49 xor M61;
      L6  : constant Unsigned_32 := M62 xor L5;
      L7  : constant Unsigned_32 := M46 xor L3;
      L8  : constant Unsigned_32 := M51 xor M59;
      L9  : constant Unsigned_32 := M52 xor M53;
      L10 : constant Unsigned_32 := M53 xor L4;
      L11 : constant Unsigned_32 := M60 xor L2;
      L12 : constant Unsigned_32 := M48 xor M51;
      L13 : constant Unsigned_32 := M50 xor L0;
      L14 : constant Unsigned_32 := M52 xor M61;
      L15 : constant Unsigned_32 := M55 xor L1;
      L16 : constant Unsigned_32 := M56 xor L0;
      L17 : constant Unsigned_32 := M57 xor L1;
      L18 : constant Unsigned_32 := M58 xor L8;
      L19 : constant Unsigned_32 := M63 xor L4;
      L20 : constant Unsigned_32 := L0 xor L1;
      L21 : constant Unsigned_32 := L1 xor L7;
      L22 : constant Unsigned_32 := L3 xor L12;
      L23 : constant Unsigned_32 := L18 xor L2;
      L24 : constant Unsigned_32 := L15 xor L9;
      L25 : constant Unsigned_32 := L6 xor L10;
      L26 : constant Unsigned_32 := L7 xor L9;
      L27 : constant Unsigned_32 := L8 xor L10;
      L28 : constant Unsigned_32 := L11 xor L14;
      L29 : constant Unsigned_32 := L11 xor L17;

   begin
      Q (7) := L6 xor L24;
      Q (6) := not (L16 xor L26);
      Q (5) := not (L19 xor L28);
      Q (4) := L6 xor L21;
      Q (3) := L20 xor L22;
      Q (2) := L25 xor L29;
      Q (1) := not (L13 xor L27);
      Q (0) := not (L6 xor L23);
   end Sub_Bytes;

   --------------
   -- Sub_Word --
   --------------

   function Sub_Word (W : Unsigned_32) return Unsigned_32 is
      Buffer : Pair := (others => 0);
      Q      : Sliced;
      Result : Unsigned_32;
   begin
      for I in 1 .. 4 loop
         Buffer (Storage_Offset (I)) :=
           Storage_Element (Shift_Right (W, 8 * (4 - I)) and 16#FF#);
      end loop;
      Pack (Buffer, Q);
      Sub_Bytes (Q);
      Unpack (Q, Buffer);
      Result := Shift_Left (Unsigned_32 (Buffer (1)), 24)
        or Shift_Left (Unsigned_32 (Buffer (2)), 16)
        or Shift_Left (Unsigned_32 (Buffer (3)), 8)
        or Unsigned_32 (Buffer (4));
      Wipe (Buffer);
      Wipe (Q);
      return Result;
   end Sub_Word;

   ------------
   -- Unpack --
   ------------

   procedure Unpack
     (Q    : Sliced;
      Data : out Pair)
   is
   begin
      for P in 0 .. Pair_Length - 1 loop
         declare
            Byte : Unsigned_32 := 0;
         begin
            for J in Q'Range loop
               Byte := Byte or Shift_Left (Shift_Right (Q (J), P) and 1, J);
            end loop;
            Data (Storage_Offset (P + 1)) := Storage_Element (Byte);
         end;
      end loop;
   end Unpack;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Key : in out Expanded_Key) is
      View : Sliced_Keys
        with Import, Volatile, Address => Key.Keys'Address;
   begin
      for Round in View'Range loop
         for J in Sliced'Range loop
            View (Round) (J) := 0;
         end loop;
      end loop;
      Key.Rounds := 0;
   end Wipe;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Sliced) is
      View : Sliced
        with Import, Volatile, Address => Item'Address;
   begin
      for J in View'Range loop
         View (J) := 0;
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

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Word_Array) is
      View : Word_Array
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

end Rose.Crypto.AES;
