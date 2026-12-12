--  The tests of Rose.Heap_Blocks, the blocks of the userland run-time
--  system's malloc (#1561), built and run on the host: "make
--  test-heap-blocks" at the top. The heap is an array here, and Grow moves
--  its end a page at a time up to a limit that each test sets.

with Ada.Calendar;
with Ada.Command_Line;
with Ada.Numerics.Discrete_Random;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Heap_Blocks;

procedure Test_Heap_Blocks is

   use System.Storage_Elements;
   use type System.Address;

   Page_Size  : constant := 4096;
   Heap_Bytes : constant := 64 * 2 ** 20;

   type Heap_Storage is new Storage_Array (1 .. Heap_Bytes + Page_Size);
   type Heap_Access is access Heap_Storage;

   Storage : constant Heap_Access := new Heap_Storage;

   Base : constant System.Address :=
     To_Address
       ((To_Integer (Storage.all'Address) + Page_Size - 1)
        / Page_Size * Page_Size);

   Limit : System.Address := Base;
   Bound : System.Address := Base;
   Grows : Natural := 0;

   Failures : Natural := 0;

   function Grow (Wanted : System.Address) return System.Address;
   --  Move the end of the heap to the page boundary at or above Wanted,
   --  unless that is beyond Limit, and return the end.

   package Heap is new Rose.Heap_Blocks (Grow);

   procedure Check (Name : String; Passed : Boolean);
   --  Report a test.

   procedure Fill
     (Ptr  : System.Address;
      Size : Storage_Count;
      Tag  : Storage_Element);
   function Holds
     (Ptr  : System.Address;
      Size : Storage_Count;
      Tag  : Storage_Element)
      return Boolean;
   --  Write Tag in each byte of a block, or check that each byte is Tag.

   procedure Restart (Bytes : Storage_Count);
   --  Start the heap again, with room for Bytes.

   procedure Test_Alignment;
   procedure Test_Exhaustion;
   procedure Test_Many_Small;
   procedure Test_Merge;
   procedure Test_Random;
   procedure Test_Reallocate;
   procedure Test_Small_Reuse;
   procedure Test_Split;
   procedure Test_Top;
   procedure Test_Zero_And_Huge;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Passed : Boolean) is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   ----------
   -- Fill --
   ----------

   procedure Fill
     (Ptr  : System.Address;
      Size : Storage_Count;
      Tag  : Storage_Element)
   is
      Data : Storage_Array (1 .. Size)
        with Import, Address => Ptr;
   begin
      Data := [others => Tag];
   end Fill;

   ----------
   -- Grow --
   ----------

   function Grow (Wanted : System.Address) return System.Address is
   begin
      Grows := Grows + 1;
      if Wanted <= Limit then
         Bound :=
           To_Address
             ((To_Integer (Wanted) + Page_Size - 1) / Page_Size * Page_Size);
      end if;
      return Bound;
   end Grow;

   -----------
   -- Holds --
   -----------

   function Holds
     (Ptr  : System.Address;
      Size : Storage_Count;
      Tag  : Storage_Element)
      return Boolean
   is
      Data : constant Storage_Array (1 .. Size)
        with Import, Address => Ptr;
   begin
      return (for all Item of Data => Item = Tag);
   end Holds;

   -------------
   -- Restart --
   -------------

   procedure Restart (Bytes : Storage_Count) is
   begin
      Limit := Base + Bytes;
      Bound := Base;
      Grows := 0;
      Heap.Start (Base);
   end Restart;

   --------------------
   -- Test_Alignment --
   --------------------

   procedure Test_Alignment is
      Sizes  : constant array (1 .. 9) of Storage_Count :=
        [1, 7, 16, 100, 512, 513, 1_000, 4_096, 100_000];
      Blocks : array (Sizes'Range) of System.Address;
      Good   : Boolean := True;
   begin
      Restart (Heap_Bytes);
      for I in Sizes'Range loop
         Blocks (I) := Heap.Allocate (Sizes (I));
         if Blocks (I) = System.Null_Address
           or else To_Integer (Blocks (I)) mod Standard'Maximum_Alignment
                     /= 0
         then
            Good := False;
         else
            Fill (Blocks (I), Sizes (I), Storage_Element (I));
         end if;
      end loop;
      Check ("blocks are aligned", Good);

      for I in Sizes'Range loop
         if Blocks (I) /= System.Null_Address
           and then not Holds (Blocks (I), Sizes (I), Storage_Element (I))
         then
            Good := False;
         end if;
      end loop;
      Check ("blocks keep their data", Good);

      for Block of Blocks loop
         Heap.Deallocate (Block);
      end loop;
      Check ("consistent after freeing every block", Heap.Is_Consistent);
   end Test_Alignment;

   ---------------------
   -- Test_Exhaustion --
   ---------------------

   procedure Test_Exhaustion is
      Blocks : array (1 .. 64) of System.Address :=
        [others => System.Null_Address];
      Count  : Natural := 0;
   begin
      Restart (2 ** 20);
      for Block of Blocks loop
         Block := Heap.Allocate (64 * 1024);
         exit when Block = System.Null_Address;
         Count := Count + 1;
      end loop;
      Check ("a full heap refuses a block",
             Count > 0 and then Count < Blocks'Length);
      Check ("a full heap stays within its limit", Bound <= Limit);
      Check ("consistent when full", Heap.Is_Consistent);

      for Block of Blocks loop
         Heap.Deallocate (Block);
      end loop;
      Check ("consistent after emptying", Heap.Is_Consistent);
      Check ("an emptied heap gives a big block again",
             Heap.Allocate (512 * 1024) /= System.Null_Address);
   end Test_Exhaustion;

   ---------------------
   -- Test_Many_Small --
   ---------------------

   procedure Test_Many_Small is
      use type Ada.Calendar.Time;
      Count   : constant := 200_000;
      Started : constant Ada.Calendar.Time := Ada.Calendar.Clock;
      Good    : Boolean := True;
   begin
      Restart (Heap_Bytes);
      for I in 1 .. Count loop
         if Heap.Allocate (32) = System.Null_Address then
            Good := False;
         end if;
      end loop;
      Check ("200,000 small blocks are allocated", Good);
      Ada.Text_IO.Put_Line
        ("     in"
         & Duration'Image (Ada.Calendar.Clock - Started)
         & " seconds");
      Check ("consistent with 200,000 small blocks", Heap.Is_Consistent);
   end Test_Many_Small;

   ----------------
   -- Test_Merge --
   ----------------

   procedure Test_Merge is
      A, B, C, Guard, D : System.Address;
   begin
      Restart (Heap_Bytes);
      A := Heap.Allocate (10_000);
      B := Heap.Allocate (10_000);
      C := Heap.Allocate (10_000);
      Guard := Heap.Allocate (10);
      Check ("blocks are allocated",
             A /= System.Null_Address and then B /= System.Null_Address
             and then C /= System.Null_Address
             and then Guard /= System.Null_Address);

      Heap.Deallocate (A);
      Heap.Deallocate (C);
      Check ("two free blocks apart stay apart",
             Heap.Free_Large_Blocks = 2 and then Heap.Is_Consistent);

      Heap.Deallocate (B);
      Check ("a block between two free blocks merges with both",
             Heap.Free_Large_Blocks = 1 and then Heap.Is_Consistent);

      D := Heap.Allocate (30_000);
      Check ("the merged block is used whole", D = A);
      Check ("consistent after merging", Heap.Is_Consistent);
   end Test_Merge;

   -----------------
   -- Test_Random --
   -----------------

   procedure Test_Random is
      package Random_Naturals is new Ada.Numerics.Discrete_Random (Natural);

      type Slot is record
         Ptr  : System.Address := System.Null_Address;
         Size : Storage_Count := 0;
         Tag  : Storage_Element := 0;
      end record;

      Operations : constant := 200_000;
      Slots      : array (1 .. 4_000) of Slot;
      Generator  : Random_Naturals.Generator;
      Good_Data  : Boolean := True;
      Good_Heap  : Boolean := True;
      Refused    : Boolean := False;

      function Random (Bound : Positive) return Natural;
      function Random_Size return Storage_Count;

      function Random (Bound : Positive) return Natural is
      begin
         return Random_Naturals.Random (Generator) mod Bound;
      end Random;

      function Random_Size return Storage_Count is
         Kind : constant Natural := Random (100);
      begin
         if Kind < 70 then
            return Storage_Count (1 + Random (512));
         elsif Kind < 95 then
            return Storage_Count (513 + Random (16_384));
         else
            return Storage_Count (16_385 + Random (262_144));
         end if;
      end Random_Size;

   begin
      Restart (Heap_Bytes);
      Random_Naturals.Reset (Generator, 1561);

      for Operation in 1 .. Operations loop
         declare
            S   : Slot renames Slots (1 + Random (Slots'Length));
            Tag : constant Storage_Element :=
              Storage_Element (1 + Operation mod 251);
         begin
            if S.Ptr = System.Null_Address then
               S.Size := Random_Size;
               S.Ptr := Heap.Allocate (S.Size);
               if S.Ptr = System.Null_Address then
                  Refused := True;
               else
                  S.Tag := Tag;
                  Fill (S.Ptr, S.Size, Tag);
               end if;

            elsif Random (3) = 0 then
               declare
                  Size : constant Storage_Count := Random_Size;
                  Ptr  : constant System.Address :=
                    Heap.Reallocate (S.Ptr, Size);
               begin
                  if Ptr = System.Null_Address then
                     Refused := True;
                  else
                     if not Holds
                       (Ptr, Storage_Count'Min (Size, S.Size), S.Tag)
                     then
                        Good_Data := False;
                     end if;
                     S := (Ptr, Size, Tag);
                     Fill (Ptr, Size, Tag);
                  end if;
               end;

            else
               if not Holds (S.Ptr, S.Size, S.Tag) then
                  Good_Data := False;
               end if;
               Heap.Deallocate (S.Ptr);
               S := (others => <>);
            end if;
         end;

         if Operation mod 997 = 0 and then not Heap.Is_Consistent then
            Good_Heap := False;
         end if;
      end loop;

      Ada.Text_IO.Put_Line
        ("     the heap grew to"
         & Storage_Offset'Image ((Bound - Base) / 2 ** 20) & " MiB");
      Check ("random use: no block refused", not Refused);
      Check ("random use: blocks keep their data", Good_Data);
      Check ("random use: consistent throughout", Good_Heap);

      for S of Slots loop
         Heap.Deallocate (S.Ptr);
      end loop;
      Check ("random use: consistent after freeing every block",
             Heap.Is_Consistent);
   end Test_Random;

   ---------------------
   -- Test_Reallocate --
   ---------------------

   procedure Test_Reallocate is
      P, Q, R, S : System.Address;
   begin
      Restart (Heap_Bytes);
      P := Heap.Allocate (100);
      Fill (P, 100, 42);
      Q := Heap.Reallocate (P, 50);
      Check ("a smaller size keeps the block", Q = P);
      R := Heap.Reallocate (P, 5_000);
      Check ("a bigger size moves the block, with its data",
             R /= P and then R /= System.Null_Address
             and then Holds (R, 100, 42));
      S := Heap.Reallocate (System.Null_Address, 10);
      Check ("reallocating null allocates", S /= System.Null_Address);
      Check ("consistent after reallocating", Heap.Is_Consistent);

      Restart (16 * 1024);
      P := Heap.Allocate (1_000);
      Fill (P, 1_000, 7);
      Q := Heap.Reallocate (P, 1_000_000);
      Check ("a refused reallocation keeps the block",
             Q = System.Null_Address and then Holds (P, 1_000, 7)
             and then Heap.Is_Consistent);
   end Test_Reallocate;

   ----------------------
   -- Test_Small_Reuse --
   ----------------------

   procedure Test_Small_Reuse is
      Blocks : array (1 .. 1_000) of System.Address;
      Grown  : Natural;
      Top    : System.Address;
      Same   : Boolean := True;
   begin
      Restart (Heap_Bytes);
      for Block of Blocks loop
         Block := Heap.Allocate (24);
      end loop;
      Grown := Grows;
      Top := Bound;

      for Block of Blocks loop
         Heap.Deallocate (Block);
      end loop;
      for Block of Blocks loop
         if Heap.Allocate (20) = System.Null_Address then
            Same := False;
         end if;
      end loop;

      Check ("freed small blocks are used again",
             Same and then Grows = Grown and then Bound = Top);
      Check ("consistent after using small blocks again",
             Heap.Is_Consistent);
   end Test_Small_Reuse;

   ----------------
   -- Test_Split --
   ----------------

   procedure Test_Split is
      A, Guard, S, T : System.Address;
   begin
      Restart (Heap_Bytes);
      A := Heap.Allocate (50_000);
      Guard := Heap.Allocate (10);
      Heap.Deallocate (A);
      S := Heap.Allocate (10_000);
      Check ("a free block is split", S = A and then Guard /= S);
      Check ("the rest of a split block is free",
             Heap.Free_Large_Blocks = 1 and then Heap.Is_Consistent);
      T := Heap.Allocate (30_000);
      Check ("the rest of a split block is used",
             T > A and then T < A + 50_000);
      Check ("consistent after splitting", Heap.Is_Consistent);
   end Test_Split;

   --------------
   -- Test_Top --
   --------------

   procedure Test_Top is
      A, B, X, Y : System.Address;
   begin
      Restart (Heap_Bytes);
      X := Heap.Allocate (100_000);
      Heap.Deallocate (X);
      Check ("a freed block at the top goes back to the top",
             Heap.Free_Large_Blocks = 0 and then Heap.Is_Consistent);
      Y := Heap.Allocate (100_000);
      Check ("the top is used again", Y = X);

      Restart (Heap_Bytes);
      A := Heap.Allocate (10_000);
      B := Heap.Allocate (10_000);
      Heap.Deallocate (A);
      Heap.Deallocate (B);
      Check ("free blocks below the top go back with it",
             Heap.Free_Large_Blocks = 0 and then Heap.Is_Consistent
             and then Heap.Allocate (5_000) = A);
   end Test_Top;

   ------------------------
   -- Test_Zero_And_Huge --
   ------------------------

   procedure Test_Zero_And_Huge is
   begin
      Restart (Heap_Bytes);
      Check ("no block of 0 bytes", Heap.Allocate (0) = System.Null_Address);
      Check ("no block of the most bytes",
             Heap.Allocate (Storage_Count'Last) = System.Null_Address);
      Check ("no block of nearly the most bytes",
             Heap.Allocate (Storage_Count'Last - 64) = System.Null_Address);
      Check ("no block bigger than the heap can grow",
             Heap.Allocate (Heap_Bytes + 1) = System.Null_Address);
      Check ("consistent after refusing", Heap.Is_Consistent);
   end Test_Zero_And_Huge;

begin
   Test_Zero_And_Huge;
   Test_Alignment;
   Test_Small_Reuse;
   Test_Merge;
   Test_Top;
   Test_Split;
   Test_Reallocate;
   Test_Exhaustion;
   Test_Random;
   Test_Many_Small;

   if Failures > 0 then
      Ada.Text_IO.Put_Line (Natural'Image (Failures) & " tests failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Ada.Text_IO.Put_Line ("All tests passed");
   end if;
end Test_Heap_Blocks;
