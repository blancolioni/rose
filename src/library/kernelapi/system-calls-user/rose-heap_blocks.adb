package body Rose.Heap_Blocks is

   use System.Storage_Elements;
   use type System.Address;

   Unit : constant := Integer'Max (Standard'Maximum_Alignment, 8);
   --  A block is a whole number of units long and starts on a unit, so its
   --  data is aligned, and the low three bits of its size are free for its
   --  flags.

   Header_Size : constant Storage_Count := Unit;
   --  A block's header: one word, the block's size and flags, in a unit.

   Word_Size : constant Storage_Count :=
     System.Address'Size / System.Storage_Unit;

   Small_Data_Limit : constant := 512;
   --  The most data that a small block holds.

   Small_Block_Limit : constant Storage_Count :=
     Header_Size + Small_Data_Limit;
   --  The biggest small block, its header included. Every large block is
   --  bigger.

   Small_Classes : constant := (Unit + Small_Data_Limit) / Unit;
   --  A small block of N units is in class N.

   Min_Split : constant Storage_Count := Small_Block_Limit + Unit;
   --  A free large block is split if what is left is a large block.

   Free_Flag      : constant Integer_Address := 1;
   Small_Flag     : constant Integer_Address := 2;
   Prev_Free_Flag : constant Integer_Address := 4;
   --  Prev_Free_Flag is set in a large block's header when the block
   --  before it is a free large block. A small block's is meaningless.

   Flag_Bits : constant Integer_Address := Unit - 1;

   Max_Size : constant Storage_Count :=
     Storage_Count'Last - Header_Size - Unit;
   --  The most that can be asked for without the block's size overflowing.
   --  On i686 that is about 2 GiB, the size of the heap segment, so the
   --  limit is where the heap can grow to, which Carve finds out.

   Base_Address : System.Address := System.Null_Address;

   Top : System.Address := System.Null_Address;
   --  The end of the last block. Every block lies between Base_Address and
   --  Top, and the block before Top is never a free large block.

   Bound : System.Address := System.Null_Address;
   --  The end of the heap, where Grow last left it.

   Large_Free : Integer_Address := 0;
   --  The first free large block. A free large block has the addresses of
   --  the next and the previous ones in its data (Next_Link,
   --  Previous_Link), and its size in its last word.

   type Small_List_Array is array (1 .. Small_Classes) of Integer_Address;

   Small_Free : Small_List_Array := (others => 0);
   --  The first free small block of each class. A free small block has
   --  the address of the next one in its data.

   function Allocate_Large (Need : Storage_Count) return System.Address;
   function Allocate_Small (Need : Storage_Count) return System.Address;
   --  A block of Need bytes, its header included.

   function Carve (Need : Storage_Count) return System.Address;
   --  A block of Need bytes from the top of the heap, which grows if it
   --  must. Null_Address if it can't.

   procedure Free_Large
     (Block         : System.Address;
      Size          : Storage_Count;
      Previous_Free : Boolean);
   --  Free a large block, and merge it with the free large blocks on
   --  either side of it, and with the top of the heap.

   procedure Insert_Large (Block : System.Address);
   procedure Remove_Large (Block : System.Address);
   --  Put Block on the free list of large blocks, or take it off.

   function Word (At_Address : System.Address) return Integer_Address;
   procedure Set_Word (At_Address : System.Address; Value : Integer_Address);

   function Size_Of (Block : System.Address) return Storage_Count;
   function Flags_Of (Block : System.Address) return Integer_Address;
   function Is_Free_Large (Block : System.Address) return Boolean;

   procedure Set_Header
     (Block : System.Address;
      Size  : Storage_Count;
      Flags : Integer_Address);
   procedure Set_Footer (Block : System.Address; Size : Storage_Count);
   procedure Set_Flag (Block : System.Address; Flag : Integer_Address);
   procedure Clear_Flag (Block : System.Address; Flag : Integer_Address);

   function Next_Link (Block : System.Address) return Integer_Address;
   function Previous_Link (Block : System.Address) return Integer_Address;
   procedure Set_Next_Link (Block : System.Address; Link : Integer_Address);
   procedure Set_Previous_Link
     (Block : System.Address;
      Link  : Integer_Address);

   --------------
   -- Allocate --
   --------------

   function Allocate (Size : Storage_Count) return System.Address is
   begin
      if Size = 0 or else Size > Max_Size then
         return System.Null_Address;
      end if;

      declare
         Need : constant Storage_Count :=
           Header_Size + (Size + Unit - 1) / Unit * Unit;
      begin
         if Need <= Small_Block_Limit then
            return Allocate_Small (Need);
         else
            return Allocate_Large (Need);
         end if;
      end;
   end Allocate;

   --------------------
   -- Allocate_Large --
   --------------------

   function Allocate_Large (Need : Storage_Count) return System.Address is
      Link      : Integer_Address := Large_Free;
      Block     : System.Address;
      Best      : System.Address := System.Null_Address;
      Best_Size : Storage_Count := Storage_Count'Last;
   begin
      --  Best fit: the smallest free block that is big enough, which keeps
      --  the big free blocks whole for big requests. A block of the size
      --  needed ends the search.

      while Link /= 0 loop
         Block := To_Address (Link);

         declare
            Size : constant Storage_Count := Size_Of (Block);
         begin
            if Size >= Need and then Size < Best_Size then
               Best := Block;
               Best_Size := Size;
               exit when Size - Need < Min_Split;
            end if;
         end;

         Link := Next_Link (Block);
      end loop;

      if Best /= System.Null_Address then
         Remove_Large (Best);
         if Best_Size - Need >= Min_Split then
            Set_Header (Best + Need, Best_Size - Need, Free_Flag);
            Set_Footer (Best + Need, Best_Size - Need);
            Insert_Large (Best + Need);
            Set_Header (Best, Need, 0);
         else
            Set_Header (Best, Best_Size, 0);
            if Best + Best_Size < Top then
               Clear_Flag (Best + Best_Size, Prev_Free_Flag);
            end if;
         end if;
         return Best + Header_Size;
      end if;

      Block := Carve (Need);
      if Block = System.Null_Address then
         return System.Null_Address;
      end if;

      Set_Header (Block, Need, 0);
      return Block + Header_Size;
   end Allocate_Large;

   --------------------
   -- Allocate_Small --
   --------------------

   function Allocate_Small (Need : Storage_Count) return System.Address is
      Class : constant Positive := Positive (Need / Unit);
      Block : System.Address;
   begin
      if Small_Free (Class) /= 0 then
         Block := To_Address (Small_Free (Class));
         Small_Free (Class) := Next_Link (Block);
      else
         Block := Carve (Need);
         if Block = System.Null_Address then
            return System.Null_Address;
         end if;
      end if;

      Set_Header (Block, Need, Small_Flag);
      return Block + Header_Size;
   end Allocate_Small;

   -----------
   -- Carve --
   -----------

   function Carve (Need : Storage_Count) return System.Address is
      Block : constant System.Address := Top;
   begin
      if Integer_Address (Need) > Integer_Address'Last - To_Integer (Top) then
         return System.Null_Address;
      end if;

      if Top + Need > Bound then
         declare
            New_Bound : constant System.Address := Grow (Top + Need);
         begin
            if New_Bound > Bound then
               Bound := New_Bound;
            end if;
         end;

         if Top + Need > Bound then
            return System.Null_Address;
         end if;
      end if;

      Top := Top + Need;
      return Block;
   end Carve;

   ----------------
   -- Clear_Flag --
   ----------------

   procedure Clear_Flag (Block : System.Address; Flag : Integer_Address) is
   begin
      Set_Word (Block, Word (Block) and not Flag);
   end Clear_Flag;

   ----------------
   -- Deallocate --
   ----------------

   procedure Deallocate (Ptr : System.Address) is
   begin
      if Ptr = System.Null_Address then
         return;
      end if;

      declare
         Block : constant System.Address := Ptr - Header_Size;
         Flags : constant Integer_Address := Flags_Of (Block);
         Size  : constant Storage_Count := Size_Of (Block);
      begin
         if (Flags and Free_Flag) /= 0 then
            null;
         elsif (Flags and Small_Flag) /= 0 then
            declare
               Class : constant Positive := Positive (Size / Unit);
            begin
               Set_Header (Block, Size, Small_Flag or Free_Flag);
               Set_Next_Link (Block, Small_Free (Class));
               Small_Free (Class) := To_Integer (Block);
            end;
         else
            Free_Large (Block, Size, (Flags and Prev_Free_Flag) /= 0);
         end if;
      end;
   end Deallocate;

   --------------
   -- Flags_Of --
   --------------

   function Flags_Of (Block : System.Address) return Integer_Address is
   begin
      return Word (Block) and Flag_Bits;
   end Flags_Of;

   ----------------
   -- Free_Large --
   ----------------

   procedure Free_Large
     (Block         : System.Address;
      Size          : Storage_Count;
      Previous_Free : Boolean)
   is
      Start  : System.Address := Block;
      Length : Storage_Count := Size;
   begin
      if Block + Size < Top and then Is_Free_Large (Block + Size) then
         Length := Length + Size_Of (Block + Size);
         Remove_Large (Block + Size);
      end if;

      if Previous_Free then
         Start := Block - Storage_Count (Word (Block - Word_Size));
         Length := Length + Size_Of (Start);
         Remove_Large (Start);
      end if;

      if Start + Length = Top then
         Top := Start;
      else
         Set_Header (Start, Length, Free_Flag);
         Set_Footer (Start, Length);
         Insert_Large (Start);
         Set_Flag (Start + Length, Prev_Free_Flag);
      end if;
   end Free_Large;

   -----------------------
   -- Free_Large_Blocks --
   -----------------------

   function Free_Large_Blocks return Natural is
      Count : Natural := 0;
      Link  : Integer_Address := Large_Free;
   begin
      while Link /= 0 loop
         Count := Count + 1;
         Link := Next_Link (To_Address (Link));
      end loop;
      return Count;
   end Free_Large_Blocks;

   ------------------
   -- Insert_Large --
   ------------------

   procedure Insert_Large (Block : System.Address) is
   begin
      Set_Next_Link (Block, Large_Free);
      Set_Previous_Link (Block, 0);
      if Large_Free /= 0 then
         Set_Previous_Link (To_Address (Large_Free), To_Integer (Block));
      end if;
      Large_Free := To_Integer (Block);
   end Insert_Large;

   -------------------
   -- Is_Consistent --
   -------------------

   function Is_Consistent return Boolean is
      Small_Count      : array (1 .. Small_Classes) of Natural :=
                           (others => 0);
      Large_Count      : Natural := 0;
      Block            : System.Address := Base_Address;
      After_Free_Large : Boolean := False;
   begin
      if Top < Base_Address or else Bound < Top then
         return False;
      end if;

      --  Every block, from the base to the top.

      while Block < Top loop
         declare
            Size  : constant Storage_Count := Size_Of (Block);
            Flags : constant Integer_Address := Flags_Of (Block);
         begin
            if Size < 2 * Unit
              or else Size mod Unit /= 0
              or else Size > Top - Block
            then
               return False;
            end if;

            if (Flags and Small_Flag) /= 0 then
               if Size > Small_Block_Limit then
                  return False;
               end if;
               if (Flags and Free_Flag) /= 0 then
                  Small_Count (Positive (Size / Unit)) :=
                    Small_Count (Positive (Size / Unit)) + 1;
               end if;
               After_Free_Large := False;

            else
               if Size <= Small_Block_Limit
                 or else ((Flags and Prev_Free_Flag) /= 0)
                           /= After_Free_Large
               then
                  return False;
               end if;

               if (Flags and Free_Flag) /= 0 then
                  if After_Free_Large
                    or else Word (Block + Size - Word_Size)
                              /= Integer_Address (Size)
                  then
                     return False;
                  end if;
                  Large_Count := Large_Count + 1;
                  After_Free_Large := True;
               else
                  After_Free_Large := False;
               end if;
            end if;

            Block := Block + Size;
         end;
      end loop;

      if After_Free_Large then
         return False;
      end if;

      --  The free list of large blocks holds each free large block once.

      declare
         Link     : Integer_Address := Large_Free;
         Previous : Integer_Address := 0;
         Count    : Natural := 0;
      begin
         while Link /= 0 loop
            if Count = Large_Count then
               return False;
            end if;

            Block := To_Address (Link);
            if Block < Base_Address
              or else Block >= Top
              or else not Is_Free_Large (Block)
              or else Previous_Link (Block) /= Previous
            then
               return False;
            end if;

            Count := Count + 1;
            Previous := Link;
            Link := Next_Link (Block);
         end loop;

         if Count /= Large_Count then
            return False;
         end if;
      end;

      --  Each class's free list holds the free small blocks of the class.

      for Class in Small_Count'Range loop
         declare
            Link  : Integer_Address := Small_Free (Class);
            Count : Natural := 0;
         begin
            while Link /= 0 loop
               if Count = Small_Count (Class) then
                  return False;
               end if;

               Block := To_Address (Link);
               if Block < Base_Address
                 or else Block >= Top
                 or else (Flags_Of (Block) and (Free_Flag or Small_Flag))
                           /= (Free_Flag or Small_Flag)
                 or else Size_Of (Block) /= Storage_Count (Class) * Unit
               then
                  return False;
               end if;

               Count := Count + 1;
               Link := Next_Link (Block);
            end loop;

            if Count /= Small_Count (Class) then
               return False;
            end if;
         end;
      end loop;

      return True;
   end Is_Consistent;

   -------------------
   -- Is_Free_Large --
   -------------------

   function Is_Free_Large (Block : System.Address) return Boolean is
   begin
      return (Flags_Of (Block) and (Free_Flag or Small_Flag)) = Free_Flag;
   end Is_Free_Large;

   ---------------
   -- Next_Link --
   ---------------

   function Next_Link (Block : System.Address) return Integer_Address is
   begin
      return Word (Block + Header_Size);
   end Next_Link;

   -------------------
   -- Previous_Link --
   -------------------

   function Previous_Link (Block : System.Address) return Integer_Address is
   begin
      return Word (Block + Header_Size + Word_Size);
   end Previous_Link;

   ----------------
   -- Reallocate --
   ----------------

   function Reallocate
     (Ptr  : System.Address;
      Size : Storage_Count)
      return System.Address
   is
   begin
      if Ptr = System.Null_Address then
         return Allocate (Size);
      end if;

      declare
         Capacity : constant Storage_Count :=
           Size_Of (Ptr - Header_Size) - Header_Size;
         Result   : System.Address;
      begin
         if Size <= Capacity then
            return Ptr;
         end if;

         Result := Allocate (Size);
         if Result /= System.Null_Address then
            declare
               Source : constant Storage_Array (1 .. Capacity)
                 with Import, Address => Ptr;
               Target : Storage_Array (1 .. Capacity)
                 with Import, Address => Result;
            begin
               Target := Source;
            end;
            Deallocate (Ptr);
         end if;

         return Result;
      end;
   end Reallocate;

   ------------------
   -- Remove_Large --
   ------------------

   procedure Remove_Large (Block : System.Address) is
      Next     : constant Integer_Address := Next_Link (Block);
      Previous : constant Integer_Address := Previous_Link (Block);
   begin
      if Previous = 0 then
         Large_Free := Next;
      else
         Set_Next_Link (To_Address (Previous), Next);
      end if;

      if Next /= 0 then
         Set_Previous_Link (To_Address (Next), Previous);
      end if;
   end Remove_Large;

   --------------
   -- Set_Flag --
   --------------

   procedure Set_Flag (Block : System.Address; Flag : Integer_Address) is
   begin
      Set_Word (Block, Word (Block) or Flag);
   end Set_Flag;

   ----------------
   -- Set_Footer --
   ----------------

   procedure Set_Footer (Block : System.Address; Size : Storage_Count) is
   begin
      Set_Word (Block + Size - Word_Size, Integer_Address (Size));
   end Set_Footer;

   ----------------
   -- Set_Header --
   ----------------

   procedure Set_Header
     (Block : System.Address;
      Size  : Storage_Count;
      Flags : Integer_Address)
   is
   begin
      Set_Word (Block, Integer_Address (Size) or Flags);
   end Set_Header;

   -------------------
   -- Set_Next_Link --
   -------------------

   procedure Set_Next_Link (Block : System.Address; Link : Integer_Address)
   is
   begin
      Set_Word (Block + Header_Size, Link);
   end Set_Next_Link;

   -----------------------
   -- Set_Previous_Link --
   -----------------------

   procedure Set_Previous_Link
     (Block : System.Address;
      Link  : Integer_Address)
   is
   begin
      Set_Word (Block + Header_Size + Word_Size, Link);
   end Set_Previous_Link;

   --------------
   -- Set_Word --
   --------------

   procedure Set_Word (At_Address : System.Address; Value : Integer_Address)
   is
      Item : Integer_Address
        with Import, Address => At_Address;
   begin
      Item := Value;
   end Set_Word;

   -------------
   -- Size_Of --
   -------------

   function Size_Of (Block : System.Address) return Storage_Count is
   begin
      return Storage_Count (Word (Block) and not Flag_Bits);
   end Size_Of;

   -----------
   -- Start --
   -----------

   procedure Start (Base : System.Address) is
   begin
      Base_Address := Base;
      Top := Base;
      Bound := Base;
      Large_Free := 0;
      Small_Free := (others => 0);
   end Start;

   ----------
   -- Word --
   ----------

   function Word (At_Address : System.Address) return Integer_Address is
      Item : constant Integer_Address
        with Import, Address => At_Address;
   begin
      return Item;
   end Word;

end Rose.Heap_Blocks;
