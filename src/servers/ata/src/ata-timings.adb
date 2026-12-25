with Interfaces;
with System.Machine_Code;

package body ATA.Timings is

   use Interfaces;
   use System.Storage_Elements;

   type Timing_Index is mod Max_Timings;

   Ring  : array (Timing_Index) of Unsigned_32 := (others => 0);
   Next  : Timing_Index := 0;
   Count : Natural := 0;
   --  The timing of the latest event is at Next - 1, and Count of them
   --  are kept, at most Max_Timings.

   function Low_Timestamp return Unsigned_32;
   --  The low 32 bits of the timestamp counter.

   -------------------
   -- Low_Timestamp --
   -------------------

   function Low_Timestamp return Unsigned_32 is
      Low, High : Unsigned_32;
   begin
      System.Machine_Code.Asm
        ("rdtsc",
         Outputs  => (Unsigned_32'Asm_Output ("=a", Low),
                      Unsigned_32'Asm_Output ("=d", High)),
         Volatile => True);
      return Unsigned_32
        ((Shift_Left (Unsigned_64 (High), 32) + Unsigned_64 (Low))
         and 16#FFFF_FFFF#);
   end Low_Timestamp;

   ----------
   -- Note --
   ----------

   procedure Note is
   begin
      Ring (Next) := Low_Timestamp;
      Next := Next + 1;
      if Count < Max_Timings then
         Count := Count + 1;
      end if;
   end Note;

   ----------
   -- Take --
   ----------

   procedure Take
     (Buffer : out Storage_Array;
      Last   : out Storage_Offset)
   is
      Fits     : constant Natural := Natural (Buffer'Length / 4);
      Taken    : constant Natural := Natural'Min (Count, Fits);
      Oldest   : Timing_Index := Next - Timing_Index (Count mod Max_Timings);
      Position : Storage_Offset := Buffer'First;
   begin
      for I in 1 .. Taken loop
         for Byte in 0 .. 3 loop
            Buffer (Position) :=
              Storage_Element
                (Shift_Right (Ring (Oldest), 8 * Byte) and 16#FF#);
            Position := Position + 1;
         end loop;
         Oldest := Oldest + 1;
      end loop;
      Last := Position - 1;
      Count := Count - Taken;
   end Take;

end ATA.Timings;
