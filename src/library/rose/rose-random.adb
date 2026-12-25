with System.Machine_Code;

package body Rose.Random is

   use Interfaces;
   use System.Machine_Code;

   Mixed_State : Unsigned_64 := 0;
   The_Source  : Source_Reader := null;

   procedure Fall_Back (Item : out System.Storage_Elements.Storage_Array);
   --  Item from RDRAND, or the mixed timestamp counter.

   function Mixed_Word return Unsigned_64;
   --  The timestamp counter added to the state, and mixed with
   --  SplitMix64's finaliser.

   ---------------
   -- Fall_Back --
   ---------------

   procedure Fall_Back (Item : out System.Storage_Elements.Storage_Array) is
      use System.Storage_Elements;
      Use_Hardware : constant Boolean := Has_Hardware;
   begin
      for I in Item'Range loop
         declare
            Value   : Unsigned_32 := 0;
            Success : Boolean := False;
         begin
            if Use_Hardware then
               for Attempt in 1 .. 10 loop
                  Hardware_Word (Value, Success);
                  exit when Success;
               end loop;
            end if;

            if not Success then
               Value := Unsigned_32 (Mixed_Word and 16#FFFF_FFFF#);
            end if;

            Item (I) := Storage_Element (Value and 16#FF#);
         end;
      end loop;
   end Fall_Back;

   ----------
   -- Fill --
   ----------

   procedure Fill (Item : out System.Storage_Elements.Storage_Array) is
      Success : Boolean;
   begin
      Fill_Secret (Item, Success);
      if not Success then
         Fall_Back (Item);
      end if;
   end Fill;

   -----------------
   -- Fill_Secret --
   -----------------

   procedure Fill_Secret
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean)
   is
   begin
      Item := (others => 0);
      Success := False;
      if The_Source /= null and then Item'Length > 0 then
         The_Source (Item, Success);
         if not Success then
            Item := (others => 0);
         end if;
      elsif The_Source /= null then
         Success := True;
      end if;
   end Fill_Secret;

   -------------------
   -- Hardware_Word --
   -------------------

   procedure Hardware_Word
     (Value   : out Unsigned_32;
      Success : out Boolean)
   is
      Carry : Unsigned_8;
   begin
      Asm ("rdrand %0" & ASCII.LF & ASCII.HT & "setc %1",
           Outputs  => (Unsigned_32'Asm_Output ("=r", Value),
                        Unsigned_8'Asm_Output ("=q", Carry)),
           Volatile => True);
      Success := Carry /= 0;
   end Hardware_Word;

   ------------------
   -- Has_Hardware --
   ------------------

   function Has_Hardware return Boolean is
      Features : Unsigned_32;
   begin
      --  CPUID leaf 1 sets ECX bit 30 if the processor has RDRAND.

      Asm ("movl $1, %%eax" & ASCII.LF & ASCII.HT & "cpuid",
           Outputs  => Unsigned_32'Asm_Output ("=c", Features),
           Clobber  => "eax, ebx, edx",
           Volatile => True);
      return (Features and 2 ** 30) /= 0;
   end Has_Hardware;

   --------------------------
   -- Has_Seed_Instruction --
   --------------------------

   function Has_Seed_Instruction return Boolean is
      Highest  : Unsigned_32;
      Features : Unsigned_32;
   begin
      --  CPUID leaf 0 gives the highest leaf, and leaf 7 (subleaf 0) sets
      --  EBX bit 18 if the processor has RDSEED.

      Asm ("xorl %%eax, %%eax" & ASCII.LF & ASCII.HT & "cpuid",
           Outputs  => Unsigned_32'Asm_Output ("=a", Highest),
           Clobber  => "ebx, ecx, edx",
           Volatile => True);
      if Highest < 7 then
         return False;
      end if;

      Asm ("movl $7, %%eax" & ASCII.LF & ASCII.HT
           & "xorl %%ecx, %%ecx" & ASCII.LF & ASCII.HT & "cpuid",
           Outputs  => Unsigned_32'Asm_Output ("=b", Features),
           Clobber  => "eax, ecx, edx",
           Volatile => True);
      return (Features and 2 ** 18) /= 0;
   end Has_Seed_Instruction;

   -----------------
   -- Has_Service --
   -----------------

   function Has_Service return Boolean is
   begin
      return The_Source /= null;
   end Has_Service;

   ----------------
   -- Mixed_Word --
   ----------------

   function Mixed_Word return Unsigned_64 is
      Z : Unsigned_64;
   begin
      Mixed_State := Mixed_State + Timestamp + 16#9E37_79B9_7F4A_7C15#;
      Z := Mixed_State;
      Z := (Z xor Shift_Right (Z, 30)) * 16#BF58_476D_1CE4_E5B9#;
      Z := (Z xor Shift_Right (Z, 27)) * 16#94D0_49BB_1331_11EB#;
      return Z xor Shift_Right (Z, 31);
   end Mixed_Word;

   -----------------
   -- Random_Word --
   -----------------

   function Random_Word return Unsigned_32 is
      Bytes : System.Storage_Elements.Storage_Array (1 .. 4);
      Value : Unsigned_32 := 0;
   begin
      Fill (Bytes);
      for Byte of Bytes loop
         Value := Shift_Left (Value, 8) or Unsigned_32 (Byte);
      end loop;
      return Value;
   end Random_Word;

   ---------------
   -- Seed_Word --
   ---------------

   procedure Seed_Word
     (Value   : out Unsigned_32;
      Success : out Boolean)
   is
      Carry : Unsigned_8;
   begin
      Asm ("rdseed %0" & ASCII.LF & ASCII.HT & "setc %1",
           Outputs  => (Unsigned_32'Asm_Output ("=r", Value),
                        Unsigned_8'Asm_Output ("=q", Carry)),
           Volatile => True);
      Success := Carry /= 0;
   end Seed_Word;

   ----------------
   -- Set_Source --
   ----------------

   procedure Set_Source (Reader : Source_Reader) is
   begin
      The_Source := Reader;
   end Set_Source;

   ---------------
   -- Timestamp --
   ---------------

   function Timestamp return Unsigned_64 is
      Low, High : Unsigned_32;
   begin
      Asm ("rdtsc",
           Outputs  => (Unsigned_32'Asm_Output ("=a", Low),
                        Unsigned_32'Asm_Output ("=d", High)),
           Volatile => True);
      return Shift_Left (Unsigned_64 (High), 32) + Unsigned_64 (Low);
   end Timestamp;

   -------------
   -- Uniform --
   -------------

   function Uniform
     (Low, High : Unsigned_32)
      return Unsigned_32
   is
      Span      : constant Unsigned_32 := High - Low + 1;
      --  The number of values, which wraps to 0 for the whole range.
      Threshold : Unsigned_32;
      Word      : Unsigned_32;
   begin
      if Span = 0 then
         return Random_Word;
      end if;

      --  2 ** 32 mod Span words are left over when the words are split
      --  into Span equal runs: drawing again below that keeps each
      --  value as likely as any other.

      Threshold := (0 - Span) mod Span;
      loop
         Word := Random_Word;
         exit when Word >= Threshold;
      end loop;
      return Low + Word mod Span;
   end Uniform;

end Rose.Random;
