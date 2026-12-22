separate (Rose.Threads)
function New_Stack
  (Stack      : System.Address;
   Stack_Size : System.Storage_Elements.Storage_Count;
   Start      : System.Address)
   return System.Address
is
   use System.Storage_Elements;

   Top : constant Integer_Address :=
           (To_Integer (Stack) + Integer_Address (Stack_Size))
           / 16 * 16;
   --  The stack's top, aligned as the i386 System V ABI asks.

   procedure Put (Offset : Integer_Address; Value : Rose.Words.Word_32);
   --  Write Value at Top - Offset.

   ---------
   -- Put --
   ---------

   procedure Put (Offset : Integer_Address; Value : Rose.Words.Word_32) is
      Item : Rose.Words.Word_32
        with Import, Address => To_Address (Top - Offset);
   begin
      Item := Value;
   end Put;

begin
   --  What rose_thread_switch pops, from the stack pointer up: the x87
   --  control word and MXCSR, as they are when a program starts; edi,
   --  esi, ebx and ebp; the address it returns to, Start; and a return
   --  address for Start, which never returns, where the ABI has it at a
   --  function's entry, 4 bytes below a 16-byte boundary.

   Put (48, 16#037F#);
   Put (44, 16#1F80#);
   Put (40, 0);
   Put (36, 0);
   Put (32, 0);
   Put (28, 0);
   Put (24, Rose.Words.Word_32 (To_Integer (Start)));
   Put (20, 0);
   return To_Address (Top - 48);
end New_Stack;
