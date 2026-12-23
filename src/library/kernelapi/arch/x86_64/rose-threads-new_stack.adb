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
   --  The stack's top, aligned as the x86_64 System V ABI asks.

   procedure Put (Offset : Integer_Address; Value : Rose.Words.Word_64);
   --  Write Value at Top - Offset.

   ---------
   -- Put --
   ---------

   procedure Put (Offset : Integer_Address; Value : Rose.Words.Word_64) is
      Item : Rose.Words.Word_64
        with Import, Address => To_Address (Top - Offset);
   begin
      Item := Value;
   end Put;

begin
   --  What rose_thread_switch pops, from the stack pointer up: the x87
   --  control word and MXCSR, as they are when a program starts, in one
   --  word; r15, r14, r13, r12, rbx and rbp; the address it returns to,
   --  Start; and a return address for Start, which never returns, where
   --  the ABI has it at a function's entry, 8 bytes below a 16-byte
   --  boundary.

   Put (72, 16#1F80_0000_037F#);
   Put (64, 0);
   Put (56, 0);
   Put (48, 0);
   Put (40, 0);
   Put (32, 0);
   Put (24, 0);
   Put (16, Rose.Words.Word_64 (To_Integer (Start)));
   Put (8, 0);
   return To_Address (Top - 72);
end New_Stack;
