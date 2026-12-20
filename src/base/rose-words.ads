package Rose.Words is

   pragma Pure (Rose.Words);

   type Word_4 is mod 2 ** 4;
   for Word_4'Size use 4;

   type Word_8 is mod 2 ** 8;
   for Word_8'Size use 8;

   type Word_16 is mod 2**16;
   for Word_16'Size use 16;

   type Word_32 is mod 2**32;
   for Word_32'Size use 32;

   type Word_64 is mod 2**64;
   for Word_64'Size use 64;

   type Word is mod 2 ** Standard'Word_Size;
   for Word'Size use Standard'Word_Size;
   --  The machine's word: as wide as an address, and the width of the
   --  data words of an invocation (ADR 0069). The compiler gives its
   --  width: 32 bits on i686 and 64 on x86_64. Host unit tests, built
   --  by the host's compiler, get the host's word. A type of its own,
   --  so that a Word never passes for a Word_32 or the other way round.

end Rose.Words;
