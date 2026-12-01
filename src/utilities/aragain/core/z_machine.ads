package Z_Machine is

   pragma Pure;

   --  The core of aragain, the Z-code interpreter (#1039, #1287). It runs
   --  version 3 stories, as the Z-Machine Standards Document 1.1
   --  describes them ("the standard" in these packages). The core needs
   --  nothing from Rose, so that it is tested on the host ("make
   --  test-aragain"), and it uses no unit that the userland run-time
   --  system lacks. It reaches the screen and the keyboard only through
   --  Z_Machine.IO.

   type Byte is mod 2 ** 8;
   type Word is mod 2 ** 16;

   type Address is range 0 .. 2 ** 19 - 1;
   --  A byte address in the story. A version 3 story is at most 128 KiB,
   --  and a version 8 one 512 KiB.

   type Byte_Array is array (Address range <>) of Byte;

   subtype ZSCII is Natural range 0 .. 1023;
   --  A character as the story prints or reads it (standard, section 3.8).
   --  13 is a new line.

   Machine_Error : exception;
   --  The story did something the standard doesn't allow, such as an
   --  opcode that version 3 doesn't have, or a write outside dynamic
   --  memory. The message says what, and where.

   function To_Integer (Value : Word) return Integer
   is (if Value < 2 ** 15 then Integer (Value)
       else Integer (Value) - 2 ** 16);
   --  Value read as a signed 16-bit number.

   function To_Word (Value : Integer) return Word
   is (Word (Value mod 2 ** 16));
   --  Value modulo 2 ** 16.

   function Hex (Value : Natural) return String;
   --  Value in hexadecimal, for messages: "$4F05".

end Z_Machine;
