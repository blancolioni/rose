package Text_Console.UTF_8 with Pure is

   --  UTF-8, the text written to the consoles and typed at them (#742).
   --  The consoles serve a stream of bytes, and text on Rose is UTF-8
   --  (ADR 0047, section 3), so each console decodes what is written to
   --  it into code points, which its cells hold, and encodes what is
   --  typed.

   type Code_Point is range 0 .. 16#10_FFFF#;
   --  A code point, as a cell holds it: 21 bits.

   Replacement : constant Code_Point := 16#FFFD#;
   --  What is drawn for bytes that aren't UTF-8.

   function Is_Character (Code : Natural) return Boolean
   is (Code <= 16#10_FFFF# and then Code not in 16#D800# .. 16#DFFF#);
   --  Code is a Unicode scalar value: a code point that isn't a surrogate,
   --  which is what UTF-8 can encode.

   function Encode (Code : Code_Point) return String
     with Pre => Is_Character (Natural (Code));
   --  The bytes of Code in UTF-8, from one to four.

   type Decoder is private;
   --  Where a decoder is in a sequence of bytes. A sequence split between
   --  two writes is joined: the decoder keeps the bytes it has had.

   subtype Output_Count is Natural range 0 .. 2;

   procedure Feed
     (Item   : in out Decoder;
      Byte   : Character;
      First  : out Code_Point;
      Second : out Code_Point;
      Count  : out Output_Count);
   --  Decode Byte. Count is the number of code points it completes, in
   --  First and then Second. A byte that ends a valid sequence gives its
   --  code point. Bytes that aren't UTF-8 give Replacement: a byte that
   --  can't start a sequence, an overlong form, a surrogate, a code point
   --  past 16#10_FFFF#, and a sequence that a byte breaks off. A byte
   --  that breaks off a sequence is then decoded itself, which can give
   --  a second code point.

   function Pending (Item : Decoder) return Boolean;
   --  Item is part of the way through a sequence.

private

   type Decoder is
      record
         Code   : Natural range 0 .. 16#1F_FFFF# := 0;
         Need   : Natural range 0 .. 3 := 0;
         Length : Natural range 0 .. 4 := 0;
      end record;
   --  The bits of the sequence so far, the continuation bytes it still
   --  needs, and its length: 0 between sequences.

   function Pending (Item : Decoder) return Boolean is (Item.Need > 0);

end Text_Console.UTF_8;
