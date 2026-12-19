package Rose.UTF_8 with Pure is

   --  UTF-8, the bytes of text on Rose (ADR 0047, section 3), and of a
   --  stream of Code_Point (ADR 0013, section 3; #1724). The consoles
   --  decode what is written to them into code points, which their cells
   --  hold, and encode what is typed (#742). Rose.Lists.Code_Points packs
   --  a stream of Code_Point with it, and refuses bytes that aren't
   --  UTF-8.
   --
   --  It needs nothing but integers, so that any program can use it.
   --  Rose.Code_Points has the same values as Wide_Wide_Character.

   type Code_Point is range 0 .. 16#10_FFFF#;
   --  A code point, as a console's cell holds it: 21 bits. It includes
   --  the surrogates, which Is_Character excludes.

   Replacement : constant Code_Point := 16#FFFD#;
   --  What the consoles draw for bytes that aren't UTF-8.

   function Is_Character (Code : Natural) return Boolean
   is (Code <= 16#10_FFFF# and then Code not in 16#D800# .. 16#DFFF#);
   --  Code is a Unicode scalar value: a code point that isn't a surrogate,
   --  which is what UTF-8 can encode.

   subtype Encoded_Length is Positive range 1 .. 4;

   function Length (Code : Code_Point) return Encoded_Length
   is (if Code < 16#80# then 1
       elsif Code < 16#800# then 2
       elsif Code < 16#1_0000# then 3
       else 4);
   --  The number of bytes of Code in UTF-8.

   function Encode (Code : Code_Point) return String
     with Pre  => Is_Character (Natural (Code)),
          Post => Encode'Result'Length = Length (Code);
   --  The bytes of Code in UTF-8, from one to four.

   type Decoder is private;
   --  Where a decoder is in a sequence of bytes. A sequence split between
   --  two writes is joined: the decoder keeps the bytes it has had.

   type Decode_Result is (Incomplete, Decoded, Not_UTF_8);
   --  A byte continues a sequence, ends one, or isn't UTF-8.

   procedure Decode
     (Item   : in out Decoder;
      Byte   : Character;
      Code   : out Code_Point;
      Result : out Decode_Result);
   --  Decode Byte, refusing anything that isn't UTF-8. Decoded if it ends
   --  a valid sequence, whose code point is Code. Not_UTF_8 for a byte
   --  that can't start a sequence, one that breaks off a sequence, and
   --  the end of an overlong form, of a surrogate or of a code point past
   --  16#10_FFFF#; Item is then between sequences again, and Code is
   --  Replacement. Incomplete otherwise, and Code is Replacement.

   subtype Output_Count is Natural range 0 .. 2;

   procedure Feed
     (Item   : in out Decoder;
      Byte   : Character;
      First  : out Code_Point;
      Second : out Code_Point;
      Count  : out Output_Count);
   --  Decode Byte, as a console does, drawing what isn't UTF-8. Count is
   --  the number of code points it completes, in First and then Second.
   --  A byte that ends a valid sequence gives its code point. Bytes that
   --  aren't UTF-8 give Replacement: a byte that can't start a sequence,
   --  an overlong form, a surrogate, a code point past 16#10_FFFF#, and a
   --  sequence that a byte breaks off. A byte that breaks off a sequence
   --  is then decoded itself, which can give a second code point.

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

end Rose.UTF_8;
