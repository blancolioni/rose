with Ada.Command_Line;
with Ada.Text_IO;

with Text_Console.CP437;
with Rose.UTF_8;

procedure Test_Text_Console is

   --  The tests of Rose.UTF_8 and Text_Console.CP437 (#742), run
   --  on the host. Each check is reported, and the exit status is 1 if
   --  any failed.

   use Text_Console;
   use type Rose.UTF_8.Code_Point;
   use type CP437.Byte;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   type Code_Array is array (Positive range <>) of Rose.UTF_8.Code_Point;

   R : constant Rose.UTF_8.Code_Point := Rose.UTF_8.Replacement;

   procedure Check (Name : String; Ok : Boolean);

   function Decode (Text : String) return Code_Array;
   --  The code points of Text, fed byte by byte to one decoder.

   function Bytes (Values : Code_Array) return String;
   --  Values as bytes, for writing bytes that aren't UTF-8.

   -----------
   -- Bytes --
   -----------

   function Bytes (Values : Code_Array) return String is
      Result : String (1 .. Values'Length);
   begin
      for I in Values'Range loop
         Result (I - Values'First + 1) := Character'Val (Values (I));
      end loop;
      return Result;
   end Bytes;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   ------------
   -- Decode --
   ------------

   function Decode (Text : String) return Code_Array is
      Decoder : Rose.UTF_8.Decoder;
      Result  : Code_Array (1 .. 2 * Text'Length);
      Last    : Natural := 0;
   begin
      for Ch of Text loop
         declare
            First, Second : Rose.UTF_8.Code_Point;
            Count         : Rose.UTF_8.Output_Count;
         begin
            Rose.UTF_8.Feed (Decoder, Ch, First, Second, Count);
            if Count >= 1 then
               Last := Last + 1;
               Result (Last) := First;
            end if;
            if Count = 2 then
               Last := Last + 1;
               Result (Last) := Second;
            end if;
         end;
      end loop;
      return Result (1 .. Last);
   end Decode;

   Edges : constant Code_Array :=
     (16#00#, 16#7F#, 16#80#, 16#7FF#, 16#800#, 16#FFFF#, 16#1_0000#,
      16#10_FFFF#, 16#E9#, 16#20AC#, 16#142#, 16#3A9#, 16#D7FF#,
      16#E000#);

begin
   --  Encoding and decoding each edge of the lengths of UTF-8.

   for Code of Edges loop
      declare
         Text : constant String := Rose.UTF_8.Encode (Code);
      begin
         Check ("U+" & Rose.UTF_8.Code_Point'Image (Code) & " round trips in"
                & Natural'Image (Text'Length) & " bytes",
                Decode (Text) = (1 => Code)
                and then Text'Length =
                  (if Code < 16#80# then 1
                   elsif Code < 16#800# then 2
                   elsif Code < 16#1_0000# then 3
                   else 4));
      end;
   end loop;

   Check ("e acute is C3 A9",
          Rose.UTF_8.Encode (16#E9#) = Bytes ((16#C3#, 16#A9#)));
   Check ("the euro sign is E2 82 AC",
          Rose.UTF_8.Encode (16#20AC#) = Bytes ((16#E2#, 16#82#, 16#AC#)));

   --  A sequence split between two writes: one decoder, fed byte by
   --  byte, gives nothing until the last byte.

   declare
      Decoder : Rose.UTF_8.Decoder;
      First, Second : Rose.UTF_8.Code_Point;
      Count : Rose.UTF_8.Output_Count;
      Text : constant String := Rose.UTF_8.Encode (16#20AC#);
   begin
      Rose.UTF_8.Feed (Decoder, Text (1), First, Second, Count);
      Check ("the first byte of three gives nothing",
             Count = 0 and then Rose.UTF_8.Pending (Decoder));
      Rose.UTF_8.Feed (Decoder, Text (2), First, Second, Count);
      Check ("the second gives nothing", Count = 0);
      Rose.UTF_8.Feed (Decoder, Text (3), First, Second, Count);
      Check ("the last gives the euro sign",
             Count = 1 and then First = 16#20AC#
             and then not Rose.UTF_8.Pending (Decoder));
   end;

   Check ("text with characters of each length",
          Decode ("a" & Rose.UTF_8.Encode (16#E9#)
                  & Rose.UTF_8.Encode (16#20AC#)
                  & Rose.UTF_8.Encode (16#1_F600#) & "z")
          = (16#61#, 16#E9#, 16#20AC#, 16#1_F600#, 16#7A#));

   --  Bytes that aren't UTF-8.

   Check ("a lone continuation byte is the replacement",
          Decode (Bytes ((16#41#, 16#80#, 16#42#))) = (16#41#, R, 16#42#));
   Check ("C0 and C1 start only overlong forms",
          Decode (Bytes ((16#C0#, 16#AF#, 16#C1#, 16#BF#)))
          = (R, R, R, R));
   Check ("an overlong form of three bytes is the replacement",
          Decode (Bytes ((16#E0#, 16#80#, 16#AF#))) = (1 => R));
   Check ("an overlong form of four bytes is the replacement",
          Decode (Bytes ((16#F0#, 16#80#, 16#80#, 16#AF#))) = (1 => R));
   Check ("a surrogate is the replacement",
          Decode (Bytes ((16#ED#, 16#A0#, 16#80#))) = (1 => R));
   Check ("a code point past 10FFFF is the replacement",
          Decode (Bytes ((16#F4#, 16#90#, 16#80#, 16#80#))) = (1 => R));
   Check ("bytes F5 to FF are the replacement",
          Decode (Bytes ((16#F5#, 16#FE#, 16#FF#))) = (R, R, R));
   Check ("a byte that breaks off a sequence is decoded itself",
          Decode (Bytes ((16#C3#, 16#41#))) = (R, 16#41#));
   Check ("a lead byte that breaks off a sequence starts the next",
          Decode (Bytes ((16#E2#, 16#82#, 16#C3#, 16#A9#)))
          = (R, 16#E9#));
   Check ("a line feed breaks off a sequence and is kept",
          Decode (Bytes ((16#F0#, 16#9F#, 16#0A#))) = (R, 16#0A#));

   Check ("Is_Character: a surrogate isn't one",
          not Rose.UTF_8.Is_Character (16#D800#)
          and then not Rose.UTF_8.Is_Character (16#DFFF#)
          and then not Rose.UTF_8.Is_Character (16#11_0000#)
          and then Rose.UTF_8.Is_Character (16#10_FFFF#)
          and then Rose.UTF_8.Is_Character (16#FFFD#));

   --  Code page 437.

   Check ("ASCII is its own byte",
          CP437.To_Byte (16#41#) = 16#41#
          and then CP437.To_Byte (16#7E#) = 16#7E#);
   Check ("e acute is 82", CP437.To_Byte (16#E9#) = 16#82#);
   Check ("omega is EA", CP437.To_Byte (16#3A9#) = 16#EA#);
   Check ("the light horizontal line is C4",
          CP437.To_Byte (16#2500#) = 16#C4#);
   Check ("the euro sign has no glyph",
          CP437.To_Byte (16#20AC#) = CP437.Replacement);
   Check ("l with a stroke has no glyph",
          CP437.To_Byte (16#142#) = CP437.Replacement);
   Check ("the replacement character has no glyph",
          CP437.To_Byte (R) = CP437.Replacement);
   Check ("the black square is the replacement glyph",
          CP437.To_Byte (16#25A0#) = 16#FE#);
   Check ("every byte reads back as its code point",
          (for all B in CP437.Byte'Range =>
             CP437.To_Byte (CP437.To_Code_Point (B)) = B));

   Ada.Text_IO.Put_Line
     ("text console tests:" & Natural'Image (Checks) & " checks,"
      & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Text_Console;
