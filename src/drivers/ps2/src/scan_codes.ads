with Rose.Keyboard_Layouts;
with Rose.Words;

package Scan_Codes is

   --  The PS/2 keyboard's scan codes, in set 1, which the controller
   --  translates set 2 into (#397, #1777). Each byte is a key pressed,
   --  or released if it has bit 7 set, and an E0 byte says that the next
   --  is one of the extended keys. A key is given as its position, the
   --  HID usage that Rose.Keyboard_Layouts takes (ADR 0070 section 7).
   --  There is no I/O here, so it is tested on the host
   --  ("make test-ps2").

   type Decoder is private;
   --  A new decoder has no E0 pending.

   procedure Put
     (Item     : in out Decoder;
      Value    : Rose.Words.Word_8;
      Complete : out Boolean;
      Position : out Rose.Keyboard_Layouts.Key_Position;
      Pressed  : out Boolean);
   --  Put the next byte from the keyboard. Complete is True if it
   --  finished a key, which is at Position, and was pressed or
   --  released; it is False after an E0 byte, and for a key with no
   --  position.

private

   type Decoder is
      record
         Extended : Boolean := False;
         --  The last byte was the E0 prefix.
      end record;

end Scan_Codes;
