with Ada.Command_Line;
with Ada.Text_IO;

with Rose.Keyboard_Layouts;      use Rose.Keyboard_Layouts;
with Rose.Keys;                  use Rose.Keys;
with Rose.Words;                 use Rose.Words;

with Scan_Codes;

procedure Test_Scan_Codes is

   --  The tests of the PS/2 keyboard's scan codes and the keyboard
   --  layout (#1777), run on the host: bytes from the controller go
   --  through Scan_Codes and Rose.Keyboard_Layouts, as in ps2, and the
   --  keys they give are checked. Each check is reported, and the exit
   --  status is 1 if any failed.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   type Byte_Array is array (Positive range <>) of Word_8;

   procedure Check (Name : String; Ok : Boolean);

   procedure Type_Bytes
     (Name     : String;
      Input    : Byte_Array;
      Expected : Key_Press_Array);
   --  Put Input through a new decoder and keyboard state, and check
   --  that it gives Expected.

   procedure Type_Row
     (Name  : String;
      First : Word_8;
      Text  : String);
   --  The keys from scan code First up give the characters of Text.

   function C (Ch : Character) return Key_Code
   is (Character'Pos (Ch));

   function P
     (Key       : Key_Code;
      Modifiers : Modifier_Set := No_Modifiers)
      return Key_Press
   is ((Key, Modifiers));

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   ----------------
   -- Type_Bytes --
   ----------------

   procedure Type_Bytes
     (Name     : String;
      Input    : Byte_Array;
      Expected : Key_Press_Array)
   is
      Decoder : Scan_Codes.Decoder;
      State   : Keyboard_State;
      Got     : Key_Press_Array (1 .. 16);
      Count   : Natural := 0;
   begin
      for Value of Input loop
         declare
            Complete : Boolean;
            Position : Key_Position;
            Pressed  : Boolean;
            Result   : Key_Press_Array (1 .. 4);
            Last     : Natural;
         begin
            Scan_Codes.Put (Decoder, Value, Complete, Position, Pressed);
            if Complete then
               Handle_Key (State, Position, Pressed, Result, Last);
               for Press of Result (1 .. Last) loop
                  Count := Count + 1;
                  Got (Count) := Press;
               end loop;
            end if;
         end;
      end loop;

      Check (Name, Got (1 .. Count) = Expected);
   end Type_Bytes;

   --------------
   -- Type_Row --
   --------------

   procedure Type_Row
     (Name  : String;
      First : Word_8;
      Text  : String)
   is
      Input    : Byte_Array (Text'Range);
      Expected : Key_Press_Array (Text'Range);
   begin
      for I in Text'Range loop
         Input (I) := First + Word_8 (I - Text'First);
         Expected (I) := P (C (Text (I)));
      end loop;
      Type_Bytes (Name, Input, Expected);
   end Type_Row;

begin
   Type_Row ("digits", 16#02#, "1234567890-=");
   Type_Row ("top row", 16#10#, "qwertyuiop[]");
   Type_Row ("home row", 16#1E#, "asdfghjkl;'`");
   Type_Row ("bottom row", 16#2C#, "zxcvbnm,./");

   Type_Bytes ("a key and its release",
               (16#1E#, 16#9E#), (1 => P (C ('a'))));

   Type_Bytes ("shift",
               (16#2A#, 16#1E#, 16#03#, 16#AA#, 16#1E#),
               (P (C ('A'), Shift), P (C ('@'), Shift), P (C ('a'))));

   Type_Bytes ("right shift",
               (16#36#, 16#27#, 16#B6#),
               (1 => P (C (':'), Shift)));

   Type_Bytes ("control and a letter",
               (16#1D#, 16#20#, 16#9D#),
               (1 => P (4, Control)));

   Type_Bytes ("right control",
               (16#E0#, 16#1D#, 16#2E#, 16#E0#, 16#9D#, 16#2E#),
               (P (3, Control), P (C ('c'))));

   Type_Bytes ("left alt",
               (16#38#, 16#1E#, 16#B8#),
               (1 => P (C ('a'), Alt)));

   Type_Bytes ("right alt is alt on the US layout",
               (16#E0#, 16#38#, 16#1E#, 16#E0#, 16#B8#),
               (1 => P (C ('a'), Alt)));

   Type_Bytes ("enter, keypad enter and keypad slash",
               (16#1C#, 16#E0#, 16#1C#, 16#E0#, 16#35#),
               (P (10), P (10), P (C ('/'))));

   Type_Bytes ("escape, backspace, tab, space",
               (16#01#, 16#0E#, 16#0F#, 16#39#),
               (P (27), P (8), P (9), P (C (' '))));

   Type_Bytes ("arrows",
               (16#E0#, 16#48#, 16#E0#, 16#50#, 16#E0#, 16#4B#,
                16#E0#, 16#4D#, 16#E0#, 16#C8#),
               (P (Up), P (Down), P (Left), P (Right)));

   Type_Bytes ("home, end, page up, page down, insert, delete",
               (16#E0#, 16#47#, 16#E0#, 16#4F#, 16#E0#, 16#49#,
                16#E0#, 16#51#, 16#E0#, 16#52#, 16#E0#, 16#53#),
               (P (Home), P (End_Key), P (Page_Up), P (Page_Down),
                P (Insert), P (Delete)));

   Type_Bytes ("function keys",
               (16#3B#, 16#44#, 16#57#, 16#58#),
               (P (Function_Key (1)), P (Function_Key (10)),
                P (Function_Key (11)), P (Function_Key (12))));

   Type_Bytes ("shift with a named key",
               (16#2A#, 16#E0#, 16#48#),
               (1 => P (Up, Shift)));

   Type_Bytes ("a fake shift after E0 is no key",
               (16#E0#, 16#2A#, 16#1E#, 16#E0#, 16#AA#),
               (1 => P (C ('a'))));

   Type_Bytes ("an unknown code gives nothing",
               (16#3A#, 16#59#, 16#1E#),
               (1 => P (C ('a'))));

   --  Each keyboard has its own state (ADR 0070 section 7).

   declare
      One, Two : Keyboard_State;
      Result   : Key_Press_Array (1 .. 4);
      Last     : Natural;
   begin
      Handle_Key (One, 16#E1#, True, Result, Last);
      Handle_Key (Two, 16#04#, True, Result, Last);
      Check ("modifiers are per keyboard",
             Last = 1 and then Result (1) = P (C ('a')));
      Handle_Key (One, 16#04#, True, Result, Last);
      Check ("shift held on its own keyboard",
             Last = 1 and then Result (1) = P (C ('A'), Shift));
   end;

   declare
      State  : Keyboard_State;
      Result : Key_Press_Array (1 .. 4);
      Last   : Natural;
   begin
      Handle_Key (State, 0, True, Result, Last);
      Check ("usage 0 gives nothing", Last = 0);
      Handle_Key (State, 16#E3#, True, Result, Last);
      Check ("the GUI key gives nothing", Last = 0);
   end;

   Ada.Text_IO.Put_Line
     ("scan codes:" & Natural'Image (Checks) & " checks,"
      & Natural'Image (Failures) & " failed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Scan_Codes;
