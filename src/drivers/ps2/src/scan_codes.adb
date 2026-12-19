package body Scan_Codes is

   use type Rose.Words.Word_8;

   subtype Key_Position is Rose.Keyboard_Layouts.Key_Position;

   No_Position : constant Key_Position := 0;
   --  Usage 0 is no key.

   type Code is range 0 .. 16#7F#;
   --  A scan code without its release bit.

   type Position_Table is array (Code) of Key_Position;

   --  The keys of scan code set 1, by their HID usages.

   Positions : constant Position_Table :=
     (16#01# => 16#29#,   --  Escape
      16#02# => 16#1E#,   --  1
      16#03# => 16#1F#,   --  2
      16#04# => 16#20#,   --  3
      16#05# => 16#21#,   --  4
      16#06# => 16#22#,   --  5
      16#07# => 16#23#,   --  6
      16#08# => 16#24#,   --  7
      16#09# => 16#25#,   --  8
      16#0A# => 16#26#,   --  9
      16#0B# => 16#27#,   --  0
      16#0C# => 16#2D#,   --  minus
      16#0D# => 16#2E#,   --  equals
      16#0E# => 16#2A#,   --  Backspace
      16#0F# => 16#2B#,   --  Tab
      16#10# => 16#14#,   --  Q
      16#11# => 16#1A#,   --  W
      16#12# => 16#08#,   --  E
      16#13# => 16#15#,   --  R
      16#14# => 16#17#,   --  T
      16#15# => 16#1C#,   --  Y
      16#16# => 16#18#,   --  U
      16#17# => 16#0C#,   --  I
      16#18# => 16#12#,   --  O
      16#19# => 16#13#,   --  P
      16#1A# => 16#2F#,   --  left bracket
      16#1B# => 16#30#,   --  right bracket
      16#1C# => 16#28#,   --  Enter
      16#1D# => 16#E0#,   --  left Control
      16#1E# => 16#04#,   --  A
      16#1F# => 16#16#,   --  S
      16#20# => 16#07#,   --  D
      16#21# => 16#09#,   --  F
      16#22# => 16#0A#,   --  G
      16#23# => 16#0B#,   --  H
      16#24# => 16#0D#,   --  J
      16#25# => 16#0E#,   --  K
      16#26# => 16#0F#,   --  L
      16#27# => 16#33#,   --  semicolon
      16#28# => 16#34#,   --  apostrophe
      16#29# => 16#35#,   --  grave accent
      16#2A# => 16#E1#,   --  left Shift
      16#2B# => 16#31#,   --  backslash
      16#2C# => 16#1D#,   --  Z
      16#2D# => 16#1B#,   --  X
      16#2E# => 16#06#,   --  C
      16#2F# => 16#19#,   --  V
      16#30# => 16#05#,   --  B
      16#31# => 16#11#,   --  N
      16#32# => 16#10#,   --  M
      16#33# => 16#36#,   --  comma
      16#34# => 16#37#,   --  full stop
      16#35# => 16#38#,   --  slash
      16#36# => 16#E5#,   --  right Shift
      16#38# => 16#E2#,   --  left Alt
      16#39# => 16#2C#,   --  Space
      16#3B# => 16#3A#,   --  F1
      16#3C# => 16#3B#,   --  F2
      16#3D# => 16#3C#,   --  F3
      16#3E# => 16#3D#,   --  F4
      16#3F# => 16#3E#,   --  F5
      16#40# => 16#3F#,   --  F6
      16#41# => 16#40#,   --  F7
      16#42# => 16#41#,   --  F8
      16#43# => 16#42#,   --  F9
      16#44# => 16#43#,   --  F10
      16#57# => 16#44#,   --  F11
      16#58# => 16#45#,   --  F12
      others => No_Position);

   --  The keys that follow an E0 prefix.

   Extended_Positions : constant Position_Table :=
     (16#1C# => 16#58#,   --  keypad Enter
      16#1D# => 16#E4#,   --  right Control
      16#35# => 16#54#,   --  keypad slash
      16#38# => 16#E6#,   --  right Alt
      16#47# => 16#4A#,   --  Home
      16#48# => 16#52#,   --  Up
      16#49# => 16#4B#,   --  Page Up
      16#4B# => 16#50#,   --  Left
      16#4D# => 16#4F#,   --  Right
      16#4F# => 16#4D#,   --  End
      16#50# => 16#51#,   --  Down
      16#51# => 16#4E#,   --  Page Down
      16#52# => 16#49#,   --  Insert
      16#53# => 16#4C#,   --  Delete
      others => No_Position);

   ---------
   -- Put --
   ---------

   procedure Put
     (Item     : in out Decoder;
      Value    : Rose.Words.Word_8;
      Complete : out Boolean;
      Position : out Rose.Keyboard_Layouts.Key_Position;
      Pressed  : out Boolean)
   is
      Index : constant Code := Code (Value and 16#7F#);
   begin
      Complete := False;
      Position := No_Position;
      Pressed := Value < 16#80#;

      if Value = 16#E0# then
         Item.Extended := True;
         return;
      end if;

      Position :=
        (if Item.Extended
         then Extended_Positions (Index)
         else Positions (Index));
      Item.Extended := False;
      Complete := Position /= No_Position;
   end Put;

end Scan_Codes;
