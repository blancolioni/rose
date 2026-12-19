with Rose.Keys;
with Rose.Words;

package Rose.Keyboard_Layouts is

   --  The keyboard layout (#734, #1777, ADR 0070 section 7): what each
   --  key types, with the modifiers held and the dead keys typed before
   --  it. Every keyboard's process shares it: ps2 and, later, usb-hid
   --  (#1779). Each keeps a Keyboard_State per keyboard, so a modifier
   --  held on one keyboard doesn't change the keys of another.

   --  A key is named by its position: its USB HID usage on the Keyboard
   --  page (07), which is the one standard numbering of every physical
   --  key. usb-hid gets it from the keyboard as it is; ps2 maps the PS/2
   --  controller's scan code set 1 to it.

   subtype Key_Position is Rose.Words.Word_8;

   type Key_Press is
      record
         Key       : Rose.Keys.Key_Code;
         Modifiers : Rose.Keys.Modifier_Set;
      end record;

   type Key_Press_Array is array (Positive range <>) of Key_Press;

   type Keyboard_State is private;
   --  The modifiers that are held, and a dead key that was typed. A new
   --  state has none.

   procedure Handle_Key
     (State    : in out Keyboard_State;
      Position : Key_Position;
      Pressed  : Boolean;
      Result   : out Key_Press_Array;
      Last     : out Natural)
     with Pre => Result'First = 1 and then Result'Length >= 2;
   --  The key at Position was pressed, or released if Pressed is False.
   --  Result (1 .. Last) are the keys it gives, with the modifiers that
   --  are held, which may be none. A dead key gives nothing, and the key
   --  after one gives the character that the two compose, or both if
   --  they don't.

private

   type Modifier_Key is (Shift_Key, Control_Key, Alt_Key, AltGr_Key);

   type Held_Array is array (Modifier_Key) of Boolean;

   type Keyboard_State is
      record
         Held           : Held_Array := (others => False);
         Pending_Accent : Rose.Keys.Key_Code := 0;
         --  The accent of a dead key that was typed, or 0.
      end record;

end Rose.Keyboard_Layouts;
