with Rose.Keys;
with Rose.Words;

package Rose.UI.Events is

   --  What happens to a page (ADR 0066, sections 4 and 6, #1675): the
   --  input that its surface gives it, and the events that its controls
   --  give the program's handlers.

   -----------
   -- Input --
   -----------

   type Input_Kind is
     (Key_Input, Pointer_Input, Focus_Input, Size_Input, Wheel_Input,
      Close_Input, Other_Input);

   type Input is record
      Kind      : Input_Kind := Other_Input;
      Key       : Rose.Keys.Key_Code := 0;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers;
      X, Y      : Integer := 0;
      Buttons   : Natural := 0;
      Focused   : Boolean := False;
      Width     : Natural := 0;
      Height    : Natural := 0;
      Steps     : Integer := 0;
   end record;
   --  One of a surface's events (interfaces/screens-surface.idl), with
   --  the fields that its Kind has:
   --
   --    Key_Input      Key, and the Modifiers that were held (Rose.Keys)
   --    Pointer_Input  X and Y, in the surface's pixels, and Buttons, a
   --                   mask with bit 0 for the first button
   --    Focus_Input    Focused: whether the surface has the keyboard
   --    Size_Input     Width and Height
   --    Wheel_Input    Steps, positive towards the user
   --    Close_Input    none: the user asks for the window to be closed
   --    Other_Input    an event of a kind that Rose.UI doesn't know

   function Key
     (Code      : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers)
      return Input
   is ((Kind => Key_Input, Key => Code, Modifiers => Modifiers,
        others => <>));

   function Pointer (X, Y : Integer; Buttons : Natural := 0) return Input
   is ((Kind => Pointer_Input, X => X, Y => Y, Buttons => Buttons,
        others => <>));

   function Focus (Focused : Boolean) return Input
   is ((Kind => Focus_Input, Focused => Focused, others => <>));

   function Size (Width, Height : Natural) return Input
   is ((Kind => Size_Input, Width => Width, Height => Height,
        others => <>));

   function Wheel (Steps : Integer) return Input
   is ((Kind => Wheel_Input, Steps => Steps, others => <>));

   function Close return Input
   is ((Kind => Close_Input, others => <>));

   function Decode
     (Kind, First, Second, Third : Rose.Words.Word_32)
      return Input;
   --  The event in a surface's four words, as Screens.Surface's Events
   --  gives them. A key past Rose.Keys.Key_Code, or an unknown kind, is
   --  Other_Input.

   ------------
   -- Events --
   ------------

   type Event_Kind is
     (Click, Text_Changed, Enter, Toggled, Selection_Changed,
      Canvas_Pointer, Canvas_Key);
   --  What a control does, for its handler (ADR 0066, section 4):
   --
   --    Click              a button is clicked, with the pointer, or with
   --                       Enter or Space while it has the focus
   --    Text_Changed       the text of a text field or a text area is
   --                       changed by typing
   --    Enter              Enter is pressed in a text field
   --    Toggled            a check box is checked or cleared, or a radio
   --                       button is chosen
   --    Selection_Changed  another option of a <select> is chosen
   --    Canvas_Pointer     the pointer moves over a canvas, or a button
   --                       goes down or up on it
   --    Canvas_Key         a key is pressed while a canvas has the focus

   type Event is record
      Kind      : Event_Kind := Click;
      X, Y      : Integer := 0;
      Buttons   : Natural := 0;
      Key       : Rose.Keys.Key_Code := 0;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers;
   end record;
   --  An event. A Canvas_Pointer event has X and Y, from the top left of
   --  the canvas's pixels, and the Buttons that are down; a Canvas_Key
   --  event has Key and Modifiers.

end Rose.UI.Events;
