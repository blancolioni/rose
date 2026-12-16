with Rose.Keys;
with Rose.Words;

with Rose.UI.Fonts;
with Rose.UI.Text;

package body Rose.UI.Pages.Interaction is

   use Rose.UI.Boxes;
   use Rose.UI.Documents;
   use all type Rose.UI.Events.Input_Kind;
   use all type Rose.UI.Events.Event_Kind;
   use type Rose.Words.Word;
   use type Rose.UI.Css.Keyword;

   package Lines renames Rose.Line_Editors.Lines;

   Tab             : constant := 9;
   Line_Feed       : constant := 10;
   Carriage_Return : constant := 13;
   Space           : constant := 32;

   Wheel_Lines : constant := 3;
   --  How many lines a step of the wheel scrolls.

   LF : constant Character := Character'Val (Line_Feed);

   function Event_Of
     (Kind : Rose.UI.Events.Event_Kind)
      return Rose.UI.Events.Event
   is ((Kind => Kind, others => <>));

   function Is_Continuation (Item : Character) return Boolean
   is (Character'Pos (Item) in 16#80# .. 16#BF#);
   --  A byte that continues a character in UTF-8.

   function Advance
     (Text  : String;
      From  : Natural;
      Count : Natural;
      Stop  : Natural)
      return Natural;
   --  The position Count characters after From in Text, but not past
   --  Stop. Positions count bytes from the start of Text.

   function Characters (Text : String) return Natural;
   --  How many characters Text has.

   procedure Click
     (Item : in out Page;
      Node : Node_Id);
   --  The control Node is clicked: a button gives a Click event, a check
   --  box is toggled, and a radio button is chosen.

   function Control_At
     (Item : Page;
      Node : Node_Id)
      return Node_Id;
   --  The control that the pointer acts on over the element Node: Node
   --  or the control around it, or a label's control, or an option.

   function Document_Order (Item : Page) return Node_Vectors.Vector;
   --  The elements of the page, in document order.

   procedure Drag
     (Item : in out Page;
      X, Y : Integer);
   --  The pointer is at X, Y while a scroll bar's thumb is dragged.

   procedure Edit_Area
     (Item      : in out Page;
      Node      : Node_Id;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word);
   --  A key in the text area Node, which has the focus.

   procedure Edit_Field
     (Item      : in out Page;
      Node      : Node_Id;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word);
   --  A key in the text field Node, which has the focus.

   function First_Control
     (Item : Page;
      Node : Node_Id)
      return Node_Id;
   --  The first control in Node, for a label with no for, or No_Node.

   function Is_Inside (Doc : Document; Node, Ancestor : Node_Id)
      return Boolean;
   --  Node is Ancestor or one of its descendants.

   procedure Move_Option
     (Item : in out Page;
      Node : Node_Id;
      Step : Integer);
   --  Choose the option Step after the one chosen in the select Node.

   procedure Move_Radio
     (Item : in out Page;
      Node : Node_Id;
      Step : Integer);
   --  Focus and choose the radio button Step after Node in its group.

   function Nearest
     (Text   : String;
      From   : Natural;
      Stop   : Natural;
      Offset : Integer)
      return Natural;
   --  The position between From and Stop in Text whose text from From is
   --  nearest Offset pixels wide.

   function Next_Focus
     (Item     : Page;
      Backward : Boolean)
      return Node_Id;
   --  The control after the focused one that takes the focus, or before
   --  it if Backward, round the page; or No_Node if none does.

   function Next_End (Text : String; Position : Natural) return Natural;
   --  Where the character after Position in Text ends.

   procedure On_Key
     (Item      : in out Page;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word);
   --  A key.

   procedure On_Pointer
     (Item    : in out Page;
      X, Y    : Integer;
      Buttons : Natural);
   --  The pointer is at X, Y with Buttons down.

   procedure On_Wheel
     (Item  : in out Page;
      Steps : Integer);
   --  The wheel turned Steps steps.

   procedure Press
     (Item  : in out Page;
      X, Y  : Integer;
      Under : Node_Id);
   --  The first button went down at X, Y, over Under.

   procedure Press_Scroll_Bar
     (Item    : in out Page;
      X, Y    : Integer;
      Under   : Node_Id;
      Handled : out Boolean);
   --  If X, Y is on a scroll bar of Under or of an element around it,
   --  start dragging its thumb, or scroll by a page, and set Handled.

   function Previous_Start (Text : String; Position : Natural) return Natural;
   --  Where the character before Position in Text starts.

   procedure Queue_Pointer
     (Item    : in out Page;
      Node    : Node_Id;
      X, Y    : Integer;
      Buttons : Natural);
   --  Give the canvas Node a Canvas_Pointer event for the pointer at X,
   --  Y on the surface.

   procedure Release
     (Item  : in out Page;
      Under : Node_Id);
   --  The first button went up, over Under.

   procedure Scroll_Into_View
     (Item      : in out Page;
      Container : Node_Id;
      Child     : Node_Id);
   --  Scroll Container, which clips, so that Child can be seen.

   procedure Set_Hover
     (Item  : in out Page;
      Under : Node_Id);
   --  The pointer is over Under: put it and its ancestors in :hover, and
   --  take the others out.

   function Text_Position
     (Item : Page;
      Node : Node_Id;
      X, Y : Integer)
      return Natural;
   --  Where in the text of the focused text field or text area Node the
   --  point X, Y is.

   -------------
   -- Advance --
   -------------

   function Advance
     (Text  : String;
      From  : Natural;
      Count : Natural;
      Stop  : Natural)
      return Natural
   is
      Result : Natural := From;
   begin
      for I in 1 .. Count loop
         exit when Result >= Stop;
         Result := Next_End (Text, Result);
      end loop;
      return Natural'Min (Result, Stop);
   end Advance;

   ----------------
   -- Characters --
   ----------------

   function Characters (Text : String) return Natural is
      Count : Natural := 0;
   begin
      for Ch of Text loop
         if not Is_Continuation (Ch) then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Characters;

   -----------
   -- Click --
   -----------

   procedure Click
     (Item : in out Page;
      Node : Node_Id)
   is
   begin
      case Item.Doc.Kind (Node) is
         when Button_Element =>
            Queue (Item, Node, Event_Of (Click));
         when Input_Element =>
            if Input_Type (Item.Doc, Node) = "checkbox" then
               Item.Set_Checked
                 (Node, not Item.State (Node, Rose.UI.Css.Checked));
               Queue (Item, Node, Event_Of (Toggled));
            elsif Input_Type (Item.Doc, Node) = "radio"
              and then not Item.State (Node, Rose.UI.Css.Checked)
            then
               Item.Set_Checked (Node, True);
               Queue (Item, Node, Event_Of (Toggled));
            end if;
         when others =>
            null;
      end case;
   end Click;

   ----------------
   -- Control_At --
   ----------------

   function Control_At
     (Item : Page;
      Node : Node_Id)
      return Node_Id
   is
      Current : Node_Id := Node;
   begin
      while Current /= No_Node loop
         case Item.Doc.Kind (Current) is
            when Button_Element | Input_Element | Textarea_Element
               | Select_Element | Canvas_Element | Option_Element =>
               return Current;
            when Label_Element =>
               if Item.Doc.Has_Attribute (Current, For_Attribute) then
                  return Item.Doc.Element_By_Id
                    (Item.Doc.Attribute (Current, For_Attribute));
               end if;
               return First_Control (Item, Current);
            when others =>
               null;
         end case;
         Current := Item.Doc.Parent (Current);
      end loop;
      return No_Node;
   end Control_At;

   --------------------
   -- Document_Order --
   --------------------

   function Document_Order (Item : Page) return Node_Vectors.Vector is
      Result : Node_Vectors.Vector;

      procedure Walk (Node : Node_Id);
      --  Add Node and the elements in it to Result.

      ----------
      -- Walk --
      ----------

      procedure Walk (Node : Node_Id) is
         Child : Node_Id := Item.Doc.First_Child (Node);
      begin
         Result.Append (Node);
         while Child /= No_Node loop
            if Item.Doc.Is_Element (Child) then
               Walk (Child);
            end if;
            Child := Item.Doc.Next_Sibling (Child);
         end loop;
      end Walk;

   begin
      if Item.Doc.Root /= No_Node then
         Walk (Item.Doc.Root);
      end if;
      return Result;
   end Document_Order;

   ----------
   -- Drag --
   ----------

   procedure Drag
     (Item : in out Page;
      X, Y : Integer)
   is
      B : constant Rose.UI.Boxes.Box := Item.Box (Item.Dragged);
   begin
      if Item.Drag_Across then
         declare
            Room : constant Integer :=
              Horizontal_Track (B).Width - Horizontal_Thumb (B).Width;
         begin
            if Room > 0 then
               Item.Scroll
                 (Item.Dragged,
                  Item.Drag_Scroll
                  + (X - Item.Drag_From) * Max_Scroll_X (B) / Room,
                  B.Scroll_Y);
            end if;
         end;
      else
         declare
            Room : constant Integer :=
              Vertical_Track (B).Height - Vertical_Thumb (B).Height;
         begin
            if Room > 0 then
               Item.Scroll
                 (Item.Dragged, B.Scroll_X,
                  Item.Drag_Scroll
                  + (Y - Item.Drag_From) * Max_Scroll_Y (B) / Room);
            end if;
         end;
      end if;
   end Drag;

   ---------------
   -- Edit_Area --
   ---------------

   procedure Edit_Area
     (Item      : in out Page;
      Node      : Node_Id;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
   is
      use Ada.Strings.Unbounded;
      Text       : constant String := Item.Element_Text (Node);
      Cursor     : constant Natural := Natural'Min (Item.Caret, Text'Length);
      Line_Start : Natural := Cursor;
      Line_End   : Natural := Cursor;
      New_Text   : Unbounded_String := To_Unbounded_String (Text);
      New_Cursor : Natural := Cursor;

      function Column return Natural
      is (Characters (Text (Line_Start + 1 .. Cursor)));
      --  The cursor's column, in characters.

   begin
      while Line_Start > 0 and then Text (Line_Start) /= LF loop
         Line_Start := Line_Start - 1;
      end loop;
      while Line_End < Text'Length and then Text (Line_End + 1) /= LF loop
         Line_End := Line_End + 1;
      end loop;

      if (Modifiers and Rose.Keys.Alt) /= 0 then
         return;

      elsif Key = Rose.Keys.Up then
         if Line_Start > 0 then
            declare
               Above : Natural := Line_Start - 1;
            begin
               while Above > 0 and then Text (Above) /= LF loop
                  Above := Above - 1;
               end loop;
               New_Cursor := Advance (Text, Above, Column, Line_Start - 1);
            end;
         end if;

      elsif Key = Rose.Keys.Down then
         if Line_End < Text'Length then
            declare
               Below : Natural := Line_End + 1;
            begin
               while Below < Text'Length and then Text (Below + 1) /= LF loop
                  Below := Below + 1;
               end loop;
               New_Cursor := Advance (Text, Line_End + 1, Column, Below);
            end;
         end if;

      else
         case Lines.Command_Of (Key, Modifiers) is
            when Lines.No_Command | Lines.Delete_Word =>
               null;
            when Lines.Insert_Character =>
               declare
                  Typed : constant String :=
                    Rose.UI.Text.Encode (Rose.UI.Text.Code_Point (Key));
               begin
                  New_Text := To_Unbounded_String
                    (Text (1 .. Cursor) & Typed
                     & Text (Cursor + 1 .. Text'Length));
                  New_Cursor := Cursor + Typed'Length;
               end;
            when Lines.Accept_Line =>
               New_Text := To_Unbounded_String
                 (Text (1 .. Cursor) & LF & Text (Cursor + 1 .. Text'Length));
               New_Cursor := Cursor + 1;
            when Lines.Move_Left =>
               New_Cursor := Previous_Start (Text, Cursor);
            when Lines.Move_Right =>
               New_Cursor := Next_End (Text, Cursor);
            when Lines.Move_Home =>
               New_Cursor := Line_Start;
            when Lines.Move_End =>
               New_Cursor := Line_End;
            when Lines.Delete_Back =>
               if Cursor > 0 then
                  New_Cursor := Previous_Start (Text, Cursor);
                  New_Text := To_Unbounded_String
                    (Text (1 .. New_Cursor)
                     & Text (Cursor + 1 .. Text'Length));
               end if;
            when Lines.Delete_Forward =>
               if Cursor < Text'Length then
                  New_Text := To_Unbounded_String
                    (Text (1 .. Cursor)
                     & Text (Next_End (Text, Cursor) + 1 .. Text'Length));
               end if;
            when Lines.Delete_To_Start =>
               New_Text := To_Unbounded_String
                 (Text (1 .. Line_Start) & Text (Cursor + 1 .. Text'Length));
               New_Cursor := Line_Start;
         end case;
      end if;

      if New_Text /= Text then
         Item.Set_Content (Node, To_String (New_Text));
         Item.Caret := New_Cursor;
         Queue (Item, Node, Event_Of (Text_Changed));
      elsif New_Cursor /= Cursor then
         Item.Caret := New_Cursor;
         Add_Damage (Item, Item.Screen_Box (Node));
      end if;
   end Edit_Area;

   ----------------
   -- Edit_Field --
   ----------------

   procedure Edit_Field
     (Item      : in out Page;
      Node      : Node_Id;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
   is
      Command    : constant Lines.Command := Lines.Command_Of (Key, Modifiers);
      Before     : constant String := Lines.Text (Item.Field);
      Old_Cursor : constant Natural := Lines.Cursor (Item.Field);
      Limit      : constant Natural :=
        Attribute_Number (Item.Doc, Node, Maxlength_Attribute, Natural'Last);
   begin
      case Command is
         when Lines.No_Command =>
            return;
         when Lines.Accept_Line =>
            Queue (Item, Node, Event_Of (Enter));
            return;
         when others =>
            Lines.Apply (Item.Field, Command, Key);
      end case;

      if Characters (Lines.Text (Item.Field)) > Limit then
         Lines.Set (Item.Field, Before, Old_Cursor);
      end if;

      Item.Caret := Lines.Cursor (Item.Field);

      if Lines.Text (Item.Field) /= Before then
         Item.Doc.Set_Attribute
           (Node, Value_Attribute, Lines.Text (Item.Field));
         Changed (Item, Node);
         Queue (Item, Node, Event_Of (Text_Changed));
      elsif Item.Caret /= Old_Cursor then
         Add_Damage (Item, Item.Screen_Box (Node));
      end if;
   end Edit_Field;

   -------------------
   -- First_Control --
   -------------------

   function First_Control
     (Item : Page;
      Node : Node_Id)
      return Node_Id
   is
      Child : Node_Id := Item.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Item.Doc.Is_Element (Child) then
            if Item.Doc.Kind (Child) in Button_Element | Input_Element
              | Textarea_Element | Select_Element
            then
               return Child;
            end if;

            declare
               Inner : constant Node_Id := First_Control (Item, Child);
            begin
               if Inner /= No_Node then
                  return Inner;
               end if;
            end;
         end if;
         Child := Item.Doc.Next_Sibling (Child);
      end loop;
      return No_Node;
   end First_Control;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Item  : in out Page;
      Input : Rose.UI.Events.Input)
   is
   begin
      case Input.Kind is
         when Key_Input =>
            On_Key (Item, Input.Key, Input.Modifiers);
         when Pointer_Input =>
            On_Pointer (Item, Input.X, Input.Y, Input.Buttons);
         when Focus_Input =>
            Item.Has_Keyboard := Input.Focused;
            if Item.Focused /= No_Node then
               Item.Set_State
                 (Item.Focused, Rose.UI.Css.Focus, Input.Focused);
            end if;
         when Size_Input =>
            Item.Set_Size (Input.Width, Input.Height);
         when Wheel_Input =>
            On_Wheel (Item, Input.Steps);
         when Close_Input =>
            Item.Closed := True;
         when Other_Input =>
            null;
      end case;
   end Handle;

   ---------------
   -- Is_Inside --
   ---------------

   function Is_Inside (Doc : Document; Node, Ancestor : Node_Id)
      return Boolean
   is
      Current : Node_Id := Node;
   begin
      while Current /= No_Node loop
         if Current = Ancestor then
            return True;
         end if;
         Current := Doc.Parent (Current);
      end loop;
      return False;
   end Is_Inside;

   -----------------
   -- Move_Option --
   -----------------

   procedure Move_Option
     (Item : in out Page;
      Node : Node_Id;
      Step : Integer)
   is
      Options : Node_Vectors.Vector;
      Current : constant Node_Id := Item.Selected_Option (Node);
      Child   : Node_Id := Item.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Item.Doc.Is_Element (Child)
           and then Item.Doc.Kind (Child) = Option_Element
           and then not Item.State (Child, Rose.UI.Css.Disabled)
         then
            Options.Append (Child);
         end if;
         Child := Item.Doc.Next_Sibling (Child);
      end loop;

      if Options.Is_Empty then
         return;
      end if;

      declare
         Index  : constant Natural := Options.Find_Index (Current);
         Target : constant Positive :=
           (if Index = 0
            then (if Step > 0 then 1 else Options.Last_Index)
            else Integer'Max
                   (1, Integer'Min (Options.Last_Index, Index + Step)));
         Chosen : constant Node_Id := Options (Target);
      begin
         if Chosen /= Current then
            Item.Select_Option (Node, Chosen);
            Queue (Item, Node, Event_Of (Selection_Changed));
            if Is_List_Box (Item.Doc, Node) then
               Scroll_Into_View (Item, Node, Chosen);
            end if;
         end if;
      end;
   end Move_Option;

   ----------------
   -- Move_Radio --
   ----------------

   procedure Move_Radio
     (Item : in out Page;
      Node : Node_Id;
      Step : Integer)
   is
      Name  : constant String := Item.Doc.Attribute (Node, Name_Attribute);
      Group : Node_Vectors.Vector;
   begin
      if Name = "" then
         return;
      end if;

      for Other of Document_Order (Item) loop
         if Item.Doc.Kind (Other) = Input_Element
           and then Input_Type (Item.Doc, Other) = "radio"
           and then Item.Doc.Attribute (Other, Name_Attribute) = Name
           and then (Other = Node or else Takes_Focus (Item, Other))
         then
            Group.Append (Other);
         end if;
      end loop;

      declare
         Count  : constant Positive := Group.Last_Index;
         Index  : constant Positive := Group.Find_Index (Node);
         Target : constant Node_Id :=
           Group ((Index - 1 + Step) mod Count + 1);
      begin
         if Target /= Node then
            Item.Set_Focus (Target);
            Item.Set_Checked (Target, True);
            Queue (Item, Target, Event_Of (Toggled));
         end if;
      end;
   end Move_Radio;

   -------------
   -- Nearest --
   -------------

   function Nearest
     (Text   : String;
      From   : Natural;
      Stop   : Natural;
      Offset : Integer)
      return Natural
   is
      Best     : Natural := From;
      Distance : Natural := abs Offset;
      Position : Natural := From;
   begin
      while Position < Stop loop
         Position := Next_End (Text, Position);
         declare
            Here : constant Natural :=
              abs (Rose.UI.Fonts.Width (Text (From + 1 .. Position))
                   - Offset);
         begin
            if Here < Distance then
               Best := Position;
               Distance := Here;
            end if;
         end;
      end loop;
      return Best;
   end Nearest;

   --------------
   -- Next_End --
   --------------

   function Next_End (Text : String; Position : Natural) return Natural is
      Result : Natural := Position;
   begin
      if Result >= Text'Length then
         return Text'Length;
      end if;

      Result := Result + 1;
      while Result < Text'Length
        and then Is_Continuation (Text (Text'First + Result))
      loop
         Result := Result + 1;
      end loop;
      return Result;
   end Next_End;

   ----------------
   -- Next_Focus --
   ----------------

   function Next_Focus
     (Item     : Page;
      Backward : Boolean)
      return Node_Id
   is
      Order : Node_Vectors.Vector;
   begin
      for Node of Document_Order (Item) loop
         if Takes_Focus (Item, Node) then
            Order.Append (Node);
         end if;
      end loop;

      if Order.Is_Empty then
         return No_Node;
      end if;

      declare
         Index : constant Natural := Order.Find_Index (Item.Focused);
      begin
         if Index = 0 then
            return (if Backward then Order.Last_Element
                    else Order.First_Element);
         elsif Backward then
            return Order (if Index = 1 then Order.Last_Index
                          else Index - 1);
         else
            return Order (if Index = Order.Last_Index then 1
                          else Index + 1);
         end if;
      end;
   end Next_Focus;

   ------------
   -- On_Key --
   ------------

   procedure On_Key
     (Item      : in out Page;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
   is
      Focused : constant Node_Id := Item.Focused;
   begin
      if Key = Tab
        and then (Modifiers and (Rose.Keys.Control or Rose.Keys.Alt)) = 0
      then
         Item.Set_Focus
           (Next_Focus (Item, (Modifiers and Rose.Keys.Shift) /= 0));
         return;
      end if;

      if Focused = No_Node then
         return;
      end if;

      case Item.Doc.Kind (Focused) is
         when Button_Element =>
            if Key in Line_Feed | Carriage_Return | Space then
               Queue (Item, Focused, Event_Of (Click));
            end if;

         when Input_Element =>
            declare
               Kind : constant String := Input_Type (Item.Doc, Focused);
            begin
               if Kind = "checkbox" then
                  if Key = Space then
                     Click (Item, Focused);
                  end if;
               elsif Kind = "radio" then
                  if Key = Space then
                     Click (Item, Focused);
                  elsif Key = Rose.Keys.Up or else Key = Rose.Keys.Left then
                     Move_Radio (Item, Focused, -1);
                  elsif Key = Rose.Keys.Down or else Key = Rose.Keys.Right
                  then
                     Move_Radio (Item, Focused, 1);
                  end if;
               else
                  Edit_Field (Item, Focused, Key, Modifiers);
               end if;
            end;

         when Textarea_Element =>
            Edit_Area (Item, Focused, Key, Modifiers);

         when Select_Element =>
            if Key = Rose.Keys.Up then
               Move_Option (Item, Focused, -1);
            elsif Key = Rose.Keys.Down then
               Move_Option (Item, Focused, 1);
            end if;

         when Canvas_Element =>
            Queue (Item, Focused,
                   (Kind      => Canvas_Key,
                    Key       => Key,
                    Modifiers => Modifiers,
                    others    => <>));

         when others =>
            null;
      end case;
   end On_Key;

   ----------------
   -- On_Pointer --
   ----------------

   procedure On_Pointer
     (Item    : in out Page;
      X, Y    : Integer;
      Buttons : Natural)
   is
      Was_Down : constant Boolean := Item.Buttons mod 2 = 1;
      Is_Down  : constant Boolean := Buttons mod 2 = 1;
      Under    : Node_Id;
   begin
      Item.Pointer_X := X;
      Item.Pointer_Y := Y;
      Item.Buttons := Buttons;

      if Item.Dragged /= No_Node then
         if Is_Down then
            Drag (Item, X, Y);
            return;
         end if;
         Item.Dragged := No_Node;
      end if;

      Under := Item.Element_At (X, Y);
      Set_Hover (Item, Under);

      if Item.Captured /= No_Node then
         Queue_Pointer (Item, Item.Captured, X, Y, Buttons);
         if not Is_Down then
            Item.Captured := No_Node;
         end if;
      elsif Under /= No_Node
        and then Item.Doc.Kind (Under) = Canvas_Element
        and then not Item.State (Under, Rose.UI.Css.Disabled)
      then
         Queue_Pointer (Item, Under, X, Y, Buttons);
      end if;

      if Is_Down and then not Was_Down then
         Press (Item, X, Y, Under);
      elsif Was_Down and then not Is_Down then
         Release (Item, Under);
      end if;
   end On_Pointer;

   --------------
   -- On_Wheel --
   --------------

   procedure On_Wheel
     (Item  : in out Page;
      Steps : Integer)
   is
      Current : Node_Id := Item.Element_At (Item.Pointer_X, Item.Pointer_Y);
   begin
      while Current /= No_Node loop
         declare
            B : constant Rose.UI.Boxes.Box := Item.Box (Current);
         begin
            if B.Clips and then Max_Scroll_Y (B) > 0
              and then (Item.Style (Current).Overflow = Rose.UI.Css.Auto
                        or else (Item.Doc.Kind (Current) = Select_Element
                                 and then Is_List_Box (Item.Doc, Current)))
            then
               Item.Scroll
                 (Current, B.Scroll_X,
                  B.Scroll_Y
                  + Steps * Wheel_Lines * Rose.UI.Fonts.Line_Height);
               return;
            end if;
         end;
         Current := Item.Doc.Parent (Current);
      end loop;
   end On_Wheel;

   -----------
   -- Press --
   -----------

   procedure Press
     (Item  : in out Page;
      X, Y  : Integer;
      Under : Node_Id)
   is
      Handled : Boolean;
      Control : Node_Id;
   begin
      Press_Scroll_Bar (Item, X, Y, Under, Handled);
      if Handled then
         return;
      end if;

      Control := Control_At (Item, Under);
      if Control /= No_Node
        and then Item.State (Control, Rose.UI.Css.Disabled)
      then
         Control := No_Node;
      end if;

      if Control /= No_Node
        and then Item.Doc.Kind (Control) = Option_Element
      then
         declare
            List : constant Node_Id := Item.Doc.Parent (Control);
         begin
            if not Item.State (List, Rose.UI.Css.Disabled) then
               Item.Set_Focus (List);
               if Item.Selected_Option (List) /= Control then
                  Item.Select_Option (List, Control);
                  Queue (Item, List, Event_Of (Selection_Changed));
               end if;
            end if;
         end;
         return;
      end if;

      Item.Set_Focus (Control);

      if Control = No_Node then
         return;
      elsif Item.Doc.Kind (Control) = Canvas_Element then
         Item.Captured := Control;
         return;
      end if;

      Item.Pressed := Control;
      Item.Set_State (Control, Rose.UI.Css.Active, True);

      if Item.Focused = Control
        and then (Is_Text_Field (Item.Doc, Control)
                  or else Item.Doc.Kind (Control) = Textarea_Element)
      then
         Item.Caret := Text_Position (Item, Control, X, Y);
         if Is_Text_Field (Item.Doc, Control) then
            Lines.Move_To (Item.Field, Item.Caret);
         end if;
         Add_Damage (Item, Item.Screen_Box (Control));
      end if;
   end Press;

   ----------------------
   -- Press_Scroll_Bar --
   ----------------------

   procedure Press_Scroll_Bar
     (Item    : in out Page;
      X, Y    : Integer;
      Under   : Node_Id;
      Handled : out Boolean)
   is
      Current : Node_Id := Under;
   begin
      Handled := False;
      while Current /= No_Node loop
         declare
            B      : constant Rose.UI.Boxes.Box := Item.Box (Current);
            Client : constant Rectangle := Client_Box (B);
            DX, DY : Integer;
         begin
            if B.Clips and then (B.Vertical_Bar or else B.Horizontal_Bar)
            then
               Rose.UI.Layout.Scroll_Offset
                 (Item.Doc, Item.Boxes, Current, DX, DY);

               declare
                  V_Track : constant Rectangle :=
                    Translate (Vertical_Track (B), DX, DY);
                  V_Thumb : constant Rectangle :=
                    Translate (Vertical_Thumb (B), DX, DY);
                  H_Track : constant Rectangle :=
                    Translate (Horizontal_Track (B), DX, DY);
                  H_Thumb : constant Rectangle :=
                    Translate (Horizontal_Thumb (B), DX, DY);
               begin
                  Handled := True;
                  if Contains ((V_Track.X, V_Thumb.Y, V_Track.Width,
                                V_Thumb.Height), X, Y)
                  then
                     Item.Dragged := Current;
                     Item.Drag_Across := False;
                     Item.Drag_From := Y;
                     Item.Drag_Scroll := B.Scroll_Y;
                  elsif Contains (V_Track, X, Y) then
                     Item.Scroll
                       (Current, B.Scroll_X,
                        (if Y < V_Thumb.Y then B.Scroll_Y - Client.Height
                         else B.Scroll_Y + Client.Height));
                  elsif Contains ((H_Thumb.X, H_Track.Y, H_Thumb.Width,
                                   H_Track.Height), X, Y)
                  then
                     Item.Dragged := Current;
                     Item.Drag_Across := True;
                     Item.Drag_From := X;
                     Item.Drag_Scroll := B.Scroll_X;
                  elsif Contains (H_Track, X, Y) then
                     Item.Scroll
                       (Current,
                        (if X < H_Thumb.X then B.Scroll_X - Client.Width
                         else B.Scroll_X + Client.Width),
                        B.Scroll_Y);
                  else
                     Handled := False;
                  end if;

                  if Handled then
                     return;
                  end if;
               end;
            end if;
         end;
         Current := Item.Doc.Parent (Current);
      end loop;
   end Press_Scroll_Bar;

   --------------------
   -- Previous_Start --
   --------------------

   function Previous_Start (Text : String; Position : Natural) return Natural
   is
      Result : Natural := Natural'Min (Position, Text'Length);
   begin
      if Result = 0 then
         return 0;
      end if;

      Result := Result - 1;
      while Result > 0
        and then Is_Continuation (Text (Text'First + Result))
      loop
         Result := Result - 1;
      end loop;
      return Result;
   end Previous_Start;

   -------------------
   -- Queue_Pointer --
   -------------------

   procedure Queue_Pointer
     (Item    : in out Page;
      Node    : Node_Id;
      X, Y    : Integer;
      Buttons : Natural)
   is
      DX, DY  : Integer;
      Content : Rectangle;
      PX, PY  : Integer;
   begin
      Rose.UI.Layout.Scroll_Offset (Item.Doc, Item.Boxes, Node, DX, DY);
      Content := Translate (Content_Box (Item.Box (Node)), DX, DY);
      PX := X - Content.X;
      PY := Y - Content.Y;

      --  A canvas that CSS sizes is drawn scaled to its box: the pointer
      --  is given in the canvas's own pixels.

      if Item.Rasters.Contains (Node) then
         declare
            Pixels : constant Raster_Access := Item.Rasters.Element (Node);
         begin
            if Content.Width > 0 and then Content.Height > 0 then
               PX := PX * Pixels.Width / Content.Width;
               PY := PY * Pixels.Height / Content.Height;
            end if;
         end;
      end if;

      Queue (Item, Node,
             (Kind    => Canvas_Pointer,
              X       => PX,
              Y       => PY,
              Buttons => Buttons,
              others  => <>));
   end Queue_Pointer;

   -------------
   -- Release --
   -------------

   procedure Release
     (Item  : in out Page;
      Under : Node_Id)
   is
      Target : constant Node_Id := Item.Pressed;
   begin
      if Target = No_Node then
         return;
      end if;

      Item.Pressed := No_Node;
      Item.Set_State (Target, Rose.UI.Css.Active, False);
      if Control_At (Item, Under) = Target then
         Click (Item, Target);
      end if;
   end Release;

   ----------------------
   -- Scroll_Into_View --
   ----------------------

   procedure Scroll_Into_View
     (Item      : in out Page;
      Container : Node_Id;
      Child     : Node_Id)
   is
      B      : constant Rose.UI.Boxes.Box := Item.Box (Container);
      Shown  : constant Rectangle := Item.Box (Child).Border_Box;
      Client : constant Rectangle := Client_Box (B);
      Top    : constant Integer := Shown.Y - Client.Y;
   begin
      if not B.Clips then
         return;
      elsif Top < B.Scroll_Y then
         Item.Scroll (Container, B.Scroll_X, Top);
      elsif Top + Shown.Height > B.Scroll_Y + Client.Height then
         Item.Scroll
           (Container, B.Scroll_X, Top + Shown.Height - Client.Height);
      end if;
   end Scroll_Into_View;

   ---------------
   -- Set_Hover --
   ---------------

   procedure Set_Hover
     (Item  : in out Page;
      Under : Node_Id)
   is
      Changed : Node_Vectors.Vector;
      Current : Node_Id := Item.Hovered;
   begin
      if Under = Item.Hovered then
         return;
      end if;

      while Current /= No_Node loop
         if Under = No_Node or else not Is_Inside (Item.Doc, Under, Current)
         then
            Put_State (Item, Current, Rose.UI.Css.Hover, False, Changed);
         end if;
         Current := Item.Doc.Parent (Current);
      end loop;

      Current := Under;
      while Current /= No_Node loop
         Put_State (Item, Current, Rose.UI.Css.Hover, True, Changed);
         Current := Item.Doc.Parent (Current);
      end loop;

      Item.Hovered := Under;
      Changed_Nodes (Item, Changed);
   end Set_Hover;

   -------------------
   -- Text_Position --
   -------------------

   function Text_Position
     (Item : Page;
      Node : Node_Id;
      X, Y : Integer)
      return Natural
   is
      DX, DY  : Integer;
      Content : Rectangle;
   begin
      Rose.UI.Layout.Scroll_Offset (Item.Doc, Item.Boxes, Node, DX, DY);
      Content := Translate (Content_Box (Item.Box (Node)), DX, DY);

      if Is_Text_Field (Item.Doc, Node) then
         declare
            Text : constant String := Lines.Text (Item.Field);
         begin
            return Nearest (Text, 0, Text'Length, X - Content.X);
         end;
      end if;

      declare
         Text  : constant String := Item.Element_Text (Node);
         Row   : constant Natural :=
           Natural'Max (0, Y - Content.Y) / Rose.UI.Fonts.Line_Height;
         Start : Natural := 0;
         Stop  : Natural;
      begin
         for I in 1 .. Row loop
            while Start < Text'Length and then Text (Start + 1) /= LF loop
               Start := Start + 1;
            end loop;
            exit when Start >= Text'Length;
            Start := Start + 1;
         end loop;

         Stop := Start;
         while Stop < Text'Length and then Text (Stop + 1) /= LF loop
            Stop := Stop + 1;
         end loop;
         return Nearest (Text, Start, Stop, X - Content.X);
      end;
   end Text_Position;

end Rose.UI.Pages.Interaction;
