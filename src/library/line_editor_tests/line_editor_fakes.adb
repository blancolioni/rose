with Ada.Strings.Fixed;

with Rose.Keys;

package body Line_Editor_Fakes is

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Offset;

   procedure Draw
     (Item : in out Fake_Terminal;
      Ch   : Character);
   --  Draw Ch on the screen at the cursor.

   Words : constant array (1 .. 4) of Unbounded_String :=
             (To_Unbounded_String ("apple"),
              To_Unbounded_String ("applet"),
              To_Unbounded_String ("banana"),
              To_Unbounded_String ("docs"));

   --------------
   -- Complete --
   --------------

   overriding function Complete
     (Item   : in out Fake_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is
      Start : Natural := Cursor;
   begin
      while Start > 0 and then Line (Line'First + Start - 1) /= ' ' loop
         Start := Start - 1;
      end loop;

      Item.Start := Start;
      Item.Matches.Clear;

      declare
         Prefix : constant String :=
                    Line (Line'First + Start .. Line'First + Cursor - 1);
      begin
         for Word of Words loop
            if Length (Word) >= Prefix'Length
              and then Slice (Word, 1, Prefix'Length) = Prefix
            then
               Item.Matches.Append (To_String (Word));
            end if;
         end loop;
      end;

      return Natural (Item.Matches.Length);
   end Complete;

   ------------------
   -- Disable_Echo --
   ------------------

   overriding procedure Disable_Echo (Item : in out Fake_Terminal) is
   begin
      Item.Echo := False;
   end Disable_Echo;

   --------------------------
   -- Disable_Line_Editing --
   --------------------------

   overriding procedure Disable_Line_Editing (Item : in out Fake_Terminal) is
   begin
      Item.Editing := False;
   end Disable_Line_Editing;

   -------------
   -- Discard --
   -------------

   overriding procedure Discard (Item : in out Fake_Interpreter) is
   begin
      Item.Discards := Item.Discards + 1;
      Item.In_Form := False;
   end Discard;

   ----------
   -- Draw --
   ----------

   procedure Draw
     (Item : in out Fake_Terminal;
      Ch   : Character)
   is
      Width : constant Positive := Positive (Item.Columns);

      procedure New_Line;
      --  Move to the start of the next row, scrolling at the last.

      --------------
      -- New_Line --
      --------------

      procedure New_Line is
      begin
         Item.Column := 0;
         Item.Wrap_Pending := False;
         if Item.Row = Screen_Rows - 1 then
            Item.Screen (0 .. Screen_Rows - 2) :=
              Item.Screen (1 .. Screen_Rows - 1);
            Item.Screen (Screen_Rows - 1) := (others => ' ');
         else
            Item.Row := Item.Row + 1;
         end if;
      end New_Line;

   begin
      case Character'Pos (Ch) is
         when 10 =>
            New_Line;
         when 8 =>
            if Item.Wrap_Pending then
               Item.Wrap_Pending := False;
            elsif Item.Column > 0 then
               Item.Column := Item.Column - 1;
            elsif Item.Row > 0 then
               Item.Row := Item.Row - 1;
               Item.Column := Width - 1;
            end if;
         when 13 =>
            Item.Column := 0;
            Item.Wrap_Pending := False;
         when 32 .. 126 =>
            if Item.Wrap_Pending then
               New_Line;
            end if;
            Item.Screen (Item.Row) (Item.Column + 1) := Ch;
            if Item.Column = Width - 1 then
               Item.Wrap_Pending := True;
            else
               Item.Column := Item.Column + 1;
            end if;
         when others =>
            null;
      end case;
   end Draw;

   -----------------
   -- Enable_Echo --
   -----------------

   overriding procedure Enable_Echo (Item : in out Fake_Terminal) is
   begin
      Item.Echo := True;
   end Enable_Echo;

   -------------------------
   -- Enable_Line_Editing --
   -------------------------

   overriding procedure Enable_Line_Editing (Item : in out Fake_Terminal) is
   begin
      Item.Editing := True;
   end Enable_Line_Editing;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Fake_Interpreter) is
   begin
      Item.Ended := True;
   end End_Of_Input;

   -------------
   -- Execute --
   -------------

   overriding function Execute
     (Item   : in out Fake_Interpreter;
      Line   : String;
      Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class)
      return Rose.Interfaces.Commands.Interpreter.Execute_Result
   is
      use Rose.Interfaces.Commands.Interpreter;
   begin
      Item.Executed.Append (Line);
      if Output in Fake_Terminal'Class then
         Item.Editing_At_Run := Fake_Terminal'Class (Output).Editing;
      end if;

      if Item.Ended or else Line = "quit" then
         return Finished;
      elsif Line = "more" then
         Item.In_Form := True;
         return More;
      elsif Line = "fail" then
         Item.In_Form := False;
         return Failed;
      elsif Line = "interrupt" then
         Item.In_Form := False;
         return Interrupted;
      end if;

      Item.In_Form := False;
      declare
         Text   : constant String := "ran " & Line & Character'Val (10);
         Buffer : Ada.Streams.Stream_Element_Array
           (1 .. Ada.Streams.Stream_Element_Offset (Text'Length));
      begin
         for I in Text'Range loop
            Buffer (Ada.Streams.Stream_Element_Offset (I - Text'First + 1))
              := Character'Pos (Text (I));
         end loop;
         Output.Write (Buffer);
      end;
      return Done;
   end Execute;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item    : in out Fake_Terminal;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word)
   is
   begin
      Columns := Item.Columns;
      Rows := 25;
   end Get_Size;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Fake_Terminal;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
   begin
      Buffer := (others => 0);
      Last := Buffer'First - 1;
   end Read;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Fake_Reader;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Count : constant Natural :=
                Natural'Min
                  (Natural'Min (Item.Chunk, Buffer'Length),
                   Length (Item.Text) - Item.Position);
   begin
      Buffer := (others => 0);
      Last := Buffer'First - 1;
      for I in 1 .. Count loop
         Last := Last + 1;
         Buffer (Last) :=
           Character'Pos (Element (Item.Text, Item.Position + I));
      end loop;
      Item.Position := Item.Position + Count;
   end Read;

   --------------
   -- Read_Key --
   --------------

   overriding procedure Read_Key
     (Item      : in out Fake_Terminal;
      Key       : out Rose.Words.Word;
      Modifiers : out Rose.Words.Word)
   is
   begin
      if Item.Editing then
         Item.Read_While_Edit := True;
      end if;

      if Item.Next_Key <= Item.Keys.Last_Index then
         declare
            Packed : constant Rose.Words.Word := Item.Keys (Item.Next_Key);
         begin
            Key := Rose.Keys.Key_Of (Packed);
            Modifiers := Rose.Keys.Modifiers_Of (Packed);
         end;
         Item.Next_Key := Item.Next_Key + 1;
      else
         Item.Played_Out := Item.Played_Out + 1;
         if Item.Played_Out > 6 then
            raise Program_Error with "the editor didn't stop";
         end if;
         Key := (if Item.Played_Out mod 2 = 1 then 3 else 4);
         Modifiers := 0;
      end if;
   end Read_Key;

   ----------------
   -- Screen_Row --
   ----------------

   function Screen_Row
     (Item : Fake_Terminal;
      Row  : Natural)
      return String
   is
   begin
      return Ada.Strings.Fixed.Trim
        (Item.Screen (Row) (1 .. Natural (Item.Columns)),
         Ada.Strings.Right);
   end Screen_Row;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Fake_Terminal;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
   begin
      for Element of Buffer loop
         Append (Item.Output, Character'Val (Element));
         Draw (Item, Character'Val (Element));
      end loop;
   end Write;

end Line_Editor_Fakes;
