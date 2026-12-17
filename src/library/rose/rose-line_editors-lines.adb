with Rose.Keys;

package body Rose.Line_Editors.Lines is

   use type Rose.Words.Word;

   Ctrl_A          : constant Rose.Words.Word := 1;
   Ctrl_E          : constant Rose.Words.Word := 5;
   Backspace       : constant Rose.Words.Word := 8;
   Line_Feed       : constant Rose.Words.Word := 10;
   Carriage_Return : constant Rose.Words.Word := 13;
   Ctrl_U          : constant Rose.Words.Word := 21;
   Ctrl_W          : constant Rose.Words.Word := 23;
   DEL             : constant Rose.Words.Word := 127;

   function Encode (Code : Rose.Words.Word) return String;
   --  The code point Code in UTF-8.

   function Is_Continuation (Item : Character) return Boolean
   is (Character'Pos (Item) in 16#80# .. 16#BF#);
   --  A byte that continues a character, rather than starting one.

   function Whole (Text : String; Room : Natural) return Natural;
   --  How many of Text's bytes, at most Room, end on a character's end.

   -----------
   -- Apply --
   -----------

   procedure Apply
     (Line : in out Line_Buffer;
      Edit : Command;
      Key  : Rose.Words.Word)
   is
      At_Cursor : constant Natural := Line.Cursor_Pos;
   begin
      case Edit is
         when No_Command | Accept_Line =>
            null;
         when Insert_Character =>
            Insert (Line, Encode (Key));
         when Move_Left =>
            Move_To (Line, Previous (Line, At_Cursor));
         when Move_Right =>
            Move_To (Line, Next (Line, At_Cursor));
         when Move_Home =>
            Move_To (Line, 0);
         when Move_End =>
            Move_To (Line, Line.Last);
         when Delete_Back =>
            declare
               Start : constant Natural := Previous (Line, At_Cursor);
            begin
               Delete (Line, Start, At_Cursor - Start);
            end;
         when Delete_Forward =>
            Delete (Line, At_Cursor, Next (Line, At_Cursor) - At_Cursor);
         when Delete_To_Start =>
            Delete (Line, 0, At_Cursor);
         when Delete_Word =>
            declare
               Start : constant Natural := Word_Start (Line);
            begin
               Delete (Line, Start, At_Cursor - Start);
            end;
      end case;
   end Apply;

   -----------
   -- Clear --
   -----------

   procedure Clear (Line : in out Line_Buffer) is
   begin
      Line.Last := 0;
      Line.Cursor_Pos := 0;
   end Clear;

   ----------------
   -- Command_Of --
   ----------------

   function Command_Of
     (Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
      return Command
   is
   begin
      if (Modifiers and Rose.Keys.Alt) /= 0
        or else Key > Rose.Keys.Key_Code'Last
      then
         return No_Command;
      elsif Key = Rose.Keys.Left then
         return Move_Left;
      elsif Key = Rose.Keys.Right then
         return Move_Right;
      elsif Key = Rose.Keys.Home or else Key = Ctrl_A then
         return Move_Home;
      elsif Key = Rose.Keys.End_Key or else Key = Ctrl_E then
         return Move_End;
      elsif Key = Rose.Keys.Delete then
         return Delete_Forward;
      elsif Rose.Keys.Is_Named (Key) then
         return No_Command;
      elsif Key = Line_Feed or else Key = Carriage_Return then
         return Accept_Line;
      elsif Key = Backspace or else Key = DEL then
         return Delete_Back;
      elsif Key = Ctrl_U then
         return Delete_To_Start;
      elsif Key = Ctrl_W then
         return Delete_Word;
      elsif Key < 32 or else Key in 16#80# .. 16#9F#
        or else Key in 16#D800# .. 16#DFFF#
        or else Key > Rose.Keys.Last_Code_Point
        or else (Modifiers and Rose.Keys.Control) /= 0
      then
         return No_Command;
      else
         return Insert_Character;
      end if;
   end Command_Of;

   ------------
   -- Delete --
   ------------

   procedure Delete
     (Line  : in out Line_Buffer;
      From  : Natural;
      Count : Natural)
   is
   begin
      Line.Data (From + 1 .. Line.Last - Count) :=
        Line.Data (From + Count + 1 .. Line.Last);
      Line.Last := Line.Last - Count;
      Line.Cursor_Pos := From;
   end Delete;

   ------------
   -- Encode --
   ------------

   function Encode (Code : Rose.Words.Word) return String is

      function Byte (Value : Rose.Words.Word) return Character
      is (Character'Val (Value));

   begin
      if Code < 16#80# then
         return (1 => Byte (Code));
      elsif Code < 16#800# then
         return (Byte (16#C0# + Code / 2 ** 6),
                 Byte (16#80# + Code mod 2 ** 6));
      elsif Code < 16#1_0000# then
         return (Byte (16#E0# + Code / 2 ** 12),
                 Byte (16#80# + Code / 2 ** 6 mod 2 ** 6),
                 Byte (16#80# + Code mod 2 ** 6));
      else
         return (Byte (16#F0# + Code / 2 ** 18),
                 Byte (16#80# + Code / 2 ** 12 mod 2 ** 6),
                 Byte (16#80# + Code / 2 ** 6 mod 2 ** 6),
                 Byte (16#80# + Code mod 2 ** 6));
      end if;
   end Encode;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Line : in out Line_Buffer;
      Text : String)
   is
      Count     : constant Natural :=
        Whole (Text, Line.Capacity - Line.Last);
      At_Cursor : constant Natural := Line.Cursor_Pos;
   begin
      if Count = 0 then
         return;
      end if;

      Line.Data (At_Cursor + Count + 1 .. Line.Last + Count) :=
        Line.Data (At_Cursor + 1 .. Line.Last);
      Line.Data (At_Cursor + 1 .. At_Cursor + Count) :=
        Text (Text'First .. Text'First + Count - 1);
      Line.Last := Line.Last + Count;
      Line.Cursor_Pos := At_Cursor + Count;
   end Insert;

   -------------
   -- Move_To --
   -------------

   procedure Move_To
     (Line     : in out Line_Buffer;
      Position : Natural)
   is
   begin
      Line.Cursor_Pos := Position;
   end Move_To;

   ----------
   -- Next --
   ----------

   function Next
     (Line     : Line_Buffer;
      Position : Natural)
      return Natural
   is
      Result : Natural := Position;
   begin
      if Result >= Line.Last then
         return Line.Last;
      end if;

      Result := Result + 1;
      while Result < Line.Last
        and then Is_Continuation (Line.Data (Result + 1))
      loop
         Result := Result + 1;
      end loop;
      return Result;
   end Next;

   --------------
   -- Previous --
   --------------

   function Previous
     (Line     : Line_Buffer;
      Position : Natural)
      return Natural
   is
      Result : Natural := Natural'Min (Position, Line.Last);
   begin
      if Result = 0 then
         return 0;
      end if;

      Result := Result - 1;
      while Result > 0 and then Is_Continuation (Line.Data (Result + 1))
      loop
         Result := Result - 1;
      end loop;
      return Result;
   end Previous;

   ---------
   -- Set --
   ---------

   procedure Set
     (Line   : in out Line_Buffer;
      Text   : String;
      Cursor : Natural)
   is
      Count : constant Natural := Whole (Text, Line.Capacity);
   begin
      Line.Data (1 .. Count) := Text (Text'First .. Text'First + Count - 1);
      Line.Last := Count;
      Line.Cursor_Pos := Natural'Min (Cursor, Count);
   end Set;

   -----------
   -- Whole --
   -----------

   function Whole (Text : String; Room : Natural) return Natural is
      Count : Natural := Natural'Min (Text'Length, Room);
   begin
      if Count = Text'Length then
         return Count;
      end if;

      --  Cut before the character that the byte after Count is part of.

      while Count > 0
        and then Is_Continuation (Text (Text'First + Count))
      loop
         Count := Count - 1;
      end loop;
      return Count;
   end Whole;

   ----------------
   -- Word_Start --
   ----------------

   function Word_Start (Line : Line_Buffer) return Natural is
      Last : Natural := Line.Cursor_Pos;
   begin
      while Last > 0 and then Line.Data (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      while Last > 0 and then Line.Data (Last) /= ' ' loop
         Last := Last - 1;
      end loop;
      return Last;
   end Word_Start;

end Rose.Line_Editors.Lines;
