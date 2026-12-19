package body Text_Console.Cells is

   use type Rose.UTF_8.Code_Point;

   type Cell is
      record
         Code          : Rose.UTF_8.Code_Point := 32;
         Bold          : Boolean := False;
         Reverse_Video : Boolean := False;
      end record
     with Size => 32;
   --  A code point and its attributes in a word, so that a cell takes
   --  no more room than when it held a Character (#742).

   for Cell use
      record
         Code          at 0 range 0 .. 20;
         Bold          at 0 range 21 .. 21;
         Reverse_Video at 0 range 22 .. 22;
      end record;

   function To_Cell
     (Code      : Rose.UTF_8.Code_Point;
      Attribute : Attributes)
      return Cell
   is ((Code, Attribute.Bold, Attribute.Reverse_Video));

   Blank : constant Cell := (32, False, False);

   Grid : array (0 .. Max_Rows - 1, 0 .. Max_Columns - 1) of Cell :=
            (others => (others => Blank));

   Num_Columns : Positive := Max_Columns;
   Num_Rows    : Positive := Max_Rows;
   Line        : Natural := 0;
   Column      : Natural := 0;

   Wrap_Pending : Boolean := False;
   --  The last character written was in the last column, and the cursor
   --  is still on it: the next character starts a new line first.

   Current : Attributes := Plain;
   --  The attributes of what is written.

   Decoder : Rose.UTF_8.Decoder;
   --  Where Put is in the UTF-8 it is given.

   function Row_Bytes return Ada.Streams.Stream_Element_Offset
   is (Ada.Streams.Stream_Element_Offset (Num_Columns * Cell'Size / 8));
   --  The bytes of a row's cells in the state, which are the grid's.

   procedure Draw_Cell (Column, Row : Natural);
   --  Draw the cell from the grid.

   procedure Finish;
   --  Show the cursor, and flush what was drawn.

   procedure New_Line;
   --  Move to the start of the next line, scrolling if it is past the
   --  last row.

   procedure Put_Code (Code : Rose.UTF_8.Code_Point);
   --  Draw Code, or act on it if it is a control character.

   ------------------
   -- Clear_Screen --
   ------------------

   procedure Clear_Screen is
   begin
      Grid := (others => (others => Blank));
      Clear;
      Line := 0;
      Column := 0;
      Wrap_Pending := False;
      Finish;
   end Clear_Screen;

   --------------------------
   -- Clear_To_End_Of_Line --
   --------------------------

   procedure Clear_To_End_Of_Line is
   begin
      for C in Column .. Num_Columns - 1 loop
         Grid (Line, C) := Blank;
         Draw_Cell (C, Line);
      end loop;
      Finish;
   end Clear_To_End_Of_Line;

   -------------
   -- Columns --
   -------------

   function Columns return Positive is (Num_Columns);

   ---------------
   -- Draw_Cell --
   ---------------

   procedure Draw_Cell (Column, Row : Natural) is
      Item : constant Cell := Grid (Row, Column);
   begin
      Draw (Column, Row, Item.Code,
            (Bold => Item.Bold, Reverse_Video => Item.Reverse_Video));
   end Draw_Cell;

   ------------
   -- Finish --
   ------------

   procedure Finish is
   begin
      Show_Cursor (Column, Line);
      Flush;
   end Finish;

   -----------
   -- Go_To --
   -----------

   procedure Go_To (Column, Row : Natural) is
   begin
      Move_Cursor (Column, Row);
      Finish;
   end Go_To;

   ----------
   -- Load --
   ----------

   procedure Load
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point)
   is
   begin
      if Column < Num_Columns and then Row < Num_Rows then
         Grid (Row, Column) := To_Cell (Code, Plain);
      end if;
   end Load;

   -----------------
   -- Move_Cursor --
   -----------------

   procedure Move_Cursor (Column, Row : Natural) is
   begin
      Cells.Column := Natural'Min (Column, Num_Columns - 1);
      Line := Natural'Min (Row, Num_Rows - 1);
      Wrap_Pending := False;
   end Move_Cursor;

   --------------
   -- New_Line --
   --------------

   procedure New_Line is
   begin
      Line := Line + 1;
      Column := 0;
      Wrap_Pending := False;

      if Line >= Num_Rows then
         declare
            Lines : constant Positive := Line - Num_Rows + 1;
         begin
            for Row in 0 .. Num_Rows - 1 loop
               for C in 0 .. Num_Columns - 1 loop
                  Grid (Row, C) :=
                    (if Row + Lines < Num_Rows
                     then Grid (Row + Lines, C)
                     else Blank);
               end loop;
            end loop;
            Line := Num_Rows - 1;
            Scroll (Lines);
         end;
      end if;
   end New_Line;

   -------------
   -- Operate --
   -------------

   procedure Operate (Operation : Screen_Operation) is
   begin
      case Operation.Kind is
         when Move_Cursor =>
            Go_To (Operation.Column, Operation.Row);
         when Clear =>
            Clear_Screen;
         when Clear_To_End_Of_Line =>
            Clear_To_End_Of_Line;
         when Scroll =>
            Scroll_Lines (Operation.Lines);
         when Set_Attributes =>
            Set_Attributes (Operation.Attribute);
      end case;
   end Operate;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      for Ch of Text loop
         declare
            First, Second : Rose.UTF_8.Code_Point;
            Count         : Rose.UTF_8.Output_Count;
         begin
            Rose.UTF_8.Feed (Decoder, Ch, First, Second, Count);
            if Count >= 1 then
               Put_Code (First);
            end if;
            if Count = 2 then
               Put_Code (Second);
            end if;
         end;
      end loop;

      Finish;
   end Put;

   --------------
   -- Put_Code --
   --------------

   procedure Put_Code (Code : Rose.UTF_8.Code_Point) is
   begin
      if Code = 10 then
         New_Line;
      elsif Code = 8 then

         --  Backspace moves the cursor back without erasing, and to the
         --  end of the line above from the start of a line, so that a
         --  line that wrapped can be erased (#397). After a character in
         --  the last column, the cursor is still on it.

         if Wrap_Pending then
            Wrap_Pending := False;
         elsif Column > 0 then
            Column := Column - 1;
         elsif Line > 0 then
            Line := Line - 1;
            Column := Num_Columns - 1;
         end if;
      elsif Code = 9 then
         if Wrap_Pending then
            New_Line;
         end if;
         Column := (Column / 8 + 1) * 8;
         if Column >= Num_Columns then
            New_Line;
         end if;
      elsif Code = 13 then
         Column := 0;
         Wrap_Pending := False;
      elsif Code < 32 or else Code in 127 .. 159 then

         --  Other control characters, including escape and the C1
         --  controls, draw nothing.

         null;
      else
         if Wrap_Pending then
            New_Line;
         end if;

         Grid (Line, Column) := To_Cell (Code, Current);
         Draw_Cell (Column, Line);

         if Column = Num_Columns - 1 then
            Wrap_Pending := True;
         else
            Column := Column + 1;
         end if;
      end if;
   end Put_Code;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
      use type Ada.Streams.Stream_Element_Offset;
      Columns : constant Positive := Positive'Input (Stream);
      Rows    : constant Positive := Positive'Input (Stream);
   begin
      if Columns > Max_Columns or else Rows > Max_Rows then
         raise Constraint_Error with "the cells are larger than the console's";
      end if;

      Num_Columns := Columns;
      Num_Rows := Rows;
      Natural'Read (Stream, Line);
      Natural'Read (Stream, Column);
      Boolean'Read (Stream, Wrap_Pending);
      Attributes'Read (Stream, Current);

      if Line >= Num_Rows or else Column >= Num_Columns then
         raise Constraint_Error with "the cursor is off the cells";
      end if;

      for Row in 0 .. Num_Rows - 1 loop
         declare
            Bytes : Ada.Streams.Stream_Element_Array (1 .. Row_Bytes)
              with Import, Address => Grid (Row, 0)'Address;
            First : Ada.Streams.Stream_Element_Offset := Bytes'First;
            Last  : Ada.Streams.Stream_Element_Offset;
         begin

            --  A stream from another process can give a row in parts.

            while First <= Bytes'Last loop
               Ada.Streams.Read
                 (Stream.all, Bytes (First .. Bytes'Last), Last);
               if Last < First then
                  raise Constraint_Error with "the cells are cut short";
               end if;
               First := Last + 1;
            end loop;
         end;
      end loop;
   end Read_State;

   ------------
   -- Redraw --
   ------------

   procedure Redraw is
   begin
      for Row in 0 .. Num_Rows - 1 loop
         for C in 0 .. Num_Columns - 1 loop
            Draw_Cell (C, Row);
         end loop;
      end loop;
      Finish;
   end Redraw;

   ------------
   -- Resize --
   ------------

   procedure Resize
     (Columns : Positive;
      Rows    : Positive)
   is
      Shift : constant Natural :=
                (if Line >= Rows then Line - Rows + 1 else 0);
   begin

      --  Row R takes row R + Shift. Going down the rows reads each one
      --  before it is written.

      for Row in Grid'Range (1) loop
         for C in Grid'Range (2) loop
            Grid (Row, C) :=
              (if Row < Rows and then C < Columns
                 and then Row + Shift < Num_Rows and then C < Num_Columns
               then Grid (Row + Shift, C)
               else Blank);
         end loop;
      end loop;

      Num_Columns := Columns;
      Num_Rows := Rows;
      Line := Line - Shift;
      Column := Natural'Min (Column, Columns - 1);
      Wrap_Pending := False;
   end Resize;

   ----------
   -- Rows --
   ----------

   function Rows return Positive is (Num_Rows);

   ------------------
   -- Scroll_Lines --
   ------------------

   procedure Scroll_Lines (Lines : Integer) is
   begin
      if Lines > 0 then
         declare
            Count : constant Positive := Natural'Min (Lines, Num_Rows);
         begin
            for Row in 0 .. Num_Rows - 1 loop
               for C in 0 .. Num_Columns - 1 loop
                  Grid (Row, C) :=
                    (if Row + Count < Num_Rows
                     then Grid (Row + Count, C)
                     else Blank);
               end loop;
            end loop;
            Scroll (Count);
         end;
         Finish;
      elsif Lines < 0 then

         --  The drawing can only scroll up, so scrolling down draws every
         --  cell again.

         declare
            Count : constant Positive :=
                      (if Lines < -Num_Rows then Num_Rows else -Lines);
         begin
            for Row in reverse 0 .. Num_Rows - 1 loop
               for C in 0 .. Num_Columns - 1 loop
                  Grid (Row, C) :=
                    (if Row >= Count
                     then Grid (Row - Count, C)
                     else Blank);
               end loop;
            end loop;
         end;
         Redraw;
      end if;
   end Scroll_Lines;

   --------------------
   -- Set_Attributes --
   --------------------

   procedure Set_Attributes (Attribute : Attributes) is
   begin
      Current := Attribute;
   end Set_Attributes;

   --------------
   -- Set_Size --
   --------------

   procedure Set_Size
     (Columns : Positive;
      Rows    : Positive)
   is
   begin
      Num_Columns := Columns;
      Num_Rows := Rows;
      Grid := (others => (others => Blank));
      Line := 0;
      Column := 0;
      Wrap_Pending := False;
   end Set_Size;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Positive'Write (Stream, Num_Columns);
      Positive'Write (Stream, Num_Rows);
      Natural'Write (Stream, Line);
      Natural'Write (Stream, Column);
      Boolean'Write (Stream, Wrap_Pending);
      Attributes'Write (Stream, Current);

      --  Each row's cells are words, next to each other in the grid.

      for Row in 0 .. Num_Rows - 1 loop
         declare
            Bytes : Ada.Streams.Stream_Element_Array (1 .. Row_Bytes)
              with Import, Address => Grid (Row, 0)'Address;
         begin
            Ada.Streams.Write (Stream.all, Bytes);
         end;
      end loop;
   end Write_State;

end Text_Console.Cells;
