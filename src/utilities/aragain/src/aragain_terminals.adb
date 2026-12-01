with Ada.Streams;

with Rose.Keys;
with Rose.Words;

package body Aragain_Terminals is

   use type Rose.Words.Word;
   use type Z_Machine.IO.Window_Number;

   Backspace : constant Rose.Words.Word := 8;
   Line_Feed : constant Rose.Words.Word := 10;
   Return_CR : constant Rose.Words.Word := 13;
   Del       : constant Rose.Words.Word := 127;
   --  Return is a line feed (Rose.Keys); a carriage return is taken as
   --  one too.

   procedure Draw_Status (Item : in out Terminal_Screen);
   --  Draw the status line, if there is one yet.

   procedure Draw_Top (Item : in out Terminal_Screen);
   --  Draw the status line and the upper window, after a scroll.

   procedure Flush_Word (Item : in out Terminal_Screen);
   --  Write the held word in the lower window, on a new line if it
   --  doesn't fit on this one. A word longer than a line is split.

   function Image (Value : Integer) return String;
   --  Value in decimal, without a leading space.

   function Lower_Height (Item : Terminal_Screen) return Positive;
   --  The number of rows in the lower window.

   procedure Move
     (Item   : in out Terminal_Screen;
      Column : Natural;
      Row    : Natural);
   --  Move the terminal's cursor.

   procedure New_Line (Item : in out Terminal_Screen);
   --  Start a new line in the lower window, scrolling if it is on the
   --  bottom row, and stopping with [MORE] when a screen of lines has
   --  gone by since the last command.

   procedure Put_Text
     (Item : in out Terminal_Screen;
      Text : String);
   --  Write Text at the terminal's cursor.

   function Text_Width (Item : Terminal_Screen) return Positive;
   --  The columns that text is written in: all but the last.

   -----------------
   -- Draw_Status --
   -----------------

   procedure Draw_Status (Item : in out Terminal_Screen) is
   begin
      if Item.Has_Status then
         Move (Item, 0, 0);
         Item.Console.Set_Attributes (Bold => False, Reverse_Video => True);
         Put_Text (Item, Item.Status (1 .. Item.Columns));
         Item.Console.Set_Attributes
           (Bold => False, Reverse_Video => False);
      end if;
   end Draw_Status;

   --------------
   -- Draw_Top --
   --------------

   procedure Draw_Top (Item : in out Terminal_Screen) is
   begin
      Draw_Status (Item);
      for I in 1 .. Item.Upper_Count loop
         Move (Item, 0, I);
         Put_Text (Item, Item.Upper (I) (1 .. Text_Width (Item)));
      end loop;
   end Draw_Top;

   ------------
   -- Finish --
   ------------

   procedure Finish (Item : in out Terminal_Screen) is
   begin
      Flush_Word (Item);
      Item.Lines_Shown := 0;
      if Item.Column > 0 then
         New_Line (Item);
      end if;
      Move (Item, Item.Column, Item.Row);
      Item.Console.Enable_Line_Editing;
   end Finish;

   ----------------
   -- Flush_Word --
   ----------------

   procedure Flush_Word (Item : in out Terminal_Screen) is
      Start : Positive := 1;
      Room  : Natural;
   begin
      while Start <= Item.Word_Length loop
         Room := Text_Width (Item) - Item.Column;
         if Item.Word_Length - Start + 1 <= Room then
            Move (Item, Item.Column, Item.Row);
            Put_Text (Item, Item.Word (Start .. Item.Word_Length));
            Item.Column := Item.Column + Item.Word_Length - Start + 1;
            Start := Item.Word_Length + 1;
         elsif Item.Column > 0 then
            New_Line (Item);
         else
            Move (Item, Item.Column, Item.Row);
            Put_Text (Item, Item.Word (Start .. Start + Room - 1));
            Start := Start + Room;
            New_Line (Item);
         end if;
      end loop;
      Item.Word_Length := 0;
   end Flush_Word;

   -----------
   -- Image --
   -----------

   function Image (Value : Integer) return String is
      Result : constant String := Integer'Image (Value);
   begin
      return (if Value < 0 then Result
              else Result (Result'First + 1 .. Result'Last));
   end Image;

   ------------------
   -- Lower_Height --
   ------------------

   function Lower_Height (Item : Terminal_Screen) return Positive
   is (Positive'Max (Item.Rows - 1 - Item.Upper_Count, 1));

   ----------
   -- Move --
   ----------

   procedure Move
     (Item   : in out Terminal_Screen;
      Column : Natural;
      Row    : Natural)
   is
   begin
      Item.Console.Move_Cursor
        (Rose.Words.Word (Column), Rose.Words.Word (Row));
   end Move;

   --------------
   -- New_Line --
   --------------

   procedure New_Line (Item : in out Terminal_Screen) is
   begin
      Item.Column := 0;
      if Item.Row + 1 < Item.Rows then
         Item.Row := Item.Row + 1;
      else
         Item.Console.Scroll (1);
         Draw_Top (Item);
      end if;

      Item.Lines_Shown := Item.Lines_Shown + 1;
      if Item.Lines_Shown >= Lower_Height (Item) - 1 then
         declare
            Key, Modifiers : Rose.Words.Word;
         begin
            Move (Item, 0, Item.Row);
            Put_Text (Item, "[MORE]");
            Item.Console.Read_Key (Key, Modifiers);
            Move (Item, 0, Item.Row);
            Item.Console.Clear_To_End_Of_Line;
         end;
         Item.Lines_Shown := 0;
      end if;
   end New_Line;

   -------------------
   -- Put_Character --
   -------------------

   overriding procedure Put_Character
     (Item : in out Terminal_Screen;
      Code : Z_Machine.ZSCII)
   is
      Ch : constant Character :=
             (if Code in 32 .. 126 then Character'Val (Code) else '?');
   begin
      if Item.Window = 1 then
         if Code = 13 then
            Item.Upper_Row := Item.Upper_Row + 1;
            Item.Upper_Column := 0;
         elsif Item.Upper_Row < Item.Upper_Count
           and then Item.Upper_Column < Text_Width (Item)
         then
            Item.Upper_Column := Item.Upper_Column + 1;
            Item.Upper (Item.Upper_Row + 1) (Item.Upper_Column) := Ch;
            Move (Item, Item.Upper_Column - 1, Item.Upper_Row + 1);
            Put_Text (Item, (1 => Ch));
         end if;

      elsif Code = 13 then
         Flush_Word (Item);
         New_Line (Item);

      elsif Code = 32 then
         Flush_Word (Item);
         if Item.Column < Text_Width (Item) then
            Move (Item, Item.Column, Item.Row);
            Put_Text (Item, " ");
            Item.Column := Item.Column + 1;
         end if;

      else
         if Item.Word_Length = Item.Word'Last then
            Flush_Word (Item);
         end if;
         Item.Word_Length := Item.Word_Length + 1;
         Item.Word (Item.Word_Length) := Ch;
      end if;
   end Put_Character;

   --------------
   -- Put_Text --
   --------------

   procedure Put_Text
     (Item : in out Terminal_Screen;
      Text : String)
   is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. Text'Length)
        with Import, Address => Text'Address;
   begin
      if Text'Length > 0 then
         Item.Console.Write (Buffer);
      end if;
   end Put_Text;

   ---------------
   -- Read_Line --
   ---------------

   overriding procedure Read_Line
     (Item : in out Terminal_Screen;
      Text : out String;
      Last : out Natural)
   is
      Key, Modifiers : Rose.Words.Word;
   begin
      Flush_Word (Item);
      Last := Text'First - 1;

      --  The cursor is put back before each key is echoed, as well as
      --  before each is read: another process can write to the console
      --  while aragain waits for a key, which moves its cursor.

      loop
         Move (Item, Item.Column, Item.Row);
         Item.Console.Read_Key (Key, Modifiers);

         if (Modifiers and Rose.Keys.Alt) /= 0 then
            null;
         elsif Key = Line_Feed or else Key = Return_CR then
            exit;
         elsif Key = Backspace or else Key = Del
           or else Key = Rose.Keys.Delete
         then
            if Last >= Text'First then
               Last := Last - 1;
               Item.Column := Item.Column - 1;
               Move (Item, Item.Column, Item.Row);
               Put_Text (Item, " ");
            end if;
         elsif Key in 32 .. 126
           and then Last < Text'Last
           and then Item.Column < Text_Width (Item)
         then
            Last := Last + 1;
            Text (Last) := Character'Val (Natural (Key));
            Move (Item, Item.Column, Item.Row);
            Put_Text (Item, (1 => Text (Last)));
            Item.Column := Item.Column + 1;
         end if;
      end loop;

      Item.Lines_Shown := 0;
      New_Line (Item);
      Item.Lines_Shown := 0;
   end Read_Line;

   ----------------
   -- Set_Window --
   ----------------

   overriding procedure Set_Window
     (Item   : in out Terminal_Screen;
      Window : Z_Machine.IO.Window_Number)
   is
   begin
      if Item.Window = 0 then
         Flush_Word (Item);
      end if;
      Item.Window := Window;
      if Window = 1 then
         Item.Upper_Row := 0;
         Item.Upper_Column := 0;
      end if;
   end Set_Window;

   -----------------
   -- Show_Status --
   -----------------

   overriding procedure Show_Status
     (Item     : in out Terminal_Screen;
      Location : String;
      Kind     : Z_Machine.IO.Status_Kind;
      First    : Integer;
      Second   : Integer)
   is
      use all type Z_Machine.IO.Status_Kind;
      Left  : constant String := " " & Location;
      Right : constant String :=
                (case Kind is
                    when Score_And_Moves =>
                      "Score: " & Image (First)
                      & "  Moves: " & Image (Second),
                    when Hours_And_Minutes =>
                      "Time: " & Image (First) & ":"
                      & (if Second in 0 .. 9 then "0" else "")
                      & Image (Second))
                & " ";
      Width : constant Positive := Item.Columns;
   begin
      Item.Status := (others => ' ');
      for I in Left'Range loop
         exit when I - Left'First + 1 > Width;
         Item.Status (I - Left'First + 1) := Left (I);
      end loop;
      if Left'Length + Right'Length < Width then
         Item.Status (Width - Right'Length + 1 .. Width) := Right;
      end if;
      Item.Has_Status := True;
      Draw_Status (Item);
   end Show_Status;

   ------------------
   -- Split_Window --
   ------------------

   overriding procedure Split_Window
     (Item  : in out Terminal_Screen;
      Lines : Natural)
   is
   begin
      if Item.Window = 0 then
         Flush_Word (Item);
      end if;
      Item.Upper_Count :=
        Natural'Min (Lines, Natural'Min (Item.Rows - 2, Max_Upper));
      Item.Upper := (others => (others => ' '));
      Item.Upper_Row := 0;
      Item.Upper_Column := 0;
      for I in 1 .. Item.Upper_Count loop
         Move (Item, 0, I);
         Item.Console.Clear_To_End_Of_Line;
      end loop;
   end Split_Window;

   -----------
   -- Start --
   -----------

   procedure Start (Item : in out Terminal_Screen) is
      Columns, Rows : Rose.Words.Word;
   begin
      Item.Console.Disable_Line_Editing;
      Item.Console.Clear;
      Item.Console.Get_Size (Columns, Rows);
      Item.Columns :=
        Positive'Max (Natural'Min (Natural (Columns), Max_Columns), 20);
      Item.Rows := Positive'Max (Natural (Rows), 4);
      Item.Row := Item.Rows - 1;
      Item.Column := 0;
      Move (Item, Item.Column, Item.Row);
   end Start;

   ----------------
   -- Text_Width --
   ----------------

   function Text_Width (Item : Terminal_Screen) return Positive
   is (Item.Columns - 1);

end Aragain_Terminals;
