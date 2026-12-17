with Rose.Words;

package Rose.Line_Editors.Lines is

   --  A line being edited (#1675): its text, in UTF-8, and a cursor
   --  between two of its characters. The terminal front end edits its
   --  line with it, and draws each change itself; Rose.UI's text fields
   --  (ADR 0066, section 6) edit their values with it, and draw the
   --  whole field. Command_Of turns a key into an edit, so that a key
   --  edits a line in the same way in both.
   --
   --  Positions count bytes: the cursor is after Text (1 .. Cursor). Each
   --  edit leaves it at the start of a character, and takes or puts
   --  whole characters.

   type Line_Buffer (Capacity : Natural) is private;
   --  Empty, with room for Capacity bytes.

   function Text (Line : Line_Buffer) return String;
   --  The line, indexed from 1.

   function Length (Line : Line_Buffer) return Natural;
   --  The line's length in bytes.

   function Cursor (Line : Line_Buffer) return Natural;
   --  The number of bytes before the cursor.

   procedure Clear (Line : in out Line_Buffer);
   --  Make the line empty.

   procedure Set
     (Line   : in out Line_Buffer;
      Text   : String;
      Cursor : Natural);
   --  Make the line Text, cut short before the first character that
   --  doesn't fit, with the cursor after Text (Cursor), or at the end if
   --  that is past it.

   procedure Insert
     (Line : in out Line_Buffer;
      Text : String);
   --  Insert as many of Text's characters as fit at the cursor, and leave
   --  the cursor after them.

   procedure Delete
     (Line  : in out Line_Buffer;
      From  : Natural;
      Count : Natural)
     with Pre => From + Count <= Length (Line);
   --  Delete the Count bytes after From, and leave the cursor at From.

   procedure Move_To
     (Line     : in out Line_Buffer;
      Position : Natural)
     with Pre => Position <= Length (Line);
   --  Put the cursor after Text (Position).

   function Previous
     (Line     : Line_Buffer;
      Position : Natural)
      return Natural;
   --  Where the character before Position starts, or 0 at the start.

   function Next
     (Line     : Line_Buffer;
      Position : Natural)
      return Natural;
   --  Where the character after Position ends, or the end of the line.

   function Word_Start (Line : Line_Buffer) return Natural;
   --  Where the word before the cursor starts, for Ctrl-W: after the
   --  last space before it, skipping the spaces just before the cursor.

   type Command is
     (No_Command, Insert_Character, Move_Left, Move_Right, Move_Home,
      Move_End, Delete_Back, Delete_Forward, Delete_To_Start, Delete_Word,
      Accept_Line);
   --  What a key does to a line:
   --
   --    Insert_Character  a character that prints, typed without Control
   --                      or Alt: it goes in at the cursor
   --    Move_Left         Left: back a character
   --    Move_Right        Right: forward a character
   --    Move_Home         Home or Ctrl-A: to the start
   --    Move_End          End or Ctrl-E: to the end
   --    Delete_Back       Backspace, or DEL, which some terminals send for
   --                      it: the character before the cursor
   --    Delete_Forward    Delete: the character after the cursor
   --    Delete_To_Start   Ctrl-U: from the start to the cursor
   --    Delete_Word       Ctrl-W: the word before the cursor
   --    Accept_Line       Return: the line is finished
   --
   --  Any other key, and any key typed with Alt, is No_Command.

   function Command_Of
     (Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
      return Command;
   --  What Key, typed with Modifiers (Rose.Keys), does to a line.

   procedure Apply
     (Line : in out Line_Buffer;
      Edit : Command;
      Key  : Rose.Words.Word);
   --  Do Edit to Line. Insert_Character inserts Key, a code point, in
   --  UTF-8. Accept_Line and No_Command change nothing.

private

   type Line_Buffer (Capacity : Natural) is
      record
         Data       : String (1 .. Capacity);
         Last       : Natural := 0;
         Cursor_Pos : Natural := 0;
      end record;
   --  The line is Data (1 .. Last), and the cursor after
   --  Data (Cursor_Pos).

   function Text (Line : Line_Buffer) return String
   is (Line.Data (1 .. Line.Last));

   function Length (Line : Line_Buffer) return Natural
   is (Line.Last);

   function Cursor (Line : Line_Buffer) return Natural
   is (Line.Cursor_Pos);

end Rose.Line_Editors.Lines;
