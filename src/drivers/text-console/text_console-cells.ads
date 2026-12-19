with Ada.Streams;

with Rose.UTF_8;

generic
   Max_Columns : Positive;
   Max_Rows    : Positive;

   with procedure Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes);
   --  Draw the character Code in its cell.

   with procedure Scroll (Lines : Positive);
   --  Move every row up by Lines, and blank the rows left at the bottom.

   with procedure Clear;
   --  Blank every cell.

   with procedure Show_Cursor (Column, Row : Natural);
   --  The cursor is now at Column, Row.

   with procedure Flush;
   --  A Put or a Redraw has finished: show what it drew, if the screen
   --  doesn't show it already.

package Text_Console.Cells is

   --  The console's screen as cells of characters (ADR 0005, #653): what
   --  is on it, how each cell is drawn, and where the cursor is. The
   --  generic's procedures draw it, on the VGA text page or a surface. It
   --  is all in the process's memory, so a checkpoint holds the screen,
   --  and Redraw puts it back.
   --
   --  A cell holds a code point (#742): what is written is UTF-8, and is
   --  decoded as it is written.
   --
   --  Columns and rows are counted from 0, from the top left.

   procedure Set_Size
     (Columns : Positive;
      Rows    : Positive)
     with Pre => Columns <= Max_Columns and then Rows <= Max_Rows;
   --  Blank every cell, and put the cursor at the top left. Nothing is
   --  drawn.

   procedure Resize
     (Columns : Positive;
      Rows    : Positive)
     with Pre => Columns <= Max_Columns and then Rows <= Max_Rows;
   --  Change the size, and keep the cells that fit (#655). If the
   --  cursor's row would be past the last row, the rows move up until it
   --  is the last, as if the screen had scrolled. Cells that weren't on
   --  the screen before are blank. Nothing is drawn: Redraw does that.

   function Columns return Positive;
   function Rows return Positive;

   procedure Load
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point);
   --  Set a cell without drawing it, as when taking over a screen that
   --  already shows something.

   procedure Move_Cursor (Column, Row : Natural);
   --  Move the cursor without drawing it.

   procedure Put (Text : String);
   --  Write Text, which is UTF-8, at the cursor, with the attributes. A
   --  sequence of bytes that is split between two Puts is joined, and
   --  bytes that aren't UTF-8 are drawn as Rose.UTF_8.Replacement. A line
   --  feed starts a new line, backspace moves the cursor back, also to
   --  the end of the line above, tab moves it to the next multiple of 8,
   --  and carriage return to the start of the line. Other control
   --  characters, including escape, draw nothing (#734). A character
   --  written in the last column leaves the cursor there, and the next
   --  one starts a new line, so the bottom right cell can be written
   --  without scrolling. Text that goes past the last row scrolls the
   --  screen up.

   --  The screen operations of Terminal (#734). Each draws what it
   --  changes, and the cursor.

   procedure Go_To (Column, Row : Natural);
   --  Move the cursor, to the nearest cell if it is off the screen.

   procedure Clear_Screen;
   --  Blank every cell, and move the cursor to the top left.

   procedure Clear_To_End_Of_Line;
   --  Blank the cells from the cursor to the end of its row.

   procedure Scroll_Lines (Lines : Integer);
   --  Move the rows up by Lines, or down if it is negative, and blank the
   --  rows left behind. The cursor doesn't move.

   procedure Set_Attributes (Attribute : Attributes);
   --  How Put draws from now on.

   procedure Operate (Operation : Screen_Operation);
   --  Do Operation, with the procedure above that does it.

   procedure Redraw;
   --  Draw every cell and the cursor.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write the size, the cursor, the attributes and the cells, for a new
   --  version of the console to take over (#1094). A character whose
   --  UTF-8 is split between two Puts is lost.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Read what Write_State wrote, and draw nothing: Redraw draws it. It
   --  raises Constraint_Error if the cells don't fit this console's.

end Text_Console.Cells;
