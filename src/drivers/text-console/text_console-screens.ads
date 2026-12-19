with Ada.Streams;

with Rose.UTF_8;

generic
   Max_Columns : Positive;
   Max_Rows    : Positive;

   Max_Lock_Rows : Positive;
   --  The lock's screen has at most this many rows; it needs only a few,
   --  for the lock prompt.

   with procedure Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes);
   with procedure Scroll (Lines : Positive);
   with procedure Clear;
   with procedure Show_Cursor (Column, Row : Natural);
   with procedure Flush;
   --  As Text_Console.Cells's: the console's own drawing.

package Text_Console.Screens is

   --  The console's two screens (ADR 0018, section 5): the session's and
   --  the lock's, each as cells (Text_Console.Cells). Only the one that
   --  is shown is drawn. What is written to the other changes its cells,
   --  and is drawn when it is shown. While the console is locked the
   --  lock's screen is shown, and what the session writes is kept for
   --  the unlock.
   --
   --  The lock's screen is as wide as the session's, and has at most
   --  Max_Lock_Rows rows, from the top.

   function Shown return Screen_Kind;

   procedure Show (Screen : Screen_Kind);
   --  Show Screen: clear the console's screen and draw Screen's cells on
   --  it. The lock's screen is blanked first, so each lock starts with an
   --  empty one.

   procedure Set_Size
     (Columns : Positive;
      Rows    : Positive)
     with Pre => Columns <= Max_Columns and then Rows <= Max_Rows;
   --  Set_Size both screens, as Text_Console.Cells.Set_Size.

   procedure Resize
     (Columns : Positive;
      Rows    : Positive)
     with Pre => Columns <= Max_Columns and then Rows <= Max_Rows;
   --  Resize both screens, as Text_Console.Cells.Resize.

   function Columns return Positive;
   function Rows return Positive;
   --  The size of the session's screen.

   function Columns (Screen : Screen_Kind) return Positive;
   function Rows (Screen : Screen_Kind) return Positive;

   procedure Load
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point);
   procedure Move_Cursor (Column, Row : Natural);
   --  Set a cell, or move the cursor, of the session's screen without
   --  drawing it, as when taking over a screen that already shows
   --  something.

   procedure Put
     (Screen : Screen_Kind;
      Text   : String);
   --  Write Text to Screen, as Text_Console.Cells.Put.

   procedure Operate
     (Screen    : Screen_Kind;
      Operation : Screen_Operation);
   --  Do one of Terminal's screen operations on Screen.

   procedure Redraw;
   --  Draw every cell of the screen that is shown, and its cursor.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write which screen is shown, and both screens' cells, for a new
   --  version of the console to take over (#1094).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Read what Write_State wrote, and draw nothing: Redraw draws it.

end Text_Console.Screens;
