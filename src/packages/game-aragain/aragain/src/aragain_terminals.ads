with Rose.Interfaces.Screens.Terminal;

with Z_Machine.IO;

package Aragain_Terminals is

   --  The screen of a version 3 story, on the console's Terminal (#734):
   --
   --  * the status line, in reverse video, on the top row;
   --
   --  * the upper window, if the story makes one, below it;
   --
   --  * the lower window, the rest, where the story's text starts on the
   --    bottom row and scrolls up, wrapped between words, stopping with
   --    [MORE] when a screen of it has gone by since the last command.
   --
   --  The terminal scrolls as a whole, so the status line and the upper
   --  window are drawn again after each scroll. Nothing is written in the
   --  last column. A character that isn't printable ASCII is drawn as a
   --  question mark, until the console can show more (#1292).

   type Terminal_Screen
     (Console : not null access
        Rose.Interfaces.Screens.Terminal.Terminal_Object'Class)
   is limited new Z_Machine.IO.Screen with private;

   procedure Start (Item : in out Terminal_Screen);
   --  Take over the terminal: clear it, and read keys one at a time.

   procedure Finish (Item : in out Terminal_Screen);
   --  Give the terminal back, with what the story wrote left on it, and
   --  the cursor on a new line under it.

   overriding procedure Put_Character
     (Item : in out Terminal_Screen;
      Code : Z_Machine.ZSCII);

   overriding procedure Show_Status
     (Item     : in out Terminal_Screen;
      Location : String;
      Kind     : Z_Machine.IO.Status_Kind;
      First    : Integer;
      Second   : Integer);

   overriding procedure Split_Window
     (Item  : in out Terminal_Screen;
      Lines : Natural);

   overriding procedure Set_Window
     (Item   : in out Terminal_Screen;
      Window : Z_Machine.IO.Window_Number);

   overriding procedure Read_Line
     (Item : in out Terminal_Screen;
      Text : out String;
      Last : out Natural);

private

   Max_Columns : constant := 160;
   Max_Upper   : constant := 24;

   subtype Line_Text is String (1 .. Max_Columns);

   type Upper_Lines is array (1 .. Max_Upper) of Line_Text;

   type Terminal_Screen
     (Console : not null access
        Rose.Interfaces.Screens.Terminal.Terminal_Object'Class)
   is limited new Z_Machine.IO.Screen with record
      Columns      : Positive := 80;
      Rows         : Positive := 24;
      Window       : Z_Machine.IO.Window_Number := 0;
      Row          : Natural := 0;
      Column       : Natural := 0;
      Upper_Count  : Natural := 0;
      Upper_Row    : Natural := 0;
      Upper_Column : Natural := 0;
      Upper        : Upper_Lines := (others => (others => ' '));
      Status       : Line_Text := (others => ' ');
      Has_Status   : Boolean := False;
      Word         : Line_Text;
      Word_Length  : Natural := 0;
      Lines_Shown  : Natural := 0;
   end record;
   --  Columns and Rows are the terminal's size. Row and Column are the
   --  cursor in the lower window, from 0. Upper_Count is the height of
   --  the upper window, and Upper_Row and Upper_Column its cursor. Word
   --  holds the lower window's text since the last space, until it is
   --  known whether it fits on the line. Lines_Shown counts the lines
   --  since the last command, for [MORE].

end Aragain_Terminals;
