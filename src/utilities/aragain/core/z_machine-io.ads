package Z_Machine.IO is

   pragma Pure;

   --  What the core needs from outside: a screen to write on and a
   --  keyboard to read from (standard, sections 7 and 8, for version 3).
   --  Wrapping lines to the screen's width, and stopping when a screen
   --  is full, are the screen's job: the core writes whole paragraphs.

   type Window_Number is range 0 .. 1;
   --  0 is the lower window, where the story prints; 1 is the upper one,
   --  which split_window makes.

   type Status_Kind is (Score_And_Moves, Hours_And_Minutes);

   type Screen is limited interface;

   procedure Put_Character
     (Item : in out Screen;
      Code : ZSCII)
   is abstract;
   --  Write Code to the current window. 13 is a new line.

   procedure Show_Status
     (Item     : in out Screen;
      Location : String;
      Kind     : Status_Kind;
      First    : Integer;
      Second   : Integer)
   is abstract;
   --  Show the status line: Location, and the score and moves, or the
   --  hours and minutes. Location is in Latin-1.

   procedure Split_Window
     (Item  : in out Screen;
      Lines : Natural)
   is abstract;
   --  Make the upper window Lines high; 0 removes it.

   procedure Set_Window
     (Item   : in out Screen;
      Window : Window_Number)
   is abstract;

   procedure Read_Line
     (Item : in out Screen;
      Text : out String;
      Last : out Natural)
   is abstract
     with Post'Class => Last <= Text'Last;
   --  Read a line of at most Text'Length characters from the keyboard,
   --  in Latin-1, into Text (Text'First .. Last). The screen echoes it,
   --  and moves to a new line when it ends.

   procedure Sound_Effect
     (Item   : in out Screen;
      Number : Natural)
   is null;
   --  1 is a high beep and 2 a low one. Others are sampled sounds, which
   --  a screen may ignore.

end Z_Machine.IO;
