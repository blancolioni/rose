with Ada.Streams;

with Text_Console;

package VGA_Console.Screen is

   --  Rows 1 to 24 of the VGA text screen; row 0 is the kernel's status
   --  line.  Everything written is kept in this process's memory as well
   --  as on the screen, so a checkpoint holds the screen and a restore
   --  can put it back.
   --
   --  There are two screens, the session's and the lock's (ADR 0018,
   --  section 5, #507), and only the one shown is drawn
   --  (Text_Console.Screens).

   procedure Map;
   --  Map the VGA text page.  The mapping is not part of a checkpoint,
   --  so this is done again after a restore.

   procedure Put (Text : String);
   --  Write Text to the screen that is shown: the echo of what is typed.

   procedure Put
     (Screen : Text_Console.Screen_Kind;
      Text   : String);
   --  Write Text to Screen. The first Put or Operate takes over the
   --  screen as the boot console left it.

   procedure Operate
     (Screen    : Text_Console.Screen_Kind;
      Operation : Text_Console.Screen_Operation);
   --  One of Terminal's screen operations (#734), on Screen.

   function Columns return Positive;
   function Rows return Positive;

   function Shown return Text_Console.Screen_Kind;

   procedure Show (Screen : Text_Console.Screen_Kind);
   --  Show Screen, and draw it: a blank one for the lock's.

   procedure Redraw;
   --  After a restore: map the VGA text page again, and put back the
   --  screen and cursor as they were at the checkpoint.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write both screens' cells, for a new version of the console to take
   --  over (#1094).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Read what Write_State wrote, and draw nothing: Redraw draws it.

end VGA_Console.Screen;
