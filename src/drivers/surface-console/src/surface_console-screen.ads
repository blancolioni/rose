with Ada.Streams;

with Rose.Capabilities;
with Rose.Words;

with Text_Console;

package Surface_Console.Screen is

   --  The console's cells, drawn with the Spleen font into the surface's
   --  buffer, which the console and the surface's server share (ADR
   --  0025). Each Put reports the rows that it changed with Damage.
   --  After a restore the screen driver redraws the screen from the
   --  buffer, so the console has nothing to do.
   --
   --  There are two screens, the session's and the lock's (ADR 0018,
   --  section 5, #507), and only the one shown is drawn
   --  (Text_Console.Screens).

   procedure Open;
   --  Open the screen's surface, map its buffer, size the cells to it,
   --  and draw them.

   procedure Open_On (On : Rose.Capabilities.Capability);
   --  Open the surface On, as Open opens the screen's: for a terminal in a
   --  window of the display server (#586).

   procedure Release_Surface;
   --  Let go of the surface's buffer, and release the surface: the
   --  terminal's window closes (#586).

   procedure Move_To (Surface : Rose.Capabilities.Capability);
   --  Move onto Surface: the screen's, or one of the display server's
   --  (#655). Let go of the buffer of the surface the console is on, if
   --  Unmap hasn't, give Surface the signal cap that Notify gave, map its
   --  buffer, keep the cells that fit it, and draw them all. With the
   --  null cap, the console is on no surface, as during a session on the
   --  display server (#1715): the cells are kept, nothing is drawn, and
   --  there are no events, until the next Move_To.

   procedure Unmap;
   --  Let go of the buffer of the surface the console is on, before that
   --  surface goes. Until Move_To, nothing is drawn.

   procedure Resized;
   --  The surface has a new size and a new buffer: map it, keep the cells
   --  that fit, and draw them all.

   function Current_Surface return Rose.Capabilities.Capability;
   --  The surface the console is on.

   function Width return Rose.Words.Word;
   function Height return Rose.Words.Word;
   --  The size of that surface, in pixels.

   procedure Put (Text : String);
   --  Write Text to the screen that is shown, as Text_Console.Cells.Put
   --  does: the echo of what is typed.

   procedure Put
     (Screen : Text_Console.Screen_Kind;
      Text   : String);
   --  Write Text to Screen.

   procedure Operate
     (Screen    : Text_Console.Screen_Kind;
      Operation : Text_Console.Screen_Operation);
   --  One of Terminal's screen operations (#734), on Screen.

   procedure Operate (Operation : Text_Console.Screen_Operation);
   --  Operate on the screen that is shown: for window-terminal, which
   --  shares this package and has only the session's.

   function Columns return Positive;
   function Rows return Positive;
   --  The size of the session's screen, in cells.

   function Rows (Screen : Text_Console.Screen_Kind) return Positive;

   function Shown return Text_Console.Screen_Kind;

   procedure Show (Screen : Text_Console.Screen_Kind);
   --  Show Screen, and draw it: a blank one for the lock's.

   procedure Notify (Signal : Rose.Capabilities.Capability);
   --  Give the surface Signal, to invoke when it has events, and keep it
   --  for any surface that the console moves onto.

   procedure Read_Events
     (Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  The events that are ready: once the surface has a signal cap, this
   --  never waits, and returns nothing if there are none.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write which screen is shown, and both screens' cells, for a new
   --  version of the console to take over (#1094).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Read what Write_State wrote, and draw nothing: Move_To draws the
   --  cells on the surface the console moves onto.

end Surface_Console.Screen;
