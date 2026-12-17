with Rose.Interfaces.Screens.Surface;

with Rose.UI.Pages;

private with System;
private with Rose.Drawing;
private with Rose.Interfaces.Screens.Surface.Client;
private with Rose.Interfaces.Streams.Reader.Client;

package Rose.UI.Windows is

   --  A page on a surface (ADR 0066, section 6, as amended by #1675): it
   --  reads the surface's events, gives each to Handle, draws what
   --  changed into the surface's buffer, and tells the surface with
   --  Damage. It is built only for Rose; on the host, a page takes its
   --  input from Handle, and is drawn with Rose.UI.Pages.Painting.
   --
   --  A program that waits for its window's events calls Run:
   --
   --     Window.Load ("//library/notes/notes.html");
   --     Window.Connect ("save", On_Save'Access);
   --     Window.Run (Surface);
   --
   --  A program that is a server, and can't wait in a Read, calls Attach,
   --  then Notify with a signal cap of its own, and Handle_Events after
   --  each signal (ADR 0022, as amended by #653).

   type Window is new Rose.UI.Pages.Page with private;

   procedure Attach
     (Item    : in out Window;
      Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class);
   --  Show the page on Surface: map its buffer (Rose.Shared_Regions), lay
   --  the page out at the surface's size, and draw it.

   procedure Handle_Events (Item : in out Window);
   --  Read the events that are ready, give each to Handle, draw what
   --  changed, and set the surface's cursor from what the pointer is
   --  over. A Size event maps the new buffer. After the surface's
   --  Notify, it never waits.

   procedure Run
     (Item    : in out Window;
      Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class);
   --  Attach, then handle the events, waiting for each, until the
   --  surface is closed; then Detach. The program releases the surface.

   procedure Detach (Item : in out Window);
   --  Let go of the surface's buffer.

private

   type Window is new Rose.UI.Pages.Page with record
      Surface  : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
      Events   : Rose.Interfaces.Streams.Reader.Client.Reader_Client;
      Mapped   : System.Address := System.Null_Address;
      Target   : Rose.Drawing.Bitmap;
      Shape    : Rose.Interfaces.Screens.Surface.Cursor_Shape :=
                   Rose.Interfaces.Screens.Surface.Arrow;
      Attached : Boolean := False;
   end record;
   --  The surface, the stream of its events, its buffer where it is
   --  mapped and as a bitmap, and the cursor that it was last given.

end Rose.UI.Windows;
