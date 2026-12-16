with Rose.Interfaces.Screens.Surface;

package Notes_Page is

   --  The window of notes (#1677): the page //state/notes.html, its
   --  handlers, and the notes themselves, which are kept in memory. A
   --  checkpoint saves them with the rest of the process (ADR 0066,
   --  section 1).

   Page_Path : constant String := "//state/notes.html";

   procedure Run
     (Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class);
   --  Load the page, connect its handlers, and run it on Surface until
   --  the surface is closed.

end Notes_Page;
