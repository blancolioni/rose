with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Streams.Writer;

package Button_Page is

   --  The page of button (#1720): one HTML button, which fills the
   --  surface, with the label on it. A click sends the line to petal's
   --  interpreter, which runs it in the background (ADR 0063, section 8).

   function Page_Text (Label : String) return String;
   --  The page, with Label, escaped, on the button.

   procedure Run
     (Surface     : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class;
      Interpreter : in out
        Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
      Output      : in out
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Label       : String;
      Line        : String);
   --  Show the button on Surface, and give Line to Interpreter, with
   --  Output for what it writes, each time it is clicked, until the
   --  surface is closed.

end Button_Page;
