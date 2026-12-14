with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Interfaces;

with Rose.Capabilities;
with Rose.Interfaces.Commands.Interpreter;
with Rose.Interfaces.Screens.Terminal;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Writer;
with Rose.Words;

package Line_Editor_Fakes is

   --  A terminal that plays a list of keys and keeps what is written to
   --  it, and an interpreter with a few words to complete, for the tests
   --  of Rose.Line_Editors (#1554) on the host.

   package Key_Vectors is
     new Ada.Containers.Vectors (Positive, Rose.Words.Word,
                                 Rose.Words."=");

   Screen_Rows    : constant := 25;
   Screen_Columns : constant := 200;

   type Screen_Cells is
     array (0 .. Screen_Rows - 1) of String (1 .. Screen_Columns);

   type Fake_Terminal is
     limited new Rose.Interfaces.Screens.Terminal.Terminal_Object with
      record
         Keys            : Key_Vectors.Vector;
         Next_Key        : Positive := 1;
         Played_Out      : Natural := 0;
         Output          : Ada.Strings.Unbounded.Unbounded_String;
         Editing         : Boolean := True;
         Echo            : Boolean := True;
         Read_While_Edit : Boolean := False;
         Columns         : Rose.Words.Word := 80;
         Screen          : Screen_Cells := (others => (others => ' '));
         Row             : Natural := 0;
         Column          : Natural := 0;
         Wrap_Pending    : Boolean := False;
      end record;
   --  When the keys are used up, Read_Key gives Ctrl-C then Ctrl-D, and
   --  fails after a few of those, so that a test always ends.
   --
   --  What is written is kept in Output, and also drawn on Screen, as
   --  Text_Console.Cells draws it, with Columns of its columns: a line
   --  feed starts a new row, a backspace moves back, to the end of the
   --  row above from the start of one, a character in the last column
   --  leaves the cursor on it until the next, and the rows scroll up past
   --  the last.

   function Screen_Row
     (Item : Fake_Terminal;
      Row  : Natural)
      return String;
   --  The text on a row of the screen, without the blanks at its end.

   overriding function Reader_Cap
     (Item : in out Fake_Terminal)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding function Writer_Cap
     (Item : in out Fake_Terminal)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding function Stream_Cap
     (Item : in out Fake_Terminal)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding function Terminal_Cap
     (Item : in out Fake_Terminal)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding procedure Read
     (Item   : in out Fake_Terminal;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Item   : in out Fake_Terminal;
      Buffer : Ada.Streams.Stream_Element_Array);

   overriding procedure Get_Size
     (Item    : in out Fake_Terminal;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word);

   overriding procedure Move_Cursor
     (Item   : in out Fake_Terminal;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word) is null;

   overriding procedure Clear (Item : in out Fake_Terminal) is null;

   overriding procedure Clear_To_End_Of_Line
     (Item : in out Fake_Terminal) is null;

   overriding procedure Scroll
     (Item  : in out Fake_Terminal;
      Lines : Interfaces.Integer_32) is null;

   overriding procedure Set_Attributes
     (Item          : in out Fake_Terminal;
      Bold          : Boolean;
      Reverse_Video : Boolean) is null;

   overriding procedure Read_Key
     (Item      : in out Fake_Terminal;
      Key       : out Rose.Words.Word;
      Modifiers : out Rose.Words.Word);

   overriding procedure Disable_Line_Editing (Item : in out Fake_Terminal);
   overriding procedure Enable_Line_Editing (Item : in out Fake_Terminal);
   overriding procedure Enable_Echo (Item : in out Fake_Terminal);
   overriding procedure Disable_Echo (Item : in out Fake_Terminal);
   overriding procedure Set_Interrupt
     (Item   : in out Fake_Terminal;
      Signal : Rose.Capabilities.Capability) is null;

   package Line_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   type Fake_Interpreter is
     limited new Rose.Interfaces.Commands.Interpreter.Interpreter_Object with
      record
         Executed        : Line_Vectors.Vector;
         Editing_At_Run  : Boolean := False;
         In_Form         : Boolean := False;
         Ended           : Boolean := False;
         Discards        : Natural := 0;
         Matches         : Line_Vectors.Vector;
         Start           : Natural := 0;
      end record;
   --  Execute keeps each line. "more" begins a form, which the next line
   --  finishes; "quit" finishes; "fail" fails, and "interrupt" is
   --  interrupted, and neither writes anything; anything else is written
   --  back as "ran LINE". After End_Of_Input, Execute returns Finished.
   --  The words to complete are apple, applet, banana and docs, which is
   --  a directory.

   overriding function Interpreter_Cap
     (Item : in out Fake_Interpreter)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding function Execute
     (Item   : in out Fake_Interpreter;
      Line   : String;
      Output : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class)
      return Rose.Interfaces.Commands.Interpreter.Execute_Result;

   overriding function Prompt
     (Item : in out Fake_Interpreter)
      return String
   is (if Item.In_Form then "... " else "> ");

   overriding function Complete
     (Item   : in out Fake_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural;

   overriding function Completion_Start
     (Item : in out Fake_Interpreter)
      return Natural
   is (Item.Start);

   overriding function Candidate
     (Item  : in out Fake_Interpreter;
      Index : Positive)
      return String
   is (Item.Matches (Index));

   overriding function Candidate_Suffix
     (Item  : in out Fake_Interpreter;
      Index : Positive)
      return String
   is (if Item.Matches (Index) = "docs" then "/" else " ");

   overriding procedure Discard (Item : in out Fake_Interpreter);

   overriding procedure End_Of_Input (Item : in out Fake_Interpreter);

   type Fake_Reader is
     limited new Rose.Interfaces.Streams.Reader.Reader_Object with
      record
         Text     : Ada.Strings.Unbounded.Unbounded_String;
         Position : Natural := 0;
         Chunk    : Positive := 1024;
      end record;
   --  A stream that gives Text, at most Chunk bytes at each Read, for the
   --  script front end's tests (#1575).

   overriding function Reader_Cap
     (Item : in out Fake_Reader)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding procedure Read
     (Item   : in out Fake_Reader;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

end Line_Editor_Fakes;
