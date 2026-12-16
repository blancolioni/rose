with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

package Rose.UI is

   --  User interfaces in HTML and CSS (ADR 0066, #1668). A page is an
   --  HTML document in a strict subset of HTML, styled by a subset of CSS,
   --  which Rose.UI loads into a tree of controls, as GtkBuilder loads a
   --  Glade file.
   --
   --  Rose.UI.Documents is the tree, Rose.UI.Html reads a page into one,
   --  Rose.UI.Css holds a stylesheet's rules, and Rose.UI.Css_Parser reads
   --  them (#1671).

   Load_Error : exception;
   --  A page is outside the HTML subset (ADR 0066, section 2). The
   --  message is "SOURCE:LINE: what is wrong", where SOURCE is the file's
   --  name, or what the caller called a string.

   type Warning is record
      Source  : Ada.Strings.Unbounded.Unbounded_String;
      Line    : Positive;
      Message : Ada.Strings.Unbounded.Unbounded_String;
   end record;
   --  Something that was dropped, as CSS drops what it can't read (ADR
   --  0066, section 3), at LINE of SOURCE.

   function Image (Item : Warning) return String;
   --  "SOURCE:LINE: MESSAGE"

   package Warning_Vectors is
     new Ada.Containers.Vectors (Positive, Warning);

   subtype Warning_List is Warning_Vectors.Vector;

   procedure Add
     (Warnings : in out Warning_List;
      Source   : String;
      Line     : Positive;
      Message  : String);
   --  Append a warning.

end Rose.UI;
