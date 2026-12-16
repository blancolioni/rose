with Rose.UI.Css;

package Rose.UI.Css_Parser is

   --  Reading CSS (ADR 0066, section 3, #1671).
   --
   --  What is outside the subset is dropped with a warning, as CSS drops
   --  what it can't read: a declaration whose property or value isn't in
   --  the subset, and a rule whose selector isn't. Nothing is refused, so
   --  a stylesheet written partly for browsers still works.

   function Parse_Stylesheet
     (Text       : String;
      Source     : String;
      Warnings   : in out Warning_List;
      First_Line : Positive := 1)
      return Rose.UI.Css.Stylesheet;
   --  The rules of the stylesheet Text, which starts on First_Line of
   --  Source: line 1 of a file, or the line of a page's <style>. Each
   --  thing dropped is appended to Warnings.

   function Parse_Declarations
     (Text     : String;
      Source   : String;
      Line     : Positive;
      Warnings : in out Warning_List)
      return Rose.UI.Css.Declaration_List;
   --  The declarations of a style attribute, Text, on Line of Source.

end Rose.UI.Css_Parser;
