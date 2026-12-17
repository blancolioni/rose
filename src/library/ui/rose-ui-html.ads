with Rose.UI.Documents;

package Rose.UI.Html is

   --  Reading a page (ADR 0066, section 2, #1671).
   --
   --  A page is UTF-8, in a strict subset of HTML. Every element that
   --  isn't void is closed, attribute values are quoted except those of
   --  boolean attributes, and only the elements and attributes of ADR
   --  0066, section 2 are read, where HTML allows them. HTML's error
   --  recovery is not done: a page that isn't in the subset is refused,
   --  with the line and what is wrong. A page that is read is valid HTML.
   --
   --  Comments and <!DOCTYPE html> are read and dropped. Text that is
   --  only white space is dropped where HTML allows no text: outside
   --  <html>, and in <html>, <head> and <select>.

   function Parse
     (Text   : String;
      Source : String)
      return Rose.UI.Documents.Document;
   --  The document that Text holds. Source names it in messages: a file's
   --  name, or something that says what the string is. Raises Load_Error
   --  if Text isn't a page in the subset.

   procedure Parse_Fragment
     (Doc    : in out Rose.UI.Documents.Document;
      Parent : Rose.UI.Documents.Node_Id;
      Text   : String;
      Source : String)
     with Pre => Doc.Is_Element (Parent)
     and then not Rose.UI.Documents.Is_Void (Doc.Kind (Parent))
     and then not Rose.UI.Documents.Is_Raw_Text (Doc.Kind (Parent));
   --  Read Text, a fragment of a page, as more content of the element
   --  Parent, after what it has (ADR 0066, section 1, #1675): elements
   --  and text, with the same rules as a page, as if they were written
   --  at the end of Parent. Every element that the fragment opens, it
   --  closes. Raises Load_Error, and leaves Doc as it was, if Text isn't
   --  in the subset there, or if an id in it is already on the page.

end Rose.UI.Html;
