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

end Rose.UI.Html;
