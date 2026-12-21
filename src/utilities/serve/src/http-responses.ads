with Ada.Streams;

with Rose.Version;

package Http.Responses is

   pragma Pure;

   --  The heads of the responses that serve sends, and the small pages it
   --  sends with errors (RFC 9110, RFC 9112). Every response closes the
   --  connection: serve takes one request on each.

   function Reason (Status : Natural) return String;
   --  The reason phrase for Status, or "" for a status serve doesn't send.

   Server : constant String :=
     "Rose/" & Rose.Version.Version_String
     & " (" & Rose.Version.Version_Name & ")";
   --  The value of the Server field: a product token and a comment (RFC
   --  9110, section 10.2.4), which name the release that serve is part
   --  of (#1842).

   function Head
     (Status       : Natural;
      Content_Type : String;
      Length       : Ada.Streams.Stream_Element_Count;
      Fields       : String := "")
      return String;
   --  The status line and the fields Content-Type, Content-Length,
   --  Connection: close and Server, then Fields, which are whole field
   --  lines that each end with CR LF, then the blank line that ends the
   --  head. Every response, an error's too, has this head.

   function Field (Name, Value : String) return String;
   --  The field line Name: Value, with the CR LF that ends it.

   function Content_Type (Name : String) return String;
   --  The media type of the file Name, from its extension, ignoring case,
   --  or application/octet-stream for one it doesn't know.

   function Escape (Text : String) return String;
   --  Text with &, <, >, " and ' replaced by references, so that it can
   --  be put in HTML, in text or in an attribute's value.

   function Encode_Segment (Name : String) return String;
   --  Name as a path segment: every character but the unreserved ones
   --  (letters, digits, "-", ".", "_" and "~") as a %XX escape (RFC
   --  3986, section 2), for a Location field.

   function Error_Page (Status : Natural; Detail : String) return String;
   --  A short HTML page for an error, which names Status and its reason,
   --  and says Detail, escaped, if it isn't "".

end Http.Responses;
