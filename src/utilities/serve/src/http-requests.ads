with Ada.Streams;

package Http.Requests is

   pragma Pure;

   --  The head of a request that serve takes: its request line and its
   --  header fields (RFC 9110, RFC 9112), with the head's end found by
   --  Http.Messages.Head_End.

   use Ada.Streams;

   type Method_Kind is (Get, Head, Other);
   --  Serve answers GET and HEAD. Other is any other method, which it
   --  refuses with 405.

   type Failure_Kind is
     (None,
      Bad_Request_Line,
      Bad_Version,
      Bad_Target,
      Bad_Field,
      Has_Content);
   --  Why a head was refused. Bad_Request_Line: the first line isn't a
   --  method, a target and a version, separated by single spaces.
   --  Bad_Version: the version isn't HTTP/1.0 or HTTP/1.1. Bad_Target:
   --  the target isn't a path that starts with "/", or it has an empty
   --  segment, a "." or ".." segment, an escape that isn't two hex
   --  digits, or an escaped "/" or control character. Bad_Field: a field
   --  line can't be read, or is folded onto the next line. Has_Content:
   --  the request has content, with a Content-Length that isn't 0 or a
   --  Transfer-Encoding. Serve reads only the head, and net resets a
   --  connection that is released with data unread.

   Max_Path_Length : constant := 1_024;

   type Request is
      record
         Failure   : Failure_Kind := None;
         Method    : Method_Kind := Other;
         Path      : String (1 .. Max_Path_Length) := (others => ' ');
         Path_Last : Natural := 0;
      end record;
   --  Path (1 .. Path_Last) is the target's path, decoded, without its
   --  query: it starts with "/", and ends with "/" if the target did.

   function Parse (Data : Stream_Element_Array) return Request;
   --  The request whose head is Data, which is a whole head as
   --  Http.Messages.Head_End finds it, with the blank line that ends it.

   function Path (Item : Request) return String
   is (Item.Path (1 .. Item.Path_Last));

   function Image (Failure : Failure_Kind) return String;
   --  Failure, in words, for the body of a 400 response.

end Http.Requests;
