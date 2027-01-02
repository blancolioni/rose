with Ada.Streams;

package Http.Messages is

   pragma Pure;

   --  The request that http_reader sends, and the head of the response:
   --  its status line and its header fields (RFC 9110, RFC 9112).

   use Ada.Streams;

   function Valid_Host (Host : String) return Boolean;
   --  Whether Host can be sent as the Host field: a host, and a port if
   --  it has one, with no spaces or control characters.

   function Valid_Target (Target : String) return Boolean;
   --  Whether Target can be sent as the request target: a path, which
   --  starts with "/", and a query, with no spaces, control characters
   --  or fragment.

   function Request (Host : String; Target : String) return String
     with Pre => Valid_Host (Host) and then Valid_Target (Target);
   --  A GET request for Target, with the fields Host and Connection:
   --  close, so that the far end closes the connection once it has sent
   --  the response.

   function Put_Request (Host : String; Target : String) return String
     with Pre => Valid_Host (Host) and then Valid_Target (Target);
   --  The head of a PUT request for Target (ADR 0057, section 7), with
   --  the fields Host, Transfer-Encoding: chunked, Content-Type:
   --  application/octet-stream and Connection: close. The body follows
   --  it in chunks.

   function Delete_Request (Host : String; Target : String) return String
     with Pre => Valid_Host (Host) and then Valid_Target (Target);
   --  A DELETE request for Target (ADR 0057, section 8), with the fields
   --  Host and Connection: close. It has no body.

   function Chunk_Head (Length : Stream_Element_Count) return String
     with Pre => Length > 0;
   --  The line before a chunk of Length elements: its length in hex, and
   --  the line end (RFC 9112, section 7.1). The chunk is followed by
   --  Chunk_End.

   Chunk_End : constant String := Character'Val (13) & Character'Val (10);
   --  The line end after a chunk's data.

   Last_Chunk : constant String :=
     "0" & Character'Val (13) & Character'Val (10)
     & Character'Val (13) & Character'Val (10);
   --  The empty chunk that ends a chunked body, with no trailer fields.
   --  For http_writer, sending it is the commit.

   Max_Head_Size : constant := 8_192;
   --  The longest head, status line and fields, that http_reader takes.

   function Head_End
     (Data : Stream_Element_Array)
      return Stream_Element_Offset;
   --  The index in Data of the last element of the blank line that ends
   --  the head at its start, or Data'First - 1 if Data doesn't hold a
   --  whole head. A line ends with CR LF, or with LF alone (RFC 9112,
   --  section 2.2).

   type Failure_Kind is
     (None,
      Bad_Status_Line,
      Bad_Version,
      Bad_Field,
      Bad_Length,
      Unknown_Encoding);
   --  Why a head was refused. Bad_Version: the response isn't HTTP/1.0
   --  or HTTP/1.1. Bad_Field: a field line can't be read, or is folded
   --  onto the next line (RFC 9112, section 5.2). Bad_Length: a
   --  Content-Length that isn't a number, or two that differ.
   --  Unknown_Encoding: a Transfer-Encoding other than identity, such as
   --  chunked, which http_reader doesn't decode.

   type Head is
      record
         Failure    : Failure_Kind := None;
         Status     : Natural := 0;
         Has_Length : Boolean := False;
         Length     : Stream_Element_Count := 0;
      end record;
   --  Status is the status code. Length is the Content-Length, if
   --  Has_Length.

   function Parse_Head (Data : Stream_Element_Array) return Head;
   --  The head in Data, which is a whole head as Head_End finds it, with
   --  the blank line that ends it.

   function Has_Body (Item : Head) return Boolean
   is (Item.Status not in 100 .. 199 | 204 | 304);
   --  Whether a response to a GET with this head has a body (RFC 9110,
   --  section 6.4.1). One that doesn't ends with its head.

   function Image (Failure : Failure_Kind) return String;
   --  Failure, in words, for an error.

end Http.Messages;
