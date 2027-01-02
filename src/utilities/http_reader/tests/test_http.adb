with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;

with Http.Messages;              use Http.Messages;

procedure Test_Http is

   --  The tests of http_reader's HTTP code (#1382), run on the host. Each
   --  check is reported, and the exit status is 1 if any failed.

   use Ada.Streams;

   CR   : constant Character := Character'Val (13);
   LF   : constant Character := Character'Val (10);
   CRLF : constant String := CR & LF;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   function Data (Text : String) return Stream_Element_Array;
   --  Text, a character to an element.

   function Parse (Text : String) return Head;
   --  The head at the start of Text, which must hold a whole one.

   procedure Test_Delete;
   procedure Test_Head_End;
   procedure Test_Parse;
   procedure Test_Put;
   procedure Test_Request;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if Ok then
         Ada.Text_IO.Put_Line ("PASS: " & Name);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   ----------
   -- Data --
   ----------

   function Data (Text : String) return Stream_Element_Array is
      Result : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           Character'Pos (Text (Text'First + Natural (I - 1)));
      end loop;
      return Result;
   end Data;

   -----------
   -- Parse --
   -----------

   function Parse (Text : String) return Head is
      Bytes : constant Stream_Element_Array := Data (Text);
      Ends  : constant Stream_Element_Offset := Head_End (Bytes);
   begin
      if Ends < Bytes'First then
         raise Program_Error with "no whole head";
      end if;
      return Parse_Head (Bytes (Bytes'First .. Ends));
   end Parse;

   -----------------
   -- Test_Delete --
   -----------------

   procedure Test_Delete is
   begin
      Check ("the delete request",
             Delete_Request ("example.org", "/upload/notes.txt") =
               "DELETE /upload/notes.txt HTTP/1.1" & CRLF
             & "Host: example.org" & CRLF
             & "Connection: close" & CRLF & CRLF);
      Check ("a delete request with a port and a query",
             Delete_Request ("example.org:8080", "/a?b=c") =
               "DELETE /a?b=c HTTP/1.1" & CRLF
             & "Host: example.org:8080" & CRLF
             & "Connection: close" & CRLF & CRLF);
   end Test_Delete;

   -------------------
   -- Test_Head_End --
   -------------------

   procedure Test_Head_End is
      Whole : constant String :=
        "HTTP/1.1 200 OK" & CRLF & "Content-Length: 5" & CRLF & CRLF
        & "hello";
   begin
      Check ("the head ends at its blank line",
             Head_End (Data (Whole))
             = Stream_Element_Offset (Whole'Length - 5));
      Check ("a head without its blank line isn't whole",
             Head_End (Data ("HTTP/1.1 200 OK" & CRLF & "A: b" & CRLF)) = 0);
      Check ("a head cut inside its blank line isn't whole",
             Head_End (Data ("HTTP/1.1 200 OK" & CRLF & CR)) = 0);
      Check ("lines can end with LF alone",
             Head_End (Data ("HTTP/1.0 200 OK" & LF & LF & "x")) = 17);
      Check ("nothing is no head", Head_End (Data ("")) = 0);
   end Test_Head_End;

   ----------------
   -- Test_Parse --
   ----------------

   procedure Test_Parse is
      Item : Head;
   begin
      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Type: text/plain" & CRLF
                     & "Content-Length: 1234" & CRLF & CRLF);
      Check ("200 with a length",
             Item.Failure = None and then Item.Status = 200
             and then Item.Has_Length and then Item.Length = 1234);
      Check ("200 has a body", Has_Body (Item));

      Item := Parse ("HTTP/1.0 404 Not Found" & CRLF & CRLF);
      Check ("404 without a length",
             Item.Failure = None and then Item.Status = 404
             and then not Item.Has_Length);

      Item := Parse ("HTTP/1.1 200" & CRLF & CRLF);
      Check ("a status line without a reason",
             Item.Failure = None and then Item.Status = 200);

      Item := Parse ("HTTP/1.1 200 " & CRLF & CRLF);
      Check ("a status line with an empty reason",
             Item.Failure = None and then Item.Status = 200);

      Item := Parse ("HTTP/1.1 204 No Content" & CRLF & CRLF);
      Check ("204 has no body",
             Item.Status = 204 and then not Has_Body (Item));

      Item := Parse ("HTTP/1.1 100 Continue" & CRLF & CRLF);
      Check ("100 is an interim response",
             Item.Failure = None and then Item.Status = 100
             and then not Has_Body (Item));

      Item := Parse ("HTTP/1.1 200 OK" & LF & "content-LENGTH:7" & LF & LF);
      Check ("field names are compared without case",
             Item.Has_Length and then Item.Length = 7);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length:   9  " & CRLF & CRLF);
      Check ("spaces around a value are dropped",
             Item.Failure = None and then Item.Length = 9);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length: 9" & CRLF
                     & "Content-Length: 9" & CRLF & CRLF);
      Check ("the same length twice",
             Item.Failure = None and then Item.Length = 9);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length: 9" & CRLF
                     & "Content-Length: 10" & CRLF & CRLF);
      Check ("two lengths that differ", Item.Failure = Bad_Length);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length: 9x" & CRLF & CRLF);
      Check ("a length that isn't a number", Item.Failure = Bad_Length);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length: -1" & CRLF & CRLF);
      Check ("a negative length", Item.Failure = Bad_Length);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length:" & CRLF & CRLF);
      Check ("an empty length", Item.Failure = Bad_Length);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Content-Length: 1234567890123456" & CRLF & CRLF);
      Check ("a length that is too long", Item.Failure = Bad_Length);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Transfer-Encoding: chunked" & CRLF & CRLF);
      Check ("chunked is refused", Item.Failure = Unknown_Encoding);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "Transfer-Encoding: Identity" & CRLF & CRLF);
      Check ("identity is no encoding", Item.Failure = None);

      Item := Parse ("HTTP/2 200" & CRLF & CRLF);
      Check ("HTTP/2 is refused", Item.Failure = Bad_Version);

      Item := Parse ("HTTP/1.2 200 OK" & CRLF & CRLF);
      Check ("HTTP/1.2 is refused", Item.Failure = Bad_Version);

      Item := Parse ("HTTP/1.1 20 OK" & CRLF & CRLF);
      Check ("a two-digit status", Item.Failure = Bad_Status_Line);

      Item := Parse ("HTTP/1.1 600 Odd" & CRLF & CRLF);
      Check ("a status above 599", Item.Failure = Bad_Status_Line);

      Item := Parse ("HTTP/1.1 200OK" & CRLF & CRLF);
      Check ("no space before the reason", Item.Failure = Bad_Status_Line);

      Item := Parse ("SSH-2.0-OpenSSH" & CRLF & CRLF);
      Check ("not HTTP at all", Item.Failure = Bad_Status_Line);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF
                     & "X-Long: one" & CRLF
                     & " two" & CRLF & CRLF);
      Check ("a folded field is refused", Item.Failure = Bad_Field);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF & "No colon" & CRLF & CRLF);
      Check ("a field without a colon", Item.Failure = Bad_Field);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF & ": value" & CRLF & CRLF);
      Check ("a field without a name", Item.Failure = Bad_Field);

      Item := Parse ("HTTP/1.1 200 OK" & CRLF & "Bad Name: x" & CRLF & CRLF);
      Check ("a space in a field name", Item.Failure = Bad_Field);

      Check ("each failure has words",
             (for all F in Failure_Kind => Image (F)'Length > 0));
   end Test_Parse;

   --------------
   -- Test_Put --
   --------------

   procedure Test_Put is
   begin
      Check ("the put request",
             Put_Request ("example.org", "/upload/notes.txt") =
               "PUT /upload/notes.txt HTTP/1.1" & CRLF
             & "Host: example.org" & CRLF
             & "Transfer-Encoding: chunked" & CRLF
             & "Content-Type: application/octet-stream" & CRLF
             & "Connection: close" & CRLF & CRLF);
      Check ("a chunk of 1", Chunk_Head (1) = "1" & CRLF);
      Check ("a chunk of 26", Chunk_Head (26) = "1A" & CRLF);
      Check ("a chunk of 4096", Chunk_Head (4096) = "1000" & CRLF);
      Check ("a chunk of 65535", Chunk_Head (65535) = "FFFF" & CRLF);
   end Test_Put;

   ------------------
   -- Test_Request --
   ------------------

   procedure Test_Request is
   begin
      Check ("the request",
             Request ("example.org", "/notes?x=1") =
               "GET /notes?x=1 HTTP/1.1" & CRLF
             & "Host: example.org" & CRLF
             & "Connection: close" & CRLF & CRLF);
      Check ("a host and port", Valid_Host ("10.0.2.100:8000"));
      Check ("a host can't be empty", not Valid_Host (""));
      Check ("a host has no spaces", not Valid_Host ("a b"));
      Check ("a host has no path", not Valid_Host ("a/b"));
      Check ("a host has no user", not Valid_Host ("me@a"));
      Check ("a host has no line end", not Valid_Host ("a" & CRLF));
      Check ("a path", Valid_Target ("/"));
      Check ("a path starts with /", not Valid_Target ("notes"));
      Check ("a path can't be empty", not Valid_Target (""));
      Check ("a path has no spaces", not Valid_Target ("/a b"));
      Check ("a path has no fragment", not Valid_Target ("/a#b"));
      Check ("a path has no line end",
             not Valid_Target ("/a" & CRLF & "X: y"));
   end Test_Request;

begin
   Test_Request;
   Test_Put;
   Test_Delete;
   Test_Head_End;
   Test_Parse;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;

end Test_Http;
