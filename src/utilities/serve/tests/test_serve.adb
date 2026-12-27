with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;

with Http.Messages;
with Http.Requests;              use Http.Requests;
with Http.Responses;

with Rose.Version;

with Serve_Packages;

procedure Test_Serve is

   --  The tests of serve's HTTP code (#1441), run on the host. Each check
   --  is reported, and the exit status is 1 if any failed.

   use Ada.Streams;

   CR   : constant Character := Character'Val (13);
   LF   : constant Character := Character'Val (10);
   CRLF : constant String := CR & LF;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   function Data (Text : String) return Stream_Element_Array;
   --  Text, a character to an element.

   function Parse (Text : String) return Request;
   --  The request whose head is at the start of Text, which must hold a
   --  whole one.

   procedure Check_Path (Line : String; Expected : String);
   --  Check that GET Line HTTP/1.1 is a good request for Expected.

   procedure Check_Refused
     (Name    : String;
      Text    : String;
      Failure : Failure_Kind);
   --  Check that the head Text is refused for Failure.

   procedure Test_Content_Type;
   procedure Test_Escape;
   procedure Test_Fields;
   procedure Test_Head;
   procedure Test_Methods;
   procedure Test_Packages_Page;
   procedure Test_Request_Line;
   procedure Test_Targets;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if Ok then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL " & Name);
      end if;
   end Check;

   ----------------
   -- Check_Path --
   ----------------

   procedure Check_Path (Line : String; Expected : String) is
      Result : constant Request :=
        Parse ("GET " & Line & " HTTP/1.1" & CRLF & "Host: x" & CRLF & CRLF);
   begin
      Check ("path " & Line,
             Result.Failure = None and then Path (Result) = Expected);
   end Check_Path;

   -------------------
   -- Check_Refused --
   -------------------

   procedure Check_Refused
     (Name    : String;
      Text    : String;
      Failure : Failure_Kind)
   is
      Result : constant Request := Parse (Text);
   begin
      Check (Name, Result.Failure = Failure and then Path (Result) = "");
   end Check_Refused;

   ----------
   -- Data --
   ----------

   function Data (Text : String) return Stream_Element_Array is
      Result : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Result'Range loop
         Result (I) :=
           Character'Pos (Text (Text'First + Natural (I) - 1));
      end loop;
      return Result;
   end Data;

   -----------
   -- Parse --
   -----------

   function Parse (Text : String) return Request is
      Elements : constant Stream_Element_Array := Data (Text);
      Last     : constant Stream_Element_Offset :=
        Http.Messages.Head_End (Elements);
   begin
      if Last < Elements'First then
         raise Program_Error with "no whole head in the test's text";
      end if;
      return Parse (Elements (Elements'First .. Last));
   end Parse;

   -----------------------
   -- Test_Content_Type --
   -----------------------

   procedure Test_Content_Type is
      use Http.Responses;
   begin
      Check ("type html",
             Content_Type ("index.html") = "text/html; charset=utf-8");
      Check ("type upper case",
             Content_Type ("PAGE.HTM") = "text/html; charset=utf-8");
      Check ("type css", Content_Type ("a/site.css")
                           = "text/css; charset=utf-8");
      Check ("type png", Content_Type ("logo.png") = "image/png");
      Check ("type qoi", Content_Type ("splash.qoi") = "image/qoi");
      Check ("type none",
             Content_Type ("README") = "application/octet-stream");
      Check ("type dot in directory",
             Content_Type ("a.b/README") = "application/octet-stream");
      Check ("type unknown",
             Content_Type ("x.zzz") = "application/octet-stream");
   end Test_Content_Type;

   -----------------
   -- Test_Escape --
   -----------------

   procedure Test_Escape is
      use Http.Responses;
   begin
      Check ("escape none", Escape ("plain text") = "plain text");
      Check ("escape all",
             Escape ("<a href=""x"">&'</a>")
             = "&lt;a href=&quot;x&quot;&gt;&amp;&#39;&lt;/a&gt;");
      Check ("escape empty", Escape ("") = "");
      Check ("encode plain", Encode_Segment ("docs-1.0_x~") = "docs-1.0_x~");
      Check ("encode space and percent",
             Encode_Segment ("a b%/") = "a%20b%25%2F");
   end Test_Escape;

   -----------------
   -- Test_Fields --
   -----------------

   procedure Test_Fields is
      Line : constant String := "GET / HTTP/1.1" & CRLF;
   begin
      Check ("fields ignored",
             Parse (Line & "Host: rose" & CRLF & "Accept: */*" & CRLF
                    & "Content-Length: 0" & CRLF & CRLF).Failure = None);
      Check ("bare LF",
             Parse ("GET / HTTP/1.0" & LF & "Host: rose" & LF & LF)
               .Failure = None);
      Check_Refused ("folded field",
                     Line & "Host: rose" & CRLF & " more" & CRLF & CRLF,
                     Bad_Field);
      Check_Refused ("no colon", Line & "Host rose" & CRLF & CRLF,
                     Bad_Field);
      Check_Refused ("space before colon",
                     Line & "Host : rose" & CRLF & CRLF, Bad_Field);
      Check_Refused ("content",
                     Line & "Content-Length: 12" & CRLF & CRLF,
                     Has_Content);
      Check_Refused ("bad length",
                     Line & "content-length: x" & CRLF & CRLF, Bad_Field);
      Check_Refused ("chunked",
                     Line & "Transfer-Encoding: chunked" & CRLF & CRLF,
                     Has_Content);
   end Test_Fields;

   ---------------
   -- Test_Head --
   ---------------

   procedure Test_Head is
      use Http.Responses;
   begin
      Check ("head 200",
             Head (200, "text/plain", 12)
             = "HTTP/1.1 200 OK" & CRLF
               & "Content-Type: text/plain" & CRLF
               & "Content-Length: 12" & CRLF
               & "Connection: close" & CRLF
               & "Server: Rose/" & Rose.Version.Version_String
               & " (" & Rose.Version.Version_Name & ")" & CRLF & CRLF);
      Check ("head with fields",
             Head (405, "text/html", 0, Field ("Allow", "GET, HEAD"))
             = "HTTP/1.1 405 Method Not Allowed" & CRLF
               & "Content-Type: text/html" & CRLF
               & "Content-Length: 0" & CRLF
               & "Connection: close" & CRLF
               & "Server: " & Server & CRLF
               & "Allow: GET, HEAD" & CRLF & CRLF);
      Check ("reason 404", Reason (404) = "Not Found");
      Check ("error page escapes",
             (for some I in 1 .. Error_Page (404, "<x>")'Length - 8 =>
                Error_Page (404, "<x>") (I .. I + 8) = "&lt;x&gt;"));
   end Test_Head;

   ------------------
   -- Test_Methods --
   ------------------

   procedure Test_Methods is
   begin
      Check ("GET", Parse ("GET / HTTP/1.1" & CRLF & CRLF).Method = Get);
      Check ("HEAD", Parse ("HEAD / HTTP/1.1" & CRLF & CRLF).Method = Head);
      Check ("POST is other",
             Parse ("POST / HTTP/1.1" & CRLF & CRLF).Method = Other
             and then Parse ("POST / HTTP/1.1" & CRLF & CRLF).Failure
                        = None);
      Check ("lower-case get is other",
             Parse ("get / HTTP/1.1" & CRLF & CRLF).Method = Other);
   end Test_Methods;

   ------------------------
   -- Test_Packages_Page --
   ------------------------

   procedure Test_Packages_Page is

      type Mode_Kind is (Listed, Empty, No_Packages, No_Needs);

      Mode : Mode_Kind := Listed;

      --  The fake list: a line too short to read, a name to escape,
      --  a need of a package that isn't listed, and a need that
      --  names its package in another case.

      function Installed_At (Position : Positive) return String;
      function Need_At (Position : Positive) return String;

      function Has (Page, Text : String) return Boolean;
      --  Whether Text is in Page.

      ---------
      -- Has --
      ---------

      function Has (Page, Text : String) return Boolean is
      begin
         for I in Page'First .. Page'Last - Text'Length + 1 loop
            if Page (I .. I + Text'Length - 1) = Text then
               return True;
            end if;
         end loop;
         return False;
      end Has;

      ------------------
      -- Installed_At --
      ------------------

      function Installed_At (Position : Positive) return String is
      begin
         case Mode is
            when Empty =>
               return "";
            when No_Packages =>
               raise Serve_Packages.Read_Error;
            when Listed | No_Needs =>
               case Position is
                  when 1 => return "Editors.Kilo 0.1 0.1.0";
                  when 2 => return "Games.Aragain 0.3 0.3.0";
                  when 3 => return "Broken";
                  when 4 => return "Rose.Core.Package_Needs_Test 1 1.0.0";
                  when 5 => return "Rose.Core.Package_Test 1 1.0.0";
                  when 6 => return "Odd<Name> 2 2.0.0";
                  when others => return "";
               end case;
         end case;
      end Installed_At;

      -------------
      -- Need_At --
      -------------

      function Need_At (Position : Positive) return String is
      begin
         if Mode = No_Needs then
            raise Serve_Packages.Read_Error;
         end if;
         case Position is
            when 1 =>
               return "Rose.Core.Package_Needs_Test 1 "
                 & "Rose.Core.Package_Test 1";
            when 2 => return "Gone.Package 1 Rose.Core.Package_Test 1";
            when 3 => return "Odd<Name> 2 rose.core.package_test 1";
            when 4 => return "Short line";
            when others => return "";
         end case;
      end Need_At;

      function Page is new Serve_Packages.Page (Installed_At, Need_At);

   begin
      declare
         Text : constant String := Page;
      begin
         Check ("packages title",
                Has (Text, "<h1>Rose: installed packages</h1>"));
         Check ("packages version", Has (Text, Rose.Version.Full_Name));
         Check ("packages row",
                Has (Text, "<tr><td>Games.Aragain</td><td>0.3</td>"
                     & "<td>0.3.0</td><td>nothing</td><td>nothing</td>"
                     & "</tr>"));
         Check ("packages needs",
                Has (Text, "<tr><td>Rose.Core.Package_Needs_Test</td>"
                     & "<td>1</td><td>1.0.0</td>"
                     & "<td>Rose.Core.Package_Test 1</td>"
                     & "<td>nothing</td></tr>"));
         Check ("packages needed by, case and gone needer",
                Has (Text, "<tr><td>Rose.Core.Package_Test</td>"
                     & "<td>1</td><td>1.0.0</td><td>nothing</td>"
                     & "<td>Rose.Core.Package_Needs_Test 1, "
                     & "Odd&lt;Name&gt; 2</td></tr>"));
         Check ("packages escaped",
                Has (Text, "<td>Odd&lt;Name&gt;</td>")
                and then not Has (Text, "Odd<Name>"));
         Check ("packages short line left out",
                not Has (Text, "Broken") and then not Has (Text, "Short"));
         Check ("packages gone needer left out",
                not Has (Text, "Gone.Package"));
         Check ("packages relative links",
                Has (Text, "<a href=""status"">")
                and then Has (Text, "<a href=""./"">"));
         Check ("packages refresh",
                Has (Text, "<meta http-equiv=""refresh"" content=""60"">"));
      end;

      Mode := Empty;
      Check ("packages none", Has (Page, "No packages are installed."));

      Mode := No_Packages;
      Check ("packages unreadable",
             Has (Page, "The packages can't be read now."));

      Mode := No_Needs;
      Check ("packages needs unreadable",
             Has (Page, "<tr><td>Games.Aragain</td><td>0.3</td>"
                  & "<td>0.3.0</td><td>-</td><td>-</td></tr>"));
   end Test_Packages_Page;

   -----------------------
   -- Test_Request_Line --
   -----------------------

   procedure Test_Request_Line is
   begin
      Check ("HTTP/1.0",
             Parse ("GET /a HTTP/1.0" & CRLF & CRLF).Failure = None);
      Check_Refused ("HTTP/2", "GET / HTTP/2.0" & CRLF & CRLF, Bad_Version);
      Check_Refused ("no version", "GET /" & CRLF & CRLF, Bad_Request_Line);
      Check_Refused ("two spaces", "GET  / HTTP/1.1" & CRLF & CRLF,
                     Bad_Request_Line);
      Check_Refused ("trailing space", "GET / HTTP/1.1 " & CRLF & CRLF,
                     Bad_Request_Line);
      Check_Refused ("not a version", "GET / FTP/1.1" & CRLF & CRLF,
                     Bad_Request_Line);
      Check_Refused ("method not a token", "G(T / HTTP/1.1" & CRLF & CRLF,
                     Bad_Request_Line);
      Check_Refused ("empty", CRLF & CRLF, Bad_Request_Line);
   end Test_Request_Line;

   ------------------
   -- Test_Targets --
   ------------------

   procedure Test_Targets is

      procedure Refused (Target : String);
      --  Check that GET Target is refused for Bad_Target.

      -------------
      -- Refused --
      -------------

      procedure Refused (Target : String) is
      begin
         Check_Refused
           ("target " & Target,
            "GET " & Target & " HTTP/1.1" & CRLF & CRLF, Bad_Target);
      end Refused;

   begin
      Check_Path ("/", "/");
      Check_Path ("/index.html", "/index.html");
      Check_Path ("/docs/", "/docs/");
      Check_Path ("/docs/a.txt", "/docs/a.txt");
      Check_Path ("/status?x=1", "/status");
      Check_Path ("/a%20b", "/a b");
      Check_Path ("/%41%62c", "/Abc");
      Check_Path ("/a.b/.hidden", "/a.b/.hidden");
      Check_Path ("/...", "/...");
      Refused ("index.html");
      Refused ("http://rose/index.html");
      Refused ("*");
      Refused ("/..");
      Refused ("/../x");
      Refused ("/a/../x");
      Refused ("/./x");
      Refused ("/a/.");
      Refused ("//x");
      Refused ("/a//b");
      Refused ("/a%2Fb");
      Refused ("/a%2fb");
      Refused ("/a%00b");
      Refused ("/a%0Ab");
      Refused ("/a%2");
      Refused ("/a%zz");
      Refused ("/a#frag");
      Refused ("/%2E%2E/x");
      Refused ("/" & (1 .. Max_Path_Length => 'x'));
   end Test_Targets;

begin
   Test_Request_Line;
   Test_Methods;
   Test_Targets;
   Test_Fields;
   Test_Head;
   Test_Content_Type;
   Test_Escape;
   Test_Packages_Page;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Serve;
