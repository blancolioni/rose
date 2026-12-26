with Ada.Text_IO;

with Petal.Command_Lines;
with Rose.Command_Signatures;

--  Host test of Petal.Command_Lines: the words of a command line, and the
--  stages of a pipeline (ADR 0055, section 3; #341).

procedure Command_Lines_Test is

   use Petal.Command_Lines;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Message : String);

   procedure Check_Words
     (Line     : String;
      Expected : String);
   --  Check that Line splits into the words of Expected, which are
   --  separated by commas.

   procedure Check_Prefixes
     (Line     : String;
      Result   : Prefix_Result;
      Expected : String);
   --  Check what Read_Prefixes makes of Line's words. For Prefixes_Read,
   --  Expected is what was read: "sudo CATEGORIES " if there is sudo,
   --  "toolbar left|right WIDTH " if there is toolbar, "with R=S "
   --  for each binding if there is with, and then the command's word.
   --  For the others, it is the word that Bad numbers.

   procedure Check_Stages
     (Line     : String;
      Result   : Stages_Result;
      Expected : String := "");
   --  Check what Find_Stages makes of Line, and, for a pipeline, that its
   --  commands are those of Expected: each one's words, separated by
   --  spaces, and the commands separated by commas.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Message);
      end if;
   end Check;

   --------------------
   -- Check_Prefixes --
   --------------------

   procedure Check_Prefixes
     (Line     : String;
      Result   : Prefix_Result;
      Expected : String)
   is
      Words    : Word_Array;
      Count    : Natural;
      Prefixes : Prefix_Set;
      Found    : Prefix_Result;

      function Text_Of (Item : Slice) return String
      is (Line (Item.First .. Item.Last));

      function Image (N : Natural) return String;

      function Bound return String;
      --  "with R=S " for each binding, or "".

      -----------
      -- Bound --
      -----------

      function Bound return String is

         function From (Index : Positive) return String
         is (if Index > Prefixes.Bindings.Count then ""
             else "with "
                  & Text_Of (Prefixes.Bindings.Items (Index).Role) & "="
                  & Text_Of (Prefixes.Bindings.Items (Index).Server) & " "
                  & From (Index + 1));

      begin
         return From (1);
      end Bound;

      -----------
      -- Image --
      -----------

      function Image (N : Natural) return String is
         Text : constant String := N'Image;
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Image;

   begin
      Split (Line, Words, Count);
      Read_Prefixes (Line, Words, 1, Count, Prefixes, Found);
      Check (Found = Result,
             "[" & Line & "]: " & Found'Image & ", not " & Result'Image);
      if Found /= Result then
         return;
      end if;

      declare
         Text : constant String :=
           (if Found = Prefixes_Read
            then (if Prefixes.Has_Sudo
                  then "sudo " & Text_Of (Prefixes.Sudo) & " " else "")
                 & (if Prefixes.In_Toolbar
                    then "toolbar "
                         & (if Prefixes.Side = Left_Side
                            then "left" else "right")
                         & " " & Image (Prefixes.Width) & " "
                    else "")
                 & Bound
                 & Text_Of (Words (Prefixes.Command))
            elsif Prefixes.Bad in 1 .. Count
            then Text_Of (Words (Prefixes.Bad))
            else "");
      begin
         Check (Text = Expected,
                "[" & Line & "]: [" & Text & "], not [" & Expected & "]");
      end;
   end Check_Prefixes;

   ------------------
   -- Check_Stages --
   ------------------

   procedure Check_Stages
     (Line     : String;
      Result   : Stages_Result;
      Expected : String := "")
   is
      Words  : Word_Array;
      Count  : Natural;
      Stages : Stage_Array;
      Number : Natural;
      Found  : Stages_Result;

      function Text return String;
      --  The commands found, as Expected writes them.

      function Text return String is

         function Stage_Text (Index : Positive) return String;

         function Stage_Text (Index : Positive) return String is

            function Words_From (Word : Positive) return String
            is (if Word > Stages (Index).Last then ""
                else Line (Words (Word).First .. Words (Word).Last)
                     & (if Word < Stages (Index).Last then " " else "")
                     & Words_From (Word + 1));

         begin
            return Words_From (Stages (Index).First);
         end Stage_Text;

         function From (Index : Positive) return String
         is (if Index > Number then ""
             else Stage_Text (Index)
                  & (if Index < Number then "," else "")
                  & From (Index + 1));

      begin
         return From (1);
      end Text;

   begin
      Split (Line, Words, Count);
      Find_Stages (Line, Words, Count, Stages, Number, Found);
      Check (Found = Result,
             "[" & Line & "]: " & Found'Image & ", not " & Result'Image);
      if Found = Pipeline and then Result = Pipeline then
         Check (Text = Expected,
                "[" & Line & "]: [" & Text & "], not [" & Expected & "]");
      end if;
   end Check_Stages;

   -----------------
   -- Check_Words --
   -----------------

   procedure Check_Words
     (Line     : String;
      Expected : String)
   is
      Words : Word_Array;
      Count : Natural;

      function Joined (Index : Positive) return String
      is (if Index > Count then ""
          else Line (Words (Index).First .. Words (Index).Last)
               & (if Index < Count then "," else "")
               & Joined (Index + 1));

   begin
      Split (Line, Words, Count);
      Check (Joined (1) = Expected,
             "[" & Line & "] split as [" & Joined (1) & "], not ["
             & Expected & "]");
   end Check_Words;

begin
   Check_Words ("cat file", "cat,file");
   Check_Words ("  cat   file  ", "cat,file");
   Check_Words ("echo ""a b"" c", "echo,a b,c");
   Check_Words ("cat | sort Name", "cat,|,sort,Name");
   Check_Words ("cat|sort", "cat,|,sort");
   Check_Words ("a|b|c", "a,|,b,|,c");
   Check_Words ("echo ""a|b""", "echo,a|b");

   Check_Stages ("cat file", No_Pipe);
   Check_Stages ("echo ""|""", No_Pipe);
   Check_Stages ("cat //system/version | cat", Pipeline,
                 "cat //system/version,cat");
   Check_Stages ("list|sort Name", Pipeline, "list,sort Name");
   Check_Stages ("a | b | c", Pipeline, "a,b,c");
   Check_Stages ("sudo time date | cat", Pipeline, "sudo time date,cat");
   Check_Stages ("cat ""|"" | cat", Pipeline, "cat |,cat");
   Check_Stages ("| cat", Missing_Command);
   Check_Stages ("cat |", Missing_Command);
   Check_Stages ("cat || cat", Missing_Command);
   Check_Stages ("a|b|c|d|e|f|g|h", Pipeline, "a,b,c,d,e,f,g,h");
   Check_Stages ("a|b|c|d|e|f|g|h|i", Too_Many_Stages);

   --  The prefixes, sudo (ADR 0021) and toolbar (ADR 0058, section 7).

   Check_Prefixes ("dial", Prefixes_Read, "dial");
   Check_Prefixes ("sudo time date", Prefixes_Read, "sudo time date");
   Check_Prefixes ("toolbar right 48 dial", Prefixes_Read,
                   "toolbar right 48 dial");
   Check_Prefixes ("TOOLBAR Left 120 dial", Prefixes_Read,
                   "toolbar left 120 dial");
   Check_Prefixes ("toolbar left 1 dial", Prefixes_Read,
                   "toolbar left 1 dial");
   Check_Prefixes ("toolbar left 65535 dial", Prefixes_Read,
                   "toolbar left 65535 dial");
   Check_Prefixes ("sudo time toolbar right 48 dial", Prefixes_Read,
                   "sudo time toolbar right 48 dial");
   Check_Prefixes ("toolbar right 48 sudo time dial --face", Prefixes_Read,
                   "sudo time toolbar right 48 dial");
   Check_Prefixes ("toolbar", Missing_Command, "toolbar");
   Check_Prefixes ("toolbar right", Missing_Command, "toolbar");
   Check_Prefixes ("toolbar right 48", Missing_Command, "toolbar");
   Check_Prefixes ("sudo time toolbar right 48", Missing_Command,
                   "toolbar");
   Check_Prefixes ("toolbar right 48 sudo time", Missing_Command, "sudo");
   Check_Prefixes ("sudo", Missing_Command, "sudo");
   Check_Prefixes ("toolbar middle 48 dial", Bad_Side, "middle");
   Check_Prefixes ("toolbar right 0 dial", Bad_Width, "0");
   Check_Prefixes ("toolbar right 65536 dial", Bad_Width, "65536");
   Check_Prefixes ("toolbar right 123456 dial", Bad_Width, "123456");
   Check_Prefixes ("toolbar right 4x dial", Bad_Width, "4x");
   Check_Prefixes ("toolbar right -4 dial", Bad_Width, "-4");
   Check_Prefixes ("toolbar right 48 toolbar left 4 dial",
                   Repeated_Prefix, "toolbar");
   Check_Prefixes ("sudo a sudo b dial", Repeated_Prefix, "sudo");

   --  with ROLE=COMMAND (#2228).

   Check_Prefixes ("with random-service=fixed_random random_test --show",
                   Prefixes_Read,
                   "with random-service=fixed_random random_test");
   Check_Prefixes ("WITH a=b c=d cmd x=y", Prefixes_Read,
                   "with a=b with c=d cmd");
   Check_Prefixes ("sudo time with a=b toolbar left 4 dial",
                   Prefixes_Read,
                   "sudo time toolbar left 4 with a=b dial");
   Check_Prefixes ("with a=b sudo time dial", Prefixes_Read,
                   "sudo time with a=b dial");
   Check_Prefixes ("with", Missing_Command, "with");
   Check_Prefixes ("with a=b", Missing_Command, "with");
   Check_Prefixes ("sudo time with a=b", Missing_Command, "with");
   Check_Prefixes ("with dial", Bad_Binding, "dial");
   Check_Prefixes ("with =b dial", Bad_Binding, "=b");
   Check_Prefixes ("with a= dial", Bad_Binding, "a=");
   Check_Prefixes ("with a=b c=d e=f dial", Too_Many_Bindings, "e=f");
   Check_Prefixes ("with a-b=x A_B=y dial", Repeated_Role, "A_B=y");
   Check_Prefixes ("with a=b with c=d dial", Repeated_Prefix, "with");

   --  A role's name as with gives it.

   Check (Names_Role ("random-service", "Random_Service"),
          "random-service names Random_Service");
   Check (Names_Role ("RANDOM_SERVICE", "Random_Service"),
          "RANDOM_SERVICE names Random_Service");
   Check (not Names_Role ("random-servic", "Random_Service"),
          "random-servic doesn't name Random_Service");
   Check (not Names_Role ("randomservice", "Random_Service"),
          "randomservice doesn't name Random_Service");
   Check (not Names_Role ("", ""), "an empty name names no role");

   --  The roles that with can give.

   declare
      use all type Rose.Command_Signatures.Role_Cap_Kind;
   begin
      Check (Is_Bindable (Random_Service_Cap), "Random_Service is bound");
      Check (Is_Bindable (Clock_Service_Cap), "Clock_Service is bound");
      Check (Is_Bindable (Other_Role_Cap), "another role is bound");
      Check (not Is_Bindable (Storage_Service_Cap), "a bank isn't bound");
      Check (not Is_Bindable (Console_Cap), "the console isn't bound");
      Check (not Is_Bindable (Create_Endpoint_Cap),
             "Create_Endpoint isn't bound");
      Check (not Is_Bindable (Surface_Service_Cap),
             "a surface isn't bound");
      Check (not Is_Bindable (Current_Directory_Cap),
             "the current directory isn't bound");
      Check (not Is_Bindable (Library_Role_Cap),
             "a library isn't bound");
   end;

   --  The name a file made in a directory takes from its source (#1384).

   Check (Last_Segment ("//system/version") = "version",
          "the last segment of a named path");
   Check (Last_Segment ("notes.txt") = "notes.txt",
          "the last segment of a name");
   Check (Last_Segment ("docs/notes.txt") = "notes.txt",
          "the last segment of a relative path");
   Check (Last_Segment ("http://rose-os.org/nightly/SHA256SUMS")
            = "SHA256SUMS",
          "the last segment of a URI");
   Check (Last_Segment ("//home") = "", "a table entry has no name");
   Check (Last_Segment ("http://example.org") = "", "a host has no name");
   Check (Last_Segment ("http://example.org/") = "",
          "a URI that ends in / has no name");
   Check (Last_Segment ("http://example.org/notes?page=2") = "notes",
          "a URI's query isn't in its name (#1382)");
   Check (Last_Segment ("HTTP://example.org/notes#top") = "notes",
          "a URI's fragment isn't in its name");
   Check (Last_Segment ("http://example.org/a?next=/b/c") = "a",
          "a / in a URI's query doesn't start a segment");
   Check (Last_Segment ("http://example.org?x") = "",
          "a host with a query has no name");
   Check (Last_Segment ("docs/what?.txt") = "what?.txt",
          "a ? in a path is part of the name");
   Check (Last_Segment ("docs/") = "", "a path that ends in / has no name");
   Check (Last_Segment (".") = "", ". has no name");
   Check (Last_Segment ("docs/..") = "", ".. has no name");
   Check (Last_Segment ("//home/x.zip;Archives.Zip_Archive") = "x.zip",
          "a view's kind isn't in its name (ADR 0074)");
   Check (Last_Segment ("x.zip;archives.zip_archive/docs/a.txt") = "a.txt",
          "a file in a view takes its own name");
   Check (Last_Segment ("http://example.org/a;b") = "a;b",
          "a ; in a URI is part of its name");

   --  A word is a slice of the command line, which doesn't start at 1.

   declare
      Line : constant String := "copy version . docs/notes.txt //home";
   begin
      Check (Last_Segment (Line (6 .. 12)) = "version",
             "the last segment of a name in a line");
      Check (Last_Segment (Line (16 .. 29)) = "notes.txt",
             "the last segment of a path in a line");
      Check (Last_Segment (Line (31 .. 36)) = "",
             "a table entry in a line has no name");
   end;

   --  The lines that a command with Interpreter_Service may run (#1720).

   Check (Runs_In_Background ("terminal &"), "terminal & is background");
   Check (Runs_In_Background ("toolbar right 48 dial &clock"),
          "a named job in the toolbar is background");
   Check (Runs_In_Background ("  ping -c 3 127.0.0.1 | cat &pings  "),
          "a pipeline with spaces around is background");
   Check (Runs_In_Background ("tick|label &time"),
          "a pipeline with no spaces is background");
   Check (not Runs_In_Background ("terminal"), "terminal is foreground");
   Check (not Runs_In_Background ("&"), "a lone & isn't a job");
   Check (not Runs_In_Background ("&name"), "a lone &name isn't a job");
   Check (not Runs_In_Background (""), "an empty line isn't a job");
   Check (not Runs_In_Background ("echo ""&"""),
          "a quoted & is an argument");
   Check (not Runs_In_Background ("echo ""&job"""),
          "a quoted &job is an argument");
   Check (not Runs_In_Background ("echo a&b"),
          "an & inside a word is part of it");
   Check (not Runs_In_Background ("logout"), "logout is foreground");

   declare
      Line : constant String := "xx dial &clock";
   begin
      Check (Runs_In_Background (Line (4 .. Line'Last)),
             "a slice of a line that doesn't start at 1");
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("command_lines_test: ok");
   else
      Ada.Text_IO.Put_Line
        ("command_lines_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Command_Lines_Test;
