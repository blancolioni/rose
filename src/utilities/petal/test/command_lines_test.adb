with Ada.Text_IO;

with Petal.Command_Lines;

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

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("command_lines_test: ok");
   else
      Ada.Text_IO.Put_Line
        ("command_lines_test:" & Failures'Image & " failed");
      raise Program_Error;
   end if;
end Command_Lines_Test;
