with Ada.Text_IO;

with Petal.Completion_Words;

--  Host test of Petal.Completion_Words: the word that Tab completes in a
--  command line, and what it stands for (#791).

procedure Completion_Words_Test is

   use Petal.Completion_Words;

   Failures : Natural := 0;

   procedure Check
     (Line      : String;
      Kind      : Word_Kind;
      Start     : Natural := 0;
      Prefix    : String := "";
      Command   : String := "";
      Directory : String := "");
   --  Check what Find_Word makes of Line, with the cursor at its end.
   --  Start and the rest are checked only if Kind isn't No_Word.

   -----------
   -- Check --
   -----------

   procedure Check
     (Line      : String;
      Kind      : Word_Kind;
      Start     : Natural := 0;
      Prefix    : String := "";
      Command   : String := "";
      Directory : String := "")
   is
      Found : constant Completion_Word := Find_Word (Line, Line'Length);

      function Text (Item : Slice) return String
      is (Line (Item.First .. Item.Last));

      procedure Fail (Message : String);

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: '" & Line & "': " & Message);
      end Fail;

   begin
      if Found.Kind /= Kind then
         Fail ("kind " & Word_Kind'Image (Found.Kind));
      elsif Kind /= No_Word then
         if Found.Start /= Start then
            Fail ("start" & Natural'Image (Found.Start));
         end if;
         if Text (Found.Prefix) /= Prefix then
            Fail ("prefix '" & Text (Found.Prefix) & "'");
         end if;
         if Kind = Option_Word and then Text (Found.Command) /= Command then
            Fail ("command '" & Text (Found.Command) & "'");
         end if;
         if Kind = Path_Word and then Text (Found.Directory) /= Directory
         then
            Fail ("directory '" & Text (Found.Directory) & "'");
         end if;
      end if;
   end Check;

begin
   Check ("", Command_Word, 0, "");
   Check ("ech", Command_Word, 0, "ech");
   Check ("  ech", Command_Word, 2, "ech");
   Check ("echo hi | so", Command_Word, 10, "so");
   Check ("echo hi |so", Command_Word, 9, "so");
   Check ("echo hi | ", Command_Word, 10, "");
   Check ("sudo ", No_Word);
   Check ("sudo admin ", Command_Word, 11, "");
   Check ("sudo admin,net ", Command_Word, 15, "");
   Check ("sudo admin li", Command_Word, 11, "li");
   Check ("toolbar ", No_Word);
   Check ("toolbar ri", No_Word);
   Check ("toolbar right ", No_Word);
   Check ("toolbar right 48 ", Command_Word, 17, "");
   Check ("toolbar right 48 di", Command_Word, 17, "di");
   Check ("toolbar right 48 sudo ", No_Word);
   Check ("with ", No_Word);
   Check ("with random-serv", No_Word);
   Check ("with random-service=fixed_random ", Command_Word, 33, "");
   Check ("with a=b c=d ra", Command_Word, 13, "ra");
   Check ("sudo time with a=b toolbar left 4 di", Command_Word, 34, "di");
   Check ("toolbar right 48 sudo time da", Command_Word, 27, "da");
   Check ("sudo time toolbar left 4 da", Command_Word, 25, "da");
   Check ("echo a | toolbar left 4 ", Command_Word, 24, "");

   Check ("list --he", Option_Word, 7, "he", Command => "list");
   Check ("list --", Option_Word, 7, "", Command => "list");
   Check ("echo a | sort --rev", Option_Word, 16, "rev", Command => "sort");
   Check ("sudo admin list --", Option_Word, 18, "", Command => "list");
   Check ("toolbar right 48 dial --", Option_Word, 24, "", Command => "dial");
   Check ("list -l", No_Word);
   Check ("list -", No_Word);

   Check ("cat //ho", Root_Word, 6, "ho");
   Check ("cat //", Root_Word, 6, "");
   Check ("cat //home/", Path_Word, 11, "", Directory => "//home/");
   Check ("cat //home/do", Path_Word, 11, "do", Directory => "//home/");
   Check ("cat no", Path_Word, 4, "no", Directory => "");
   Check ("cat ", Path_Word, 4, "", Directory => "");
   Check ("cat docs/a", Path_Word, 9, "a", Directory => "docs/");
   Check ("cat /docs/", Path_Word, 10, "", Directory => "/docs/");
   Check ("echo hi > no", Path_Word, 10, "no", Directory => "");
   Check ("echo hi >> d/n", Path_Word, 13, "n", Directory => "d/");
   Check ("echo hi > --x", Path_Word, 10, "--x", Directory => "");

   Check ("cat ""no", No_Word);
   Check ("cat ""a b"" no", Path_Word, 10, "no", Directory => "");
   Check ("cat ""a b""no", No_Word);
   Check ("list &jo", No_Word);

   --  The cursor before the end: the words after it don't count.

   declare
      Found : constant Completion_Word := Find_Word ("ech hi", 3);
   begin
      if Found.Kind /= Command_Word or else Found.Start /= 0 then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: cursor before the end");
      end if;
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("completion words: all passed");
   else
      Ada.Text_IO.Put_Line
        ("completion words:" & Natural'Image (Failures) & " failed");
      raise Program_Error;
   end if;
end Completion_Words_Test;
