with Ada.Text_IO;

with Petal.Name_Case;

--  Host test of Petal.Name_Case: names that differ only in case, for
--  completion and hints (#2030).

procedure Name_Case_Test is

   use Petal.Name_Case;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Message : String);

   function Hint_Of (Names : String) return String;
   --  The hint for the names in Names, separated by spaces.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Ada.Text_IO.Put_Line ("FAIL: " & Message);
         Failures := Failures + 1;
      end if;
   end Check;

   -------------
   -- Hint_Of --
   -------------

   function Hint_Of (Names : String) return String is
      Item  : Suggestions;
      First : Positive := Names'First;
   begin
      for I in Names'Range loop
         if Names (I) = ' ' then
            Add (Item, Names (First .. I - 1));
            First := I + 1;
         end if;
      end loop;
      if First <= Names'Last then
         Add (Item, Names (First .. Names'Last));
      end if;
      return Hint (Item);
   end Hint_Of;

   E_Acute  : constant String := (Character'Val (16#C3#),
                                  Character'Val (16#A9#));
   --  é in UTF-8.
   E_Capital : constant String := (Character'Val (16#C3#),
                                   Character'Val (16#89#));
   --  É in UTF-8.
   Sigma    : constant String := (Character'Val (16#CF#),
                                  Character'Val (16#83#));
   --  σ in UTF-8.
   Capital_Sigma : constant String := (Character'Val (16#CE#),
                                       Character'Val (16#A3#));
   --  Σ in UTF-8.

begin
   Check (Same_Ignoring_Case ("README", "readme"), "README = readme");
   Check (Same_Ignoring_Case ("ReadMe.txt", "README.TXT"), "mixed case");
   Check (Same_Ignoring_Case ("", ""), "empty names");
   Check (not Same_Ignoring_Case ("readme", "readme2"), "lengths differ");
   Check (not Same_Ignoring_Case ("a-b", "a_b"), "not punctuation");
   Check (Same_Ignoring_Case ("caf" & E_Acute, "CAF" & E_Capital),
          "e acute");
   Check (Same_Ignoring_Case (Sigma, Capital_Sigma), "sigma");
   Check (not Same_Ignoring_Case (E_Acute, "e"), "no accents dropped");

   Check (Starts_Ignoring_Case ("README", "rea"), "README starts rea");
   Check (Starts_Ignoring_Case ("README", ""), "empty prefix");
   Check (Starts_Ignoring_Case ("readme", "README"), "whole name");
   Check (not Starts_Ignoring_Case ("README", "readme2"), "longer prefix");
   Check (not Starts_Ignoring_Case ("README", "x"), "other prefix");
   Check (Starts_Ignoring_Case (E_Capital & "t" & E_Capital, E_Acute & "T"),
          "accented prefix");

   --  A prefix that ends inside a character isn't UTF-8: bytes, with
   --  ASCII letters folded.

   Check (Starts_Ignoring_Case ("CAF" & E_Acute,
                                "caf" & E_Acute (E_Acute'First .. 1)),
          "prefix ends inside a character");
   Check (not Starts_Ignoring_Case ("CAF" & E_Capital,
                                    "caf" & E_Acute (E_Acute'First .. 1)
                                    & Character'Val (16#80#)),
          "broken prefix, other bytes");

   Check (Hint_Of ("") = "", "no hint");
   Check (Hint_Of ("README") = "; did you mean 'README'?", "one");
   Check (Hint_Of ("README Readme")
            = "; did you mean 'README' or 'Readme'?", "two");
   Check (Hint_Of ("README Readme ReadMe")
            = "; did you mean 'README', 'Readme' or 'ReadMe'?", "three");
   Check (Hint_Of ("A B C D") = "; did you mean 'A', 'B' or 'C'?",
          "at most three");

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("name_case_test: PASS");
   else
      Ada.Text_IO.Put_Line
        ("name_case_test:" & Natural'Image (Failures) & " failed");
      raise Program_Error;
   end if;
end Name_Case_Test;
