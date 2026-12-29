with Ada.Command_Line;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.SHA_256;
with Rose.Packages.Index_Checks;      use Rose.Packages.Index_Checks;
with Rose.Packages.Requests;          use Rose.Packages.Requests;

procedure Test_Package_Fetch is

   --  The tests of Rose.Packages.Requests and Rose.Packages.Index_Checks
   --  (#2390): what florist install is asked for, and the checks of a
   --  source's index against the record of the last one read, and against
   --  its longest age.

   use type System.Storage_Elements.Storage_Array;

   Failures : Natural := 0;

   LF : constant Character := Character'Val (10);

   One : constant Rose.Crypto.SHA_256.Digest := (others => 16#A5#);
   Two : constant Rose.Crypto.SHA_256.Digest := (1 => 16#0F#, others => 0);

   procedure Check
     (Description : String;
      Passed      : Boolean);

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if not Passed then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Description);
      end if;
   end Check;

begin

   --  Requests

   Check ("a last part", Is_Request ("leander"));
   Check ("a full name", Is_Request ("Language.Leander"));
   Check ("a version", Is_Request ("leander@1.6.0"));
   Check ("a candidate", Is_Request ("leander@1.6.0-rc1"));
   Check ("a nightly",
          Is_Request ("aragain@0.1.0-dev.20261230"));
   Check ("a major", Is_Request ("leander@1"));
   Check ("a major below 1", Is_Request ("aragain@0.1"));
   Check ("a source", Is_Request ("rose:leander@1.6.0"));
   Check ("a source, no version", Is_Request ("rose-nightly:aragain"));
   Check ("an underscore", Is_Request ("Rose.Core.Package_Test"));
   Check ("nothing isn't", not Is_Request (""));
   Check ("a source alone isn't", not Is_Request ("rose:"));
   Check ("an @ alone isn't", not Is_Request ("leander@"));
   Check ("two @s aren't", not Is_Request ("leander@1@2"));
   Check ("a bad version isn't", not Is_Request ("leander@1.6"));
   Check ("a leading zero isn't", not Is_Request ("leander@01"));
   Check ("a major of 0 isn't", not Is_Request ("leander@0"));
   Check ("a bad source isn't", not Is_Request ("Rose:leander"));
   Check ("two colons aren't", not Is_Request ("rose:x:leander"));
   Check ("an @ before the colon isn't",
          not Is_Request ("leander@1:rose"));
   Check ("a dash in the name isn't", not Is_Request ("game-aragain"));
   Check ("a double dot isn't", not Is_Request ("Game..Aragain"));
   Check ("a trailing dot isn't", not Is_Request ("Game."));
   Check ("a leading digit isn't", not Is_Request ("2048"));

   Check ("no source", not Has_Source ("leander@1.6.0"));
   Check ("its source", Has_Source ("rose:leander@1.6.0")
          and then Source ("rose:leander@1.6.0") = "rose");
   Check ("its name", Name ("rose:leander@1.6.0") = "leander");
   Check ("its name, alone", Name ("Language.Leander") = "Language.Leander");
   Check ("the newest", Wanted ("leander") = Newest_Major);
   Check ("one major", Wanted ("rose:leander@1") = One_Major
          and then Major ("rose:leander@1") = "1");
   Check ("one major below 1", Wanted ("aragain@0.1") = One_Major
          and then Major ("aragain@0.1") = "0.1");
   Check ("one version",
          Wanted ("aragain@0.1.0-dev.20261230") = One_Version
          and then Version ("aragain@0.1.0-dev.20261230")
                     = "0.1.0-dev.20261230");

   Check ("the last part names it",
          Is_Named ("leander", "Language.Leander"));
   Check ("in any case", Is_Named ("Leander", "Language.Leander"));
   Check ("the full name names it",
          Is_Named ("language.leander", "Language.Leander"));
   Check ("a name without dots",
          Is_Named ("leander", "Leander"));
   Check ("the first part doesn't",
          not Is_Named ("language", "Language.Leander"));
   Check ("a middle part doesn't",
          not Is_Named ("core", "Rose.Core.Package_Test"));
   Check ("a prefix doesn't", not Is_Named ("lean", "Language.Leander"));
   Check ("the parts reversed don't",
          not Is_Named ("Leander.Language", "Language.Leander"));
   Check ("nothing doesn't", not Is_Named ("", "Language.Leander"));

   --  Records

   declare
      Text : constant String := Record_Text ("12", One);
   begin
      Check ("a record's text",
             Text'Length = 9 + 2 + 1 + 6 + 64 + 1
             and then Text (1 .. 12) = "sequence 12" & LF
             and then Text (13 .. 18) = "index ");
      Check ("a record", Is_Record (Text));
      Check ("its sequence", Record_Sequence (Text) = "12");
      Check ("its digest", Record_Digest (Text) = One);
      Check ("a record is read in any bounds",
             Record_Sequence (Text (Text'First .. Text'Last)) = "12");

      Check ("no record", Check_Sequence ("", "1", One) = First_Index);
      Check ("a higher number", Check_Sequence (Text, "13", Two)
             = Newer_Index);
      Check ("a higher number of more digits",
             Check_Sequence (Text, "100", Two) = Newer_Index);
      Check ("the same index", Check_Sequence (Text, "12", One)
             = Same_Index);
      Check ("a lower number", Check_Sequence (Text, "11", One)
             = Older_Index);
      Check ("a lower number of fewer digits",
             Check_Sequence (Text, "9", One) = Older_Index);
      Check ("the same number, other bytes",
             Check_Sequence (Text, "12", Two) = Changed_Index);

      Check ("first, newer and same are accepted",
             Is_Accepted (First_Index) and then Is_Accepted (Newer_Index)
             and then Is_Accepted (Same_Index));
      Check ("older and changed aren't",
             not Is_Accepted (Older_Index)
             and then not Is_Accepted (Changed_Index));

      Check ("no final line feed isn't a record",
             not Is_Record (Text (Text'First .. Text'Last - 1)));
      Check ("an extra line isn't",
             not Is_Record (Text & "x" & LF));
      Check ("an empty sequence isn't",
             not Is_Record ("sequence " & LF & Text (13 .. Text'Last)));
      Check ("a leading zero isn't",
             not Is_Record ("sequence 012" & LF & Text (13 .. Text'Last)));
      Check ("upper-case hexadecimal isn't",
             not Is_Record ("sequence 12" & LF & "index "
                            & (1 .. 64 => 'A') & LF));
      Check ("a short hash isn't",
             not Is_Record ("sequence 12" & LF & "index "
                            & (1 .. 63 => 'a') & LF));
      Check ("another keyword isn't",
             not Is_Record ("serial 12" & LF & Text (13 .. Text'Last)));
      Check ("nothing isn't", not Is_Record (""));
   end;

   --  Ages

   Check ("a time's text",
          Time_Text (2027, 1, 3, 0, 30, 0) = "2027-01-03T00:30:00Z");
   Check ("the first time",
          Time_Text (1970, 1, 1, 0, 0, 0) = "1970-01-01T00:00:00Z");

   Check ("seven days isn't too old for seven",
          not Is_Too_Old ("2027-01-03T00:30:00Z", "2027-01-10T00:30:00Z", 7));
   Check ("a second more is",
          Is_Too_Old ("2027-01-03T00:30:00Z", "2027-01-10T00:30:01Z", 7));
   Check ("eight days is",
          Is_Too_Old ("2027-01-03T00:30:00Z", "2027-01-11T00:00:00Z", 7));
   Check ("less than seven days by the time isn't",
          not Is_Too_Old ("2027-01-03T23:00:00Z", "2027-01-10T22:59:59Z",
                          7));
   Check ("across a year",
          Is_Too_Old ("2026-12-30T00:30:00Z", "2027-01-06T00:30:01Z", 7)
          and then not Is_Too_Old
            ("2026-12-30T00:30:00Z", "2027-01-06T00:30:00Z", 7));
   Check ("across a leap day",
          Is_Too_Old ("2028-02-25T00:00:00Z", "2028-03-03T00:00:01Z", 7)
          and then not Is_Too_Old
            ("2028-02-25T00:00:00Z", "2028-03-03T00:00:00Z", 7));
   Check ("across a century that isn't a leap year",
          Is_Too_Old ("2100-02-25T00:00:00Z", "2100-03-04T00:00:01Z", 7)
          and then not Is_Too_Old
            ("2100-02-25T00:00:00Z", "2100-03-04T00:00:00Z", 7));
   Check ("across 2000, which is",
          not Is_Too_Old ("2000-02-25T00:00:00Z", "2000-03-03T00:00:00Z", 7)
          and then Is_Too_Old
            ("2000-02-25T00:00:00Z", "2000-03-03T00:00:01Z", 7));
   Check ("from 1970",
          Is_Too_Old ("1970-01-01T00:00:00Z", "2027-01-01T00:00:00Z",
                      36_500 / 2));
   Check ("published later isn't",
          not Is_Too_Old ("2027-01-10T00:00:00Z", "2027-01-03T00:00:00Z", 1));
   Check ("the same time isn't",
          not Is_Too_Old ("2027-01-10T00:00:00Z", "2027-01-10T00:00:00Z", 1));

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("test_package_fetch: all passed");
   else
      Ada.Text_IO.Put_Line
        ("test_package_fetch:" & Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Package_Fetch;
