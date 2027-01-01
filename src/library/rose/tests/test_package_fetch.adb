with Ada.Command_Line;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.SHA_256;
with Rose.Find_Elf_Section;
with Rose.Packages.Choices;
with Rose.Packages.Index_Checks;      use Rose.Packages.Index_Checks;
with Rose.Packages.Indexes;
with Rose.Packages.Requests;          use Rose.Packages.Requests;
with Rose.Words;

procedure Test_Package_Fetch is

   --  The tests of Rose.Packages.Requests and Rose.Packages.Index_Checks
   --  (#2390): what florist install is asked for, and the checks of a
   --  source's index against the record of the last one read, and against
   --  its longest age; and of Rose.Packages.Choices (#2085), the version
   --  that florist chooses from an index; and of Rose.Find_Elf_Section,
   --  which florist runs on an archive's executables before anything has
   --  checked them (#2340).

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
   Check ("a full name is a full name, in any case",
          Is_Full_Name ("KILO", "Kilo"));
   Check ("the last part isn't a full name",
          not Is_Full_Name ("kilo", "Editor.Kilo"));
   Check ("nothing isn't a full name", not Is_Full_Name ("", "Kilo"));
   Check ("a part of a name, in any case",
          Is_Part ("LEAND", "Language.Leander"));
   Check ("a part of a summary",
          Is_Part ("fiction",
                   "A Z-machine interpreter for interactive fiction"));
   Check ("the whole text is a part of it", Is_Part ("kilo", "Kilo"));
   Check ("what isn't in the text isn't a part",
          not Is_Part ("haskell", "Language.Leander"));
   Check ("a word longer than the text isn't a part",
          not Is_Part ("Language.Leander.X", "Language.Leander"));
   Check ("nothing is a part of every text", Is_Part ("", "Kilo"));
   Check ("nothing is a part of nothing", Is_Part ("", ""));
   Check ("a keyword, in any case", Is_Keyword ("Game", "game"));
   Check ("a part of a keyword isn't the keyword",
          not Is_Keyword ("gam", "game"));
   Check ("nothing isn't a keyword", not Is_Keyword ("", "game"));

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

   --  Choices (#2085)

   declare
      package Choices renames Rose.Packages.Choices;
      package Indexes renames Rose.Packages.Indexes;

      Hash : constant String := (1 .. 64 => 'a');

      function Line
        (Package_Name : String;
         Archive      : String;
         Version      : String;
         Withdrawn    : String := "")
         return String
      is ("package " & Package_Name & " " & Version & " " & Archive & "-"
          & Version & ".zip " & Hash
          & (if Withdrawn = "" then "" else " withdrawn " & Withdrawn)
          & LF);

      Text : constant String :=
        "format 1" & LF & "source fixture" & LF & "series 0.6" & LF
        & "target x86_64" & LF & "sequence 1" & LF
        & "published 2027-01-10T00:00:00Z" & LF
        & Line ("Test.Alpha", "test-alpha", "1.0.0")
        & Line ("Test.Alpha", "test-alpha", "1.1.0")
        & Line ("Test.Alpha", "test-alpha", "1.2.0-rc1")
        & Line ("Test.Alpha", "test-alpha", "2.0.0")
        & Line ("Test.Alpha", "test-alpha", "2.1.0", "- it breaks")
        & Line ("Test.Beta", "test-beta", "0.4.0")
        & Line ("Test.Beta", "test-beta", "0.5.0-rc1")
        & Line ("Test.Delta", "test-delta", "1.0.0", "- gone")
        & Line ("Test.Gamma", "test-gamma", "1.0.0", "1.0.1 wrong")
        & Line ("Test.Gamma", "test-gamma", "1.0.1")
        & Line ("Test.Nightly", "test-nightly", "0.1.0-dev.20270102")
        & Line ("Test.Nightly", "test-nightly", "0.1.0-dev.20270103");

      Item : constant Indexes.Index := Indexes.To_Index (Text);

      function Version_At (Position : Natural) return String
      is (if Position = 0 then "none"
          else Indexes.Version (Item, Position));

   begin
      Check ("the choices' index is valid", Indexes.Is_Valid (Item));

      if Indexes.Is_Valid (Item) then
         Check ("a release is offered",
                Choices.Is_Offered ("1.0.0", False));
         Check ("a nightly is offered",
                Choices.Is_Offered ("1.0.0-dev.20270103", False));
         Check ("a candidate isn't",
                not Choices.Is_Offered ("1.0.0-rc1", False));
         Check ("unless candidates are",
                Choices.Is_Offered ("1.0.0-rc1", True));

         Check ("the newest major",
                Choices.Newest_Major (Item, "Test.Alpha", False) = "2");
         Check ("its newest version, not the withdrawn one",
                Version_At (Choices.Newest (Item, "Test.Alpha", "2", False))
                = "2.0.0");
         Check ("major 1's newest, not its candidate",
                Version_At (Choices.Newest (Item, "Test.Alpha", "1", False))
                = "1.1.0");
         Check ("or the candidate, when they are offered",
                Version_At (Choices.Newest (Item, "Test.Alpha", "1", True))
                = "1.2.0-rc1");
         Check ("a major that the index doesn't have",
                Choices.Newest (Item, "Test.Alpha", "3", False) = 0);
         Check ("a major that has only a candidate isn't the newest",
                Choices.Newest_Major (Item, "Test.Beta", False) = "0.4");
         Check ("unless candidates are offered",
                Choices.Newest_Major (Item, "Test.Beta", True) = "0.5");
         Check ("a withdrawn version gives way to the next one up",
                Version_At (Choices.Newest (Item, "Test.Gamma", "1", False))
                = "1.0.1");
         Check ("a package whose versions are all withdrawn has none",
                Choices.Newest_Major (Item, "Test.Delta", False) = ""
                and then Choices.Newest (Item, "Test.Delta", "1", False)
                         = 0);
         Check ("a nightly is chosen as a release is",
                Version_At (Choices.Newest
                              (Item, "Test.Nightly", "0.1", False))
                = "0.1.0-dev.20270103");
         Check ("a package that the index doesn't have",
                Choices.Newest_Major (Item, "Test.Omega", False) = ""
                and then Choices.Newest (Item, "Test.Omega", "1", False)
                         = 0);
         Check ("names are exact",
                Choices.Newest_Major (Item, "test.alpha", False) = "");
      end if;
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

   --  Rose.Find_Elf_Section (#2340): a malformed image has no section,
   --  and nothing raises.

   declare
      use System.Storage_Elements;
      use type Rose.Words.Word_64;

      Image : Storage_Array (0 .. 511);

      procedure Read
        (Offset : Storage_Count;
         Data   : out Storage_Array;
         Valid  : out Boolean);
      --  Data from Image, starting at Offset.

      procedure Find is new Rose.Find_Elf_Section (Read);

      function Finds (Name : String := ".rose_command") return Boolean;
      --  Whether Find finds Name in Image at 400, 16 bytes long.

      procedure Make (Is_64 : Boolean);
      --  A good image, ELF64 if Is_64 and ELF32 if not, whose section
      --  table at 64 has three sections: none, .rose_command, at 400 and
      --  16 bytes long, and the names, at 448.

      function Not_Found (Name : String := ".rose_command") return Boolean;
      --  Whether Find says that Image has no section Name.

      procedure Put
        (At_Byte : Storage_Offset;
         Value   : Rose.Words.Word_64;
         Size    : Positive);
      --  Write Value at At_Byte in Image, little-endian, in Size bytes.

      -----------
      -- Finds --
      -----------

      function Finds (Name : String := ".rose_command") return Boolean is
         Offset : Storage_Count;
         Length : Storage_Count;
         Found  : Boolean;
      begin
         Find (Name, Offset, Length, Found);
         return Found and then Offset = 400 and then Length = 16;
      end Finds;

      ----------
      -- Make --
      ----------

      procedure Make (Is_64 : Boolean) is
         Entry_Size : constant Storage_Offset := (if Is_64 then 64 else 40);
         Offset_At  : constant Storage_Offset := (if Is_64 then 24 else 16);
         Size_At    : constant Storage_Offset := (if Is_64 then 32 else 20);
         Field_Size : constant Positive := (if Is_64 then 8 else 4);
         Names      : constant String := ".rose_command";
      begin
         Image := (others => 0);
         Image (0 .. 3) :=
           (16#7F#, Character'Pos ('E'), Character'Pos ('L'),
            Character'Pos ('F'));
         Image (4) := (if Is_64 then 2 else 1);
         Put ((if Is_64 then 40 else 32), 64, Field_Size);
         Put ((if Is_64 then 58 else 46),
              Rose.Words.Word_64 (Entry_Size), 2);
         Put ((if Is_64 then 60 else 48), 3, 2);
         Put ((if Is_64 then 62 else 50), 2, 2);
         Put (64 + Entry_Size, 1, 4);
         Put (64 + Entry_Size + Offset_At, 400, Field_Size);
         Put (64 + Entry_Size + Size_At, 16, Field_Size);
         Put (64 + 2 * Entry_Size + Offset_At, 448, Field_Size);
         for I in Names'Range loop
            Image (448 + Storage_Offset (I)) := Character'Pos (Names (I));
         end loop;
      end Make;

      ---------------
      -- Not_Found --
      ---------------

      function Not_Found (Name : String := ".rose_command") return Boolean
      is
         Offset : Storage_Count;
         Length : Storage_Count;
         Found  : Boolean;
      begin
         Find (Name, Offset, Length, Found);
         return not Found and then Offset = 0 and then Length = 0;
      end Not_Found;

      ---------
      -- Put --
      ---------

      procedure Put
        (At_Byte : Storage_Offset;
         Value   : Rose.Words.Word_64;
         Size    : Positive)
      is
         Rest : Rose.Words.Word_64 := Value;
      begin
         for I in 0 .. Storage_Offset (Size) - 1 loop
            Image (At_Byte + I) := Storage_Element (Rest mod 256);
            Rest := Rest / 256;
         end loop;
      end Put;

      ----------
      -- Read --
      ----------

      procedure Read
        (Offset : Storage_Count;
         Data   : out Storage_Array;
         Valid  : out Boolean)
      is
      begin
         Data := (others => 0);
         if Offset > Image'Length
           or else Data'Length > Image'Length - Offset
         then
            Valid := False;
         else
            Data := Image (Offset .. Offset + Data'Length - 1);
            Valid := True;
         end if;
      end Read;

   begin
      Make (Is_64 => True);
      Check ("ELF64: the section is found", Finds);
      Check ("ELF64: a section that isn't there isn't found",
             Not_Found (".rose_other"));
      Make (Is_64 => False);
      Check ("ELF32: the section is found", Finds);

      Make (Is_64 => True);
      Image (1) := Character'Pos ('X');
      Check ("no ELF identification, no section", Not_Found);
      Make (Is_64 => True);
      Image (4) := 3;
      Check ("an unknown class, no section", Not_Found);

      Make (Is_64 => True);
      Put (40 + 4, 1, 4);
      Check ("ELF64: a table offset beyond 32 bits, no section", Not_Found);
      Make (Is_64 => True);
      Put (64 + 64 + 24 + 4, 1, 4);
      Check ("ELF64: a section offset beyond 32 bits, no section",
             Not_Found);
      Make (Is_64 => True);
      Put (64 + 64 + 32 + 4, 1, 4);
      Check ("ELF64: a section size beyond 32 bits, no section", Not_Found);

      Make (Is_64 => False);
      Put (32, 16#FFFF_FF00#, 4);
      Check ("ELF32: a table beyond the image, no section", Not_Found);
      Make (Is_64 => False);
      Put (46, 39, 2);
      Check ("ELF32: entries smaller than a section header, no section",
             Not_Found);
      Make (Is_64 => False);
      Put (46, 16#FFFF#, 2);
      Put (48, 16#FFFF#, 2);
      Check ("ELF32: the most entries of the largest size, no section",
             Not_Found);
      Make (Is_64 => False);
      Put (50, 3, 2);
      Check ("the names' section past the last, no section", Not_Found);
      Make (Is_64 => False);
      Put (64 + 40, 16#FFFF_FFFF#, 4);
      Check ("ELF32: a name beyond the image, no section", Not_Found);

      Make (Is_64 => False);
      Put (64 + 40 + 16, 16#FFFF_FFF0#, 4);
      declare
         Offset : Storage_Count;
         Length : Storage_Count;
         Found  : Boolean;
      begin
         Find (".rose_command", Offset, Length, Found);
         Check ("ELF32: an offset past 2**31 is read whole",
                Found and then Offset = 16#FFFF_FFF0# and then Length = 16);
      end;
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("test_package_fetch: all passed");
   else
      Ada.Text_IO.Put_Line
        ("test_package_fetch:" & Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Package_Fetch;
