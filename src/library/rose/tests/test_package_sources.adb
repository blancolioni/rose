with Ada.Command_Line;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Packages.Sources;            use Rose.Packages.Sources;

procedure Test_Package_Sources is

   --  The tests of Rose.Packages.Sources (#2389): the leaves of a package
   --  source's entry, good and bad.

   use type System.Storage_Elements.Storage_Element;

   Failures : Natural := 0;

   Point : constant String :=
     "badbd3b01598f26f4cf63a49e8b5f24ed5cf702a7a2604195d7524780bd9aca8"
     & "48bff5a452fa413e2c46c39f276370680c1941ca418368f19a5e6e87beaaaa04";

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
   Check ("rose is a source name", Is_Source_Name ("rose"));
   Check ("rose-nightly is a source name", Is_Source_Name ("rose-nightly"));
   Check ("a digit after the first letter",
          Is_Source_Name ("mirror2"));
   Check ("an empty name isn't", not Is_Source_Name (""));
   Check ("a name starting with a digit isn't",
          not Is_Source_Name ("2rose"));
   Check ("upper case isn't", not Is_Source_Name ("Rose"));
   Check ("a double dash isn't", not Is_Source_Name ("rose--nightly"));
   Check ("a trailing dash isn't", not Is_Source_Name ("rose-"));
   Check ("a dot isn't", not Is_Source_Name ("rose.org"));
   Check ("32 letters are", Is_Source_Name ((1 .. 32 => 'a')));
   Check ("33 letters aren't", not Is_Source_Name ((1 .. 33 => 'a')));

   Check ("the rose source's URL",
          Is_Url ("http://rose-os.org/packages/"));
   Check ("https", Is_Url ("https://rose-os.org/nightly/packages/"));
   Check ("a port", Is_Url ("http://10.0.2.100:80/packages/"));
   Check ("no path", Is_Url ("http://example.org"));
   Check ("ftp isn't", not Is_Url ("ftp://rose-os.org/packages/"));
   Check ("no host isn't", not Is_Url ("http:///packages/"));
   Check ("a scheme alone isn't", not Is_Url ("http://"));
   Check ("a space isn't", not Is_Url ("http://rose os.org/"));
   Check ("an empty port isn't", not Is_Url ("http://rose-os.org:/"));
   Check ("a letter in the port isn't",
          not Is_Url ("http://rose-os.org:8a/"));
   Check ("an underscore in the host isn't",
          not Is_Url ("http://rose_os.org/"));

   Check ("release, test and nightly are uses",
          Is_Key_Use ("release") and then Is_Key_Use ("test")
          and then Is_Key_Use ("nightly"));
   Check ("Release isn't", not Is_Key_Use ("Release"));

   Check ("a release key", Check_Key ("release " & Point) = Valid_Key);
   Check ("a nightly key", Check_Key ("nightly " & Point) = Valid_Key);
   Check ("its use", Key_Use ("release " & Point) = "release");
   declare
      P : constant Public_Point := Key_Point ("release " & Point);
   begin
      Check ("its point's first byte", P (1) = 16#BA#);
      Check ("its point's last byte", P (64) = 16#04#);
      Check ("its point's 33rd byte", P (33) = 16#48#);
   end;
   Check ("upper-case digits",
          Check_Key ("release " & "ABCDEF" & Point (7 .. Point'Last))
          = Valid_Key);
   Check ("no point", Check_Key ("release") = No_Point);
   Check ("an unknown use", Check_Key ("signing " & Point) = Bad_Use);
   Check ("a short point",
          Check_Key ("release " & Point (1 .. 126)) = Bad_Point);
   Check ("a long point", Check_Key ("release " & Point & "00") = Bad_Point);
   Check ("two spaces", Check_Key ("release  " & Point (2 .. 128))
          = Bad_Use or else Check_Key ("release  " & Point (2 .. 128))
          = Bad_Point);
   Check ("a letter that isn't hexadecimal",
          Check_Key ("release " & "g" & Point (2 .. 128)) = Bad_Point);

   Check ("7 days", Is_Longest_Age ("7") and then Longest_Age ("7") = 7);
   Check ("36500 days", Is_Longest_Age ("36500"));
   Check ("36501 days aren't", not Is_Longest_Age ("36501"));
   Check ("0 isn't", not Is_Longest_Age ("0"));
   Check ("a leading zero isn't", not Is_Longest_Age ("07"));
   Check ("a unit isn't", not Is_Longest_Age ("7d"));
   Check ("empty isn't", not Is_Longest_Age (""));

   Check ("two words", Word_Count ("rose-nightly rose") = 2);
   Check ("the first", Word ("rose-nightly rose", 1) = "rose-nightly");
   Check ("the second", Word ("rose-nightly rose", 2) = "rose");
   Check ("spaces around them",
          Word_Count ("  a   b ") = 2 and then Word ("  a   b ", 2) = "b");
   Check ("no words", Word_Count ("") = 0 and then Word_Count ("   ") = 0);
   Check ("one word", Word_Count ("rose") = 1
          and then Word ("rose", 1) = "rose");

   Check ("offer is a candidates leaf", Is_Candidates ("offer"));
   Check ("never is too", Is_Candidates ("never"));
   Check ("yes isn't", not Is_Candidates ("yes"));
   Check ("upper case isn't", not Is_Candidates ("Offer"));
   Check ("nothing isn't", not Is_Candidates (""));

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("test_package_sources: all passed");
   else
      Ada.Text_IO.Put_Line
        ("test_package_sources:" & Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Package_Sources;
