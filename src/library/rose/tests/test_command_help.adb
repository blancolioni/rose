with Ada.Command_Line;
with Ada.Strings.Unbounded;            use Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Command_Signatures;
with Rose.Command_Signatures.Help;

procedure Test_Command_Help is

   --  The tests of the help that petal writes for a command's --help
   --  (Rose.Command_Signatures.Help): the files it lists, one line for
   --  each role that reaches files, with what petal binds it to (#1529).

   Failures : Natural := 0;

   Output : Unbounded_String;
   --  What Put_Help wrote, with a line feed after each line.

   procedure Put (Text : String);
   procedure Put_Line (Text : String);

   package Help is
     new Rose.Command_Signatures.Help (Put, Put_Line);

   procedure Check
     (Description : String;
      Passed      : Boolean);

   function Metadata (Lines : String) return String;
   --  Lines, with each '/' a line feed. A '/' in a line is written as '\'.

   function Help_Text (Lines : String) return String;
   --  What Put_Help writes for the command whose metadata is Lines.

   function Has_Line (Text, Line : String) return Boolean;
   --  Whether Text has Line as one of its lines.

   function Files_Section (Text : String) return String;
   --  The lines of Text from "Files:" up to the next empty line, or "".

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS " & Description);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Description);
         Failures := Failures + 1;
      end if;
   end Check;

   -------------------
   -- Files_Section --
   -------------------

   function Files_Section (Text : String) return String is
      LF    : constant Character := Character'Val (10);
      Start : Natural := 0;
   begin
      for I in Text'Range loop
         if I + 6 <= Text'Last
           and then Text (I .. I + 6) = "Files:" & LF
           and then (I = Text'First or else Text (I - 1) = LF)
         then
            Start := I;
            exit;
         end if;
      end loop;
      if Start = 0 then
         return "";
      end if;
      for I in Start .. Text'Last - 1 loop
         if Text (I) = LF and then Text (I + 1) = LF then
            return Text (Start .. I);
         end if;
      end loop;
      return Text (Start .. Text'Last);
   end Files_Section;

   --------------
   -- Has_Line --
   --------------

   function Has_Line (Text, Line : String) return Boolean is
      LF    : constant Character := Character'Val (10);
      Start : Positive := Text'First;
   begin
      for I in Text'Range loop
         if Text (I) = LF then
            if Text (Start .. I - 1) = Line then
               return True;
            end if;
            Start := I + 1;
         end if;
      end loop;
      return False;
   end Has_Line;

   ---------------
   -- Help_Text --
   ---------------

   function Help_Text (Lines : String) return String is
      Item : Rose.Command_Signatures.Signature;
   begin
      Rose.Command_Signatures.Parse (Metadata (Lines), Item);
      Check ("the metadata is read", Item.Valid);
      Output := Null_Unbounded_String;
      Help.Put_Help (Item);
      return To_String (Output);
   end Help_Text;

   --------------
   -- Metadata --
   --------------

   function Metadata (Lines : String) return String is
      Result : String := Lines;
   begin
      for Ch of Result loop
         if Ch = '/' then
            Ch := Character'Val (10);
         elsif Ch = '\' then
            Ch := '/';
         end if;
      end loop;
      return Result;
   end Metadata;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Append (Output, Text);
   end Put;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      Append (Output, Text & Character'Val (10));
   end Put_Line;

   Header : constant String :=
              "rose-command 1/name state_test/package Rose.Core.Tests/"
              & "title Rose tests/version 0.1.0/"
              & "summary Test \\state, \\cache and \\library./";

begin

   --  state_test's roles, as idle writes them: the package's own two
   --  roles and a library role.

   declare
      Text : constant String :=
               Help_Text
                 (Header
                  & "role Streams.Standard_Output/"
                  & "role Files.Package_State/"
                  & "role Files.Package_Library/"
                  & "role Core.Tests_Library/"
                  & "stream output 0/"
                  & "member Streams.Standard_Output 0/"
                  & "cap Package_State Files.Writable_Directory 1/"
                  & "member Files.Package_State 1/"
                  & "cap Package_Library Files.Directory 2/"
                  & "member Files.Package_Library 2/"
                  & "cap Tests_Library Files.Directory 3/"
                  & "member Core.Tests_Library 3/"
                  & "library Core.Tests_Library Rose.Core.Tests/");
      Files : constant String := Files_Section (Text);
   begin
      Ada.Text_IO.Put (Files);
      Check ("the package and library roles are listed",
             Files =
               "Files:" & Character'Val (10)
             & "  Files.Package_State    "
             & "//home/package-state/rose/core/tests"
             & Character'Val (10)
             & "                         (read as //state, with //cache)"
             & Character'Val (10)
             & "  Files.Package_Library  //library/rose/core/tests  "
             & "(read as //state)"
             & Character'Val (10)
             & "  Core.Tests_Library     //library/rose/core/tests"
             & Character'Val (10));
   end;

   --  The current directory and named directories come after the
   --  package's roles and the libraries, whatever order they are
   --  declared in. The wider column leaves no room for the note on
   --  Package_Library's line.

   declare
      Text : constant String :=
               Help_Text
                 (Header
                  & "role Files.Current_Writable_Directory/"
                  & "role Files.Named_Directories/"
                  & "role Language.Raven_Library/"
                  & "role Files.Package_Library/"
                  & "cap Current_Writable_Directory "
                  & "Files.Writable_Directory 0/"
                  & "member Files.Current_Writable_Directory 0/"
                  & "cap Named_Directories Files.Directory_Names 1/"
                  & "member Files.Named_Directories 1/"
                  & "cap Raven_Library Files.Directory 2/"
                  & "member Language.Raven_Library 2/"
                  & "library Language.Raven_Library Language.Raven/"
                  & "cap Package_Library Files.Directory 3/"
                  & "member Files.Package_Library 3/");
      Files : constant String := Files_Section (Text);
   begin
      Ada.Text_IO.Put (Files);
      Check ("the roles are listed in their groups",
             Files =
               "Files:" & Character'Val (10)
             & "  Files.Package_Library             "
             & "//library/rose/core/tests"
             & Character'Val (10)
             & "                                    (read as //state)"
             & Character'Val (10)
             & "  Language.Raven_Library            //library/language/raven"
             & Character'Val (10)
             & "  Files.Current_Writable_Directory  "
             & "the current directory, writable"
             & Character'Val (10)
             & "  Files.Named_Directories           "
             & "the directories in petal's table, read-only"
             & Character'Val (10));
   end;

   --  A library role with a major (#2078) is the package's library
   --  that the packages server installed, as it names it.

   declare
      Text : constant String :=
               Help_Text
                 (Header
                  & "role Core.Test_Library/"
                  & "cap Test_Library Files.Directory 0/"
                  & "member Core.Test_Library 0/"
                  & "library Core.Test_Library Rose.Core.Package_Test 1/");
   begin
      Check ("a library role with a major",
             Has_Line (Text,
                       "  Core.Test_Library  "
                       & "//library/rose/core/package-test/1"));
   end;

   --  The other two current-directory roles.

   declare
      Read_Only : constant String :=
                    Help_Text
                      (Header & "role Files.Current_Directory/"
                       & "cap Current_Directory Files.Directory 0/"
                       & "member Files.Current_Directory 0/");
      Fixed     : constant String :=
                    Help_Text
                      (Header & "role Files.Current_Fixed_Directory/"
                       & "cap Current_Fixed_Directory "
                       & "Files.Fixed_Directory 0/"
                       & "member Files.Current_Fixed_Directory 0/");
   begin
      Check ("Current_Directory is read-only",
             Has_Line (Read_Only,
                       "  Files.Current_Directory  "
                       & "the current directory, read-only"));
      Check ("Current_Fixed_Directory is fixed",
             Has_Line (Fixed,
                       "  Files.Current_Fixed_Directory  "
                       & "the current directory, fixed"));
   end;

   --  Metadata longer than a page, as trellis's is, is read to its end
   --  (#1904): the lines after 4096 bytes count too.

   declare
      Long : constant String (1 .. 5_000) := (others => 'x');
      Text : constant String :=
               Help_Text
                 (Header & "description " & Long & "/"
                  & "role Files.Current_Directory/"
                  & "cap Current_Directory Files.Directory 0/"
                  & "member Files.Current_Directory 0/");
   begin
      Check ("a description of 5,000 bytes is written whole",
             Has_Line (Text, Long));
      Check ("a role past 4096 bytes is listed",
             Has_Line (Text,
                       "  Files.Current_Directory  "
                       & "the current directory, read-only"));
   end;

   --  A command with no role that reaches files has no Files section.

   declare
      Text : constant String :=
               Help_Text
                 (Header & "role Streams.Standard_Output/"
                  & "stream output 0/"
                  & "member Streams.Standard_Output 0/");
   begin
      Check ("no files, no section", Files_Section (Text) = "");
      Check ("the usage line is still written",
             Has_Line (Text, "Usage: state_test"));
   end;

   --  An interface argument whose default is null (idle#191, #2301) may
   --  be left out, so the usage line shows it in brackets, and one with
   --  no default must be given.

   declare
      Lines : constant String :=
                Header
                & "argument Source/type interface Files.File/place cap 0/"
                & "help the file to read/"
                & "argument Archive/type interface Files.File/place cap 1/"
                & "default null/help the archive, if any/";
      Item  : Rose.Command_Signatures.Signature;
      Text  : constant String := Help_Text (Lines);
   begin
      Check ("an optional interface is in brackets",
             Has_Line (Text, "Usage: state_test SOURCE [ARCHIVE]"));
      Rose.Command_Signatures.Parse (Metadata (Lines), Item);
      Check ("an interface without a default must be given",
             not Rose.Command_Signatures.Defaults_To_Null
                   (Item, Item.Arguments (1)));
      Check ("an interface whose default is null may be left out",
             Rose.Command_Signatures.Defaults_To_Null
               (Item, Item.Arguments (2)));
   end;

   --  Petal parses each command into the same Signature, so a role cap
   --  takes nothing from the role at its index in the last command's: a
   --  command without categories after one with them has none (#2082).

   declare
      Item : Rose.Command_Signatures.Signature;
   begin
      Rose.Command_Signatures.Parse
        (Metadata
           (Header
            & "cap System_Packages_Service Packages.Maintenance 0/"
            & "category Packages.System_Packages_Service packages/"
            & "optional Packages.System_Packages_Service/"),
         Item);
      Check ("a categorised role has its category",
             Rose.Command_Signatures.Is_Categorised (Item.Role_Caps (1))
             and then Item.Role_Caps (1).Optional);
      Rose.Command_Signatures.Parse
        (Metadata (Header & "cap Random_Service Entropy.Random 0/"), Item);
      Check ("the next command's role has no category",
             Item.Role_Cap_Count = 1
             and then not Rose.Command_Signatures.Is_Categorised
                            (Item.Role_Caps (1))
             and then not Item.Role_Caps (1).Optional);
   end;

   --  Metadata that nobody has checked is refused, never raised on
   --  (#2340): a short name that isn't one character, and a number that
   --  doesn't fit in a Natural.

   declare
      Item : Rose.Command_Signatures.Signature;
   begin
      Rose.Command_Signatures.Parse
        (Metadata (Header & "argument Yes/type boolean/short y/"), Item);
      Check ("a short name of one character is read",
             Item.Valid and then Item.Arguments (1).Short_Name = 'y');
      Rose.Command_Signatures.Parse
        (Metadata (Header & "argument Yes/type boolean/short /"), Item);
      Check ("an empty short name is refused", not Item.Valid);
      Rose.Command_Signatures.Parse
        (Metadata (Header & "argument Yes/type boolean/short yes/"), Item);
      Check ("a short name of three characters is refused",
             not Item.Valid);
      Rose.Command_Signatures.Parse
        (Metadata
           (Header & "argument Count/type natural/place word 2147483647/"),
         Item);
      Check ("the largest Natural is read",
             Item.Valid and then Item.Arguments (1).Index = Natural'Last);
      Rose.Command_Signatures.Parse
        (Metadata
           (Header & "argument Count/type natural/place word 2147483648/"),
         Item);
      Check ("one more than the largest Natural is refused",
             not Item.Valid);
      Rose.Command_Signatures.Parse
        (Metadata
           (Header & "cap Random_Service Entropy.Random "
            & "123456789012345678901234567890/"),
         Item);
      Check ("a role's index of thirty digits is refused", not Item.Valid);
      Rose.Command_Signatures.Parse
        (Metadata (Header & "cap Random_Service Entropy.Random 0/"), Item);
      Check ("the next metadata is read again", Item.Valid);
   end;

   if Failures > 0 then
      Ada.Text_IO.Put_Line (Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   else
      Ada.Text_IO.Put_Line ("all passed");
   end if;
end Test_Command_Help;
