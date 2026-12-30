with Rose.Crypto.SHA_256;

--  A package's manifest (ADR 0077, section 1, as amended by #2071,
--  #2117 and #2420): UTF-8 text, each line ended by a line feed, its
--  fields separated by one space, and no line empty. The first seven
--  lines are
--
--     format 1
--     package <name>             Language.Leander
--     version <version>          Rose.Packages.Versions
--     state <number>
--     series <number>.<number>
--     level <number>
--     target i686 | x86_64
--
--  then what the package is, a summary and one to 16 keywords, sorted
--  and each once:
--
--     summary <text>             A lazy functional language
--     keyword <word>             functional
--
--  and the entries follow, the commands first, then the files, then what
--  the package needs, each kind sorted, and each once:
--
--     command <name> <SHA-256 of bin/<name>> [<SHA-256 of bin/<name>.caps>]
--     file library/<path> <SHA-256>
--     needs <package> <major> <lowest version>
--
--  The summary is printable ASCII, at most 100 characters, not starting
--  or ending with a space. A keyword is lower-case letters and digits, in
--  parts joined by single dashes, at most 32 characters.
--
--  A package has a command or a file. A command's name is lower-case
--  letters, digits and "_", in parts joined by "-", starting with a
--  letter. A file's path is below library/, in parts of letters, digits
--  and "._+-", none starting with "." or "-". A dependency's lowest
--  version is in its major, and a package doesn't need itself. Hashes
--  are 64 lower-case hexadecimal digits.

package Rose.Packages.Manifests is

   pragma Pure;

   type Problem_Kind is
     (No_Problem,
      No_Final_Line_Feed,    --  the text doesn't end with a line feed
      Short_Header,          --  fewer than seven lines
      Bad_Header_Line,       --  not "<keyword> <value>" in its place
      Unknown_Format,        --  format isn't 1
      Bad_Package_Name,
      Bad_Version,
      Bad_State,
      Bad_Series,
      Bad_Level,
      Bad_Target,
      No_Summary,            --  the eighth line isn't "summary <text>"
      Bad_Summary,
      Unknown_Line,          --  an entry that isn't one of the four
      Out_Of_Order,          --  an entry after a kind that comes later
      Bad_Keyword,
      Too_Many_Keywords,     --  more than 16
      Bad_Command,
      Bad_File,
      Bad_Needs,
      Outside_Major,         --  a lowest version not in its major
      Needs_Itself,
      Not_Sorted,            --  an entry not after the one before it
      No_Keywords,
      Nothing_To_Install);   --  no command and no file

   Max_Summary  : constant := 100;
   Max_Keyword  : constant := 32;
   Max_Keywords : constant := 16;

   function Is_Summary (Text : String) return Boolean;
   --  Printable ASCII, at most Max_Summary characters, not starting or
   --  ending with a space: a package's summary, as its manifest and an
   --  index give it (#2420, #2421)

   function Is_Keyword (Text : String) return Boolean;
   --  Lower-case letters and digits, in parts joined by "-", at most
   --  Max_Keyword characters: one of a package's keywords

   type Manifest (Length : Natural) is private;

   function To_Manifest (Text : String) return Manifest
     with Post => To_Manifest'Result.Length = Text'Length;
   --  The manifest whose text is Text, checked

   function Problem (Item : Manifest) return Problem_Kind;
   --  The first problem that the check found, or No_Problem

   function Problem_Line (Item : Manifest) return Natural;
   --  The line of the first problem, counted from 1, or 0 for one that
   --  isn't on one line

   function Is_Valid (Item : Manifest) return Boolean
   is (Problem (Item) = No_Problem);

   function Text (Item : Manifest) return String
     with Post => Text'Result'Length = Item.Length;
   --  The manifest's text, which is what the signature signs

   --  The header

   function Package_Name (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   function Version (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   function State (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   function Series (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   function Level (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   function Target (Item : Manifest) return String
     with Pre => Is_Valid (Item);

   --  What the package is

   function Summary (Item : Manifest) return String
     with Pre  => Is_Valid (Item),
          Post => Summary'Result'Length in 1 .. Max_Summary;

   function Keyword_Count (Item : Manifest) return Positive
     with Pre  => Is_Valid (Item),
          Post => Keyword_Count'Result <= Max_Keywords;

   function Keyword
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre  => Is_Valid (Item) and then Index <= Keyword_Count (Item),
          Post => Keyword'Result'Length in 1 .. Max_Keyword;

   --  The entries of the archive that the manifest gives a hash for:
   --  bin/<name> for each command, then bin/<name>.caps if it has one,
   --  in the order of the commands, then library/<path> for each file.

   function Entry_Count (Item : Manifest) return Natural
     with Pre => Is_Valid (Item);

   function Entry_Path
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Entry_Count (Item);

   function Entry_Hash
     (Item  : Manifest;
      Index : Positive)
      return Rose.Crypto.SHA_256.Digest
     with Pre => Is_Valid (Item) and then Index <= Entry_Count (Item);

   function Find_Entry
     (Item : Manifest;
      Path : String)
      return Natural
     with Pre  => Is_Valid (Item),
          Post => Find_Entry'Result <= Entry_Count (Item);
   --  The index of the entry Path, or 0 if the manifest has none

   --  The commands

   function Command_Count (Item : Manifest) return Natural
     with Pre => Is_Valid (Item);

   function Command_Name
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Command_Count (Item);

   --  What the package needs

   function Needs_Count (Item : Manifest) return Natural
     with Pre => Is_Valid (Item);

   function Needs_Package
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Needs_Count (Item);

   function Needs_Major
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Needs_Count (Item);

   function Needs_Version
     (Item  : Manifest;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Needs_Count (Item);
   --  The lowest version of that major that the package needs

private

   type Manifest (Length : Natural) is
      record
         Text     : String (1 .. Length);
         Problem  : Problem_Kind;
         Line     : Natural;
         Keywords : Natural;
         Commands : Natural;
         Entries  : Natural;
         Needs    : Natural;
      end record;

   function Problem (Item : Manifest) return Problem_Kind
   is (Item.Problem);

   function Problem_Line (Item : Manifest) return Natural
   is (Item.Line);

   function Text (Item : Manifest) return String
   is (Item.Text);

   function Keyword_Count (Item : Manifest) return Positive
   is (Item.Keywords);

   function Entry_Count (Item : Manifest) return Natural
   is (Item.Entries);

   function Command_Count (Item : Manifest) return Natural
   is (Item.Commands);

   function Needs_Count (Item : Manifest) return Natural
   is (Item.Needs);

end Rose.Packages.Manifests;
