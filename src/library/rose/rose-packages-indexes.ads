with System.Storage_Elements;

with Rose.Crypto.SHA_256;
with Rose.Packages.Manifests;
with Rose.Packages.Signatures;

--  The index of a package source, for one series and target (ADR 0077,
--  section 7; #2388): ASCII text, each line ended by a line feed, its
--  fields separated by one space, and no line empty. The first six lines
--  are
--
--     format 1
--     source <name>              rose, rose-nightly (Sources)
--     series <number>.<number>
--     target i686 | x86_64
--     sequence <number>          one higher than the last index's
--     published <time>           2027-01-03T00:30:00Z, in UTC
--
--  and one line for each version of each package follows:
--
--     package <name> <version> <archive> <SHA-256 of the archive>
--     package <name> <version> <archive> <SHA-256> withdrawn <by> <reason>
--
--  sorted by name and then by version (Versions.Earlier), each once, so
--  that one index has exactly one form. A version's archive is beside
--  the index, named for the package in lower case, with a dash for each
--  dot and underscore, then "-", its version and ".zip", as
--  language-leander-1.5.0.zip. A withdrawn version gives the version
--  that replaces it, which the index lists in the same major, or "-"
--  while there is none, and the reason, which is the rest of the line:
--  printable ASCII, at most Max_Reason_Length characters, not starting or
--  ending with a space.
--
--  Each package's version lines are followed by its about and keywords
--  lines (#2421):
--
--     about <name> <summary>
--     keywords <name> <keyword>...
--
--  the summary and the keywords, sorted, of the manifest of its newest
--  version that isn't withdrawn, or of its newest if every version is, as
--  a manifest has them (Manifests.Is_Summary, Manifests.Is_Keyword). An
--  index made before #2421 has neither line for any package; an index
--  has them for every package or for none.
--
--  index.signature, beside the index, is 96 bytes in the form of a
--  package's signature (Signatures), over the index's text.

package Rose.Packages.Indexes is

   pragma Pure;

   Max_Reason_Length : constant := 200;

   type Problem_Kind is
     (No_Problem,
      No_Final_Line_Feed,    --  the text doesn't end with a line feed
      Short_Header,          --  fewer than six lines
      Bad_Header_Line,       --  not "<keyword> <value>" in its place
      Unknown_Format,        --  format isn't 1
      Bad_Source,
      Bad_Series,
      Bad_Target,
      Bad_Sequence,
      Bad_Published,         --  not a time from 1970 in that form
      Unknown_Line,          --  a line after the header that isn't one
      Bad_Version_Line,      --  of a package's version
      Wrong_Archive,         --  an archive not named for its version
      Bad_Replacement,       --  not "-" or another version of its major
      Bad_Reason,
      Bad_About_Line,        --  not "about <name> <summary>"
      Bad_Keywords_Line,     --  not "keywords <name>", then keywords,
                             --  sorted, each once
      Misplaced_About,       --  not right after its package's versions
      Not_Sorted,            --  a line not after the one before it
      Unknown_Replacement,   --  a replacement that the index doesn't list
      Missing_About,         --  a package without the about lines that
                             --  another one has
      Colliding_Names);      --  two names that differ, but give one
                             --  archive name, as Foo.Bar and Foo_Bar
                             --  (#2341)

   type Index (Length : Natural) is private;

   function To_Index (Text : String) return Index
     with Post => To_Index'Result.Length = Text'Length;
   --  The index whose text is Text, checked

   function Is_Published (Text : String) return Boolean;
   --  YYYY-MM-DDTHH:MM:SSZ, a real time from 1970, in UTC: an index's
   --  time of publishing, which sorts as the times do

   function Problem (Item : Index) return Problem_Kind;
   --  The first problem that the check found, or No_Problem

   function Problem_Line (Item : Index) return Natural;
   --  The line of the first problem, counted from 1, or 0 for one that
   --  isn't on one line

   function Is_Valid (Item : Index) return Boolean
   is (Problem (Item) = No_Problem);

   function Text (Item : Index) return String
     with Post => Text'Result'Length = Item.Length;
   --  The index's text, which index.signature signs

   function Check_Signature
     (Item      : Index;
      Signature : System.Storage_Elements.Storage_Array;
      Keys      : Rose.Packages.Signatures.Trusted_Key_Array)
      return Rose.Packages.Signatures.Check_Result
     with Post => Check_Signature'Result in
       Rose.Packages.Signatures.Verified
         | Rose.Packages.Signatures.Wrong_Length
         | Rose.Packages.Signatures.Untrusted_Key
         | Rose.Packages.Signatures.Not_Verified;
   --  Whether Signature, index.signature's bytes, is a signature of the
   --  index's text by one of Keys, the keys of its source

   --  The header

   function Source (Item : Index) return String
     with Pre => Is_Valid (Item);

   function Series (Item : Index) return String
     with Pre => Is_Valid (Item);

   function Target (Item : Index) return String
     with Pre => Is_Valid (Item);

   function Sequence (Item : Index) return String
     with Pre => Is_Valid (Item);
   --  A number of any length: compare with Versions.Number_Less

   function Published (Item : Index) return String
     with Pre => Is_Valid (Item);
   --  YYYY-MM-DDTHH:MM:SSZ, which sorts as the times do

   --  The versions, in the index's order

   function Version_Count (Item : Index) return Natural
     with Pre => Is_Valid (Item);

   function Package_Name
     (Item  : Indexes.Index;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item);

   function Version
     (Item  : Indexes.Index;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item);

   function Archive
     (Item  : Indexes.Index;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item);
   --  The archive's name, beside the index

   function Archive_Hash
     (Item  : Indexes.Index;
      Index : Positive)
      return Rose.Crypto.SHA_256.Digest
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item);

   function Is_Withdrawn
     (Item  : Indexes.Index;
      Index : Positive)
      return Boolean
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item);

   function Replacement
     (Item  : Indexes.Index;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item)
                   and then Is_Withdrawn (Item, Index);
   --  The version that replaces a withdrawn one, or "" while there is
   --  none

   function Reason
     (Item  : Indexes.Index;
      Index : Positive)
      return String
     with Pre => Is_Valid (Item) and then Index <= Version_Count (Item)
                   and then Is_Withdrawn (Item, Index);

   function Find
     (Item         : Indexes.Index;
      Package_Name : String;
      Version      : String)
      return Natural
     with Pre  => Is_Valid (Item),
          Post => Find'Result <= Version_Count (Item);
   --  The index of the package's version, or 0 if the index has none

   function Newest
     (Item         : Indexes.Index;
      Package_Name : String;
      Major        : String)
      return Natural
     with Pre  => Is_Valid (Item),
          Post => Newest'Result <= Version_Count (Item);
   --  The index of the newest version of the package's major that isn't
   --  withdrawn, or 0 if there is none

   --  What each package is (#2421), from its about and keywords lines

   function About
     (Item         : Indexes.Index;
      Package_Name : String)
      return String
     with Pre  => Is_Valid (Item),
          Post => About'Result'Length <= Manifests.Max_Summary;
   --  The package's summary, or "" if the index has none for it: an
   --  index made before #2421, or one that doesn't list the package

   function Keyword_Count
     (Item         : Indexes.Index;
      Package_Name : String)
      return Natural
     with Pre  => Is_Valid (Item),
          Post => Keyword_Count'Result <= Manifests.Max_Keywords;
   --  How many keywords the package has, or 0 if the index has none for
   --  it

   function Keyword
     (Item         : Indexes.Index;
      Package_Name : String;
      Index        : Positive)
      return String
     with Pre  => Is_Valid (Item)
                    and then Index <= Keyword_Count (Item, Package_Name),
          Post => Keyword'Result'Length in 1 .. Manifests.Max_Keyword;
   --  The package's keywords, in the index's order, which sorts them

private

   type Index (Length : Natural) is
      record
         Text     : String (1 .. Length);
         Problem  : Problem_Kind;
         Line     : Natural;
         Count    : Natural;
      end record;

   function Problem (Item : Index) return Problem_Kind
   is (Item.Problem);

   function Problem_Line (Item : Index) return Natural
   is (Item.Line);

   function Text (Item : Index) return String
   is (Item.Text);

   function Version_Count (Item : Index) return Natural
   is (Item.Count);

end Rose.Packages.Indexes;
