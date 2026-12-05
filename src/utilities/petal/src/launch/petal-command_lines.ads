with Rose.Command_Signatures;

package Petal.Command_Lines is

   --  The words of a command line, and the stages of a pipeline (ADR
   --  0055, section 3). This is plain Ada, so it is tested on the host.

   subtype Slice is Rose.Command_Signatures.Slice;

   Max_Words : constant := 64;

   type Word_Array is array (1 .. Max_Words) of Slice;
   --  The words of a command line, as slices of it.

   procedure Split
     (Line  : String;
      Words : out Word_Array;
      Count : out Natural);
   --  Split Line into words, separated by spaces. A word in double quotes
   --  can contain spaces, and its slice leaves the quotes out. An
   --  unquoted | is a word of its own, with or without spaces around it.

   function Is_Quoted
     (Line : String;
      Word : Slice)
      return Boolean
   is (Word.First > Line'First
       and then Line (Word.First - 1) = '"'
       and then Word.Last < Line'Last
       and then Line (Word.Last + 1) = '"');
   --  True if Word was written in double quotes.

   function Is_Pipe
     (Line : String;
      Word : Slice)
      return Boolean
   is (Word.First = Word.Last
       and then Line (Word.First) = '|'
       and then not Is_Quoted (Line, Word));
   --  True if Word is the | that separates the stages of a pipeline.

   function Last_Segment (Word : String) return String;
   --  The name that a file takes from Word, the path or URI of its source,
   --  when it is made in a directory (#1384): what comes after the last
   --  "/". It is "" if there is no name: if Word ends in "/", is "." or
   --  "..", or names only a table entry or a host, as "//home" and
   --  "http://example.org" do. A URI's query and fragment are left out:
   --  "http://example.org/notes?page=2" gives "notes" (#1382).

   Max_Stages : constant := 8;
   --  The most commands in a pipeline. Each one but the last costs a pipe
   --  and a runner as well (ADR 0055, Consequences), and every process
   --  counts against the process limit.

   type Stage_Range is
      record
         First : Positive := 1;
         Last  : Natural := 0;
      end record;
   --  The words of one command of a pipeline, by their numbers.

   type Stage_Array is array (1 .. Max_Stages) of Stage_Range;

   type Stages_Result is
     (No_Pipe,
      --  The line has no |: it is one command.
      Pipeline,
      --  Stages (1 .. Count) are the commands.
      Missing_Command,
      --  A | has no command before it, or none after it.
      Too_Many_Stages);
      --  More than Max_Stages commands.

   procedure Find_Stages
     (Line   : String;
      Words  : Word_Array;
      Count  : Natural;
      Stages : out Stage_Array;
      Number : out Natural;
      Result : out Stages_Result);
   --  Find the commands of the line whose words are Words (1 .. Count),
   --  which are separated by unquoted |. Number is how many there are,
   --  if Result is Pipeline.

end Petal.Command_Lines;
