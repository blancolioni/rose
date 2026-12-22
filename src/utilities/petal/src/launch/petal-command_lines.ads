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

   function Runs_In_Background (Line : String) return Boolean;
   --  True if Line runs a job in the background: its last word is an
   --  unquoted &, or &NAME, and a word comes before it (#142). Petal runs
   --  only such a line for a command with the Interpreter_Service role
   --  (ADR 0063, section 8; #1720).

   function Last_Segment (Word : String) return String;
   --  The name that a file takes from Word, the path or URI of its source,
   --  when it is made in a directory (#1384): what comes after the last
   --  "/". It is "" if there is no name: if Word ends in "/", is "." or
   --  "..", or names only a table entry or a host, as "//home" and
   --  "http://example.org" do. A URI's query and fragment are left out:
   --  "http://example.org/notes?page=2" gives "notes" (#1382). So is the
   --  kind of a view in a petal path: "x.zip;Archives.Zip_Archive" gives
   --  "x.zip" (ADR 0074, section 9).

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

   --  The prefixes that a command can have, in either order, each at most
   --  once: "sudo CATEGORIES" (ADR 0021, section 2), and "toolbar END
   --  WIDTH" (ADR 0058, section 7), which gives the command's surface in
   --  the display server's toolbar, at the left or right END, WIDTH
   --  pixels wide.

   type Toolbar_Side is (Left_Side, Right_Side);

   Max_Toolbar_Width : constant := 65_535;

   type Prefix_Set is
      record
         Has_Sudo   : Boolean := False;
         Sudo       : Slice;
         --  The categories, if Has_Sudo.
         In_Toolbar : Boolean := False;
         Side       : Toolbar_Side := Right_Side;
         Width      : Natural := 0;
         --  Where the command's surface goes, if In_Toolbar.
         Command    : Positive := 1;
         --  The number of the command's word.
         Bad        : Natural := 0;
         --  The number of the word that Result is about, if it isn't
         --  Prefixes_Read.
      end record;

   type Prefix_Result is
     (Prefixes_Read,
      --  Command is the first word after the prefixes, if any.
      Missing_Command,
      --  A prefix runs past the last word: Bad is the prefix's.
      Bad_Side,
      --  Bad is toolbar's END, which is neither left nor right.
      Bad_Width,
      --  Bad is toolbar's WIDTH, which isn't a number from 1 to
      --  Max_Toolbar_Width.
      Repeated_Prefix);
      --  Bad is a prefix that was given already.

   procedure Read_Prefixes
     (Line     : String;
      Words    : Word_Array;
      First    : Positive;
      Last     : Natural;
      Prefixes : out Prefix_Set;
      Result   : out Prefix_Result);
   --  Read the prefixes at the start of the command whose words are
   --  Words (First .. Last). The prefixes' names are matched whatever
   --  their case, as END is.

end Petal.Command_Lines;
