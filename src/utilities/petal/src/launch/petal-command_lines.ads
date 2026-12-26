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

   --  The prefixes that a command can have, in any order, each at most
   --  once: "sudo CATEGORIES" (ADR 0021, section 2), "toolbar END
   --  WIDTH" (ADR 0058, section 7), which gives the command's surface in
   --  the display server's toolbar, at the left or right END, WIDTH
   --  pixels wide, and "with ROLE=COMMAND..." (ADR 0002, section 1, as
   --  amended by #2228), which gives each ROLE of the command the cap
   --  that COMMAND completes with, in place of the one that petal would
   --  give. ROLE is written as an argument's long name is: the role's
   --  name, Random_Service, is random-service.

   type Toolbar_Side is (Left_Side, Right_Side);

   Max_Toolbar_Width : constant := 65_535;

   Max_Bindings : constant := 2;
   --  The most roles that one "with" gives. Each COMMAND is a process of
   --  its own while the command runs.

   type Role_Binding is
      record
         Role   : Slice;
         Server : Slice;
      end record;
   --  ROLE and COMMAND of one ROLE=COMMAND word.

   type Binding_Array is array (1 .. Max_Bindings) of Role_Binding;

   type Binding_Set is
      record
         Items : Binding_Array;
         Count : Natural := 0;
      end record;

   No_Bindings : constant Binding_Set := (others => <>);

   type Prefix_Set is
      record
         Has_Sudo   : Boolean := False;
         Sudo       : Slice;
         --  The categories, if Has_Sudo.
         In_Toolbar : Boolean := False;
         Side       : Toolbar_Side := Right_Side;
         Width      : Natural := 0;
         --  Where the command's surface goes, if In_Toolbar.
         Bindings   : Binding_Set;
         --  The roles that "with" gives, none without it.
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
      Repeated_Prefix,
      --  Bad is a prefix that was given already.
      Bad_Binding,
      --  Bad is a word after "with" that isn't ROLE=COMMAND, with a name
      --  on each side of the =.
      Too_Many_Bindings,
      --  Bad is a ROLE=COMMAND after the first Max_Bindings.
      Repeated_Role);
      --  Bad is a ROLE=COMMAND whose role was given already.

   procedure Read_Prefixes
     (Line     : String;
      Words    : Word_Array;
      First    : Positive;
      Last     : Natural;
      Prefixes : out Prefix_Set;
      Result   : out Prefix_Result);
   --  Read the prefixes at the start of the command whose words are
   --  Words (First .. Last). The prefixes' names are matched whatever
   --  their case, as END is. After "with", each word that has an = in
   --  it is a ROLE=COMMAND, and the first that hasn't is the command.

   function Names_Role
     (Typed : String;
      Name  : String)
      return Boolean;
   --  True if Typed, the ROLE of a ROLE=COMMAND, names the role whose IDL
   --  name is Name: the same letters, whatever their case, with - or _
   --  for each _.

   function Is_Bindable
     (Kind : Rose.Command_Signatures.Role_Cap_Kind)
      return Boolean;
   --  True if "with" can give a role of Kind: a role that petal gives
   --  from a server's cap that it holds, such as Random_Service, or one
   --  that petal has nothing for (Other_Role_Cap). Not a stream, which
   --  a redirection gives, nor one of the kernel's caps, nor the console,
   --  nor a role that petal makes for each command, such as its bank,
   --  its surface or its directories. Whether the role has a category,
   --  which only the rights broker gives (ADR 0021), is for the caller.

end Petal.Command_Lines;
