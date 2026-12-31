with Rose.Launch_Manifests;
with Rose.Limits;

package Rose.Command_Signatures is

   --  The signature of a command, from the metadata that the IDL compiler
   --  puts in its executable (ADR 0002): lines of a key, a space and a
   --  value, in which a line break is written \n and a backslash \\.
   --  Petal reads it to bind a command line, and so does a command built
   --  for the host (Rose.Command_Line.Host, #1101), so that both bind it
   --  the same way.

   Max_Text      : constant := Rose.Limits.Max_Command_Metadata;
   --  The most metadata that a signature holds: as much as exec serves
   --  (#1904). It was 4096.
   Max_Arguments : constant := 16;
   Max_Streams   : constant := 3;
   Max_Role_Caps : constant := Rose.Launch_Manifests.Max_Caps;
   --  As many as a command's launch call can carry (ADR 0052). It was 4,
   --  which dropped run_self_tests' fifth role and the ones after it, its
   --  bank among them (#517), and then 16.

   type Slice is
      record
         First : Positive := 1;
         Last  : Natural := 0;
      end record;
   --  A value in the metadata, as written.

   type Argument_Type is
     (Boolean_Type, Natural_Type, Positive_Type, String_Type,
      String_List_Type, Interface_Type);
   --  An Interface_Type argument is a cap of the interface Interface_Name
   --  (ADR 0002, section 1).

   type Argument_Mode is (In_Mode, Out_Mode);
   --  The direction (ADR 0012): the shell supplies an in argument, and
   --  the command returns an out one. What a command can do with an
   --  interface is its type.

   type Place_Kind is (Word_Place, Item_Place, List_Place, Cap_Place);
   --  Where an argument goes in the launch invocation: a data word, a
   --  buffer item, buffer items from Index with their number in data
   --  word Count_Word, or a cap (see Rose.Command_Line.Launch).

   Max_Accepts : constant := 3;
   --  The most interfaces after the first that an argument's list can
   --  have, here (ADR 0012, section 6). Petal ignores any more, and can
   --  still bind the first, with selector 0.

   type Accepted_Record is
      record
         Interface_Name : Slice;
         Transactional  : Boolean := False;
      end record;
   --  One of the later interfaces of an argument's list: its name, and
   --  whether the shell gives the command a version of it to commit.

   type Accepted_Array is array (1 .. Max_Accepts) of Accepted_Record;

   type Argument_Record is
      record
         Name            : Slice;
         Of_Type         : Argument_Type := String_Type;
         Interface_Name  : Slice;
         Mode            : Argument_Mode := In_Mode;
         Transactional   : Boolean := False;
         --  An in interface that is Transactional: the shell gives the
         --  command a version, which the command commits (ADR 0026).
         Place           : Place_Kind := Word_Place;
         Index           : Natural := 0;
         Count_Word      : Natural := 0;
         Has_Default     : Boolean := False;
         Default         : Slice;
         Short_Name      : Character := ' ';
         Has_Short_Value : Boolean := False;
         Short_Value     : Boolean := True;
         Help            : Slice;
         Accept_Count    : Natural := 0;
         Accepts         : Accepted_Array;
         --  The interfaces after the first of a list, in order, for an
         --  interface argument that takes one of several (ADR 0012,
         --  section 6).
         Has_Selector    : Boolean := False;
         Selector_Word   : Natural := 0;
         --  The data word that says which of the list the cap is for: 0
         --  for the first, N for the Nth after it.
         Carries         : Slice;
         --  For a stream, what it carries: the command's type parameter,
         --  or a record and its type id; empty for text (idle#142),
         --  which includes Code_Point.
         Carries_Code_Points : Boolean := False;
         --  The stream names its text as Code_Point (#1724).
         Field_Of        : Slice;
         --  For "field of T", T: a field of the records of the input
         --  that carries T, by name (idle#142).
         Is_View         : Boolean := False;
         --  The argument that the shell passes a bound's view in. It is
         --  never given on the command line (idle#142).
         Result_Cap      : Natural := 0;
         --  For an out argument, the cap of the reply that returns it.
         As_Interface    : Boolean := False;
         --  An argument that defaults to Standard_Output, which the shell
         --  gives as the interface of where the output goes, and not as
         --  its Write cap (#1632).
         Has_Interrupt   : Boolean := False;
         Interrupt_Cap   : Natural := 0;
         --  An in interface whose command takes the signal cap for the
         --  Interrupt of the process that serves it, as this cap, named
         --  after the argument with 'Interrupt (idle's With_Interrupt,
         --  #1579).
      end record;
   --  A command's argument. One with a short name is an option, given by
   --  name; the others are positional, in declaration order.

   type Argument_Array is array (1 .. Max_Arguments) of Argument_Record;

   Max_Results : constant := 4;

   type Result_Record is
      record
         Name           : Slice;
         Interface_Name : Slice;
         Cap_Index      : Natural := 0;
      end record;
   --  An out argument of an interface (ADR 0012): the command returns it
   --  as cap Cap_Index of the reply to its launch call, and nobody gives
   --  it to the command.

   type Result_Array is array (1 .. Max_Results) of Result_Record;

   type Stream_Kind is (Input_Stream, Output_Stream, Error_Stream);

   type Stream_Record is
      record
         Kind        : Stream_Kind := Output_Stream;
         Cap_Index   : Natural := 0;
         Record_Name : Slice;
         --  The record that the stream carries, named by its interface,
         --  as Core.Files.File_Info, or empty for text (#1216). The
         --  metadata gives it, and the record's type id, after the cap.
         Code_Points : Boolean := False;
         --  The metadata names the stream's element as Code_Point, which
         --  is text (ADR 0013, section 3; #1724): Record_Name is empty,
         --  and the stream is passed and bound as any text stream is.
      end record;

   Code_Point_Name : constant String := "Code_Point";
   --  The element of a stream of text, as idle names it in a stream or
   --  carries line (idle#177). It has no type id: a list of Code_Point
   --  has no header (ADR 0048, section 5).

   type Stream_Array is array (1 .. Max_Streams) of Stream_Record;

   type Role_Cap_Kind is
     (Create_Endpoint_Cap, Delete_Cap, Rescind_Cap, Find_Command_Cap,
      Console_Cap, Clock_Service_Cap, Storage_Service_Cap,
      Screen_Service_Cap, Create_Signal_Cap, Handle_Signal_Cap,
      Cap_Set_Service_Cap,
      Package_State_Cap, Package_Library_Cap, Previous_Package_State_Cap,
      Current_Directory_Cap, Current_Fixed_Directory_Cap,
      Current_Writable_Directory_Cap, Named_Directories_Cap,
      Replace_Process_Cap, Timer_Service_Cap, Remote_Hosts_Service_Cap,
      Status_Service_Cap, Resolver_Service_Cap, Http_Service_Cap,
      System_Statistics_Service_Cap, Session_Observer_Service_Cap,
      User_Observer_Service_Cap, Session_Tracer_Service_Cap,
      User_Tracer_Service_Cap,
      Window_Service_Cap, Surface_Service_Cap, Interpreter_Service_Cap,
      Zone_Service_Cap, Zones_Service_Cap, Random_Service_Cap,
      Installed_Service_Cap, User_Packages_Cap,
      Sink_Service_Cap,
      Library_Role_Cap, Other_Role_Cap);
   --  A cap that one of the command's roles needs, other than a stream:
   --  a system cap, a bank for the Storage_Service role, which petal
   --  makes below its own for each command (ADR 0025, #517), the screen
   --  for the Screen_Service role, which petal gives as the null cap
   --  (#582), the cap set server for the Cap_Set_Service role, which
   --  petal gives as the null cap as well (#825), petal's own cap that
   --  makes signal caps for the Create_Signal role (#708, #1280), petal's
   --  own Handle_Signal cap for that role, with which a command ignores
   --  Interrupt (#1663), the
   --  command registry's Commands interface for the Find_Command role
   --  (#460), the console's Terminal for the Console role (#454), the
   --  null cap for the Replace_Process role, since petal holds no
   --  Replacer (#866), the timer server's Timer interface for the
   --  Timer_Service role (#1014, #1280), the network's Remote_Hosts and
   --  Status for the Remote_Hosts_Service and Status_Service roles
   --  (#297, #1188), dns's Resolver for the Resolver_Service role (#300),
   --  http's Network.HTTP for the HTTP_Service role (#1382),
   --  observe's System_Statistics for the System_Statistics_Service role
   --  (#198), an observer of petal's own bank that petal gets for the
   --  command for the Session_Observer_Service role (ADR 0054, section
   --  2), and one of the user's bank for the User_Observer_Service role
   --  (#1446), tracers of the same scopes for the Session_Tracer_Service
   --  and User_Tracer_Service roles (ADR 0083, section 2),
   --  the console's Window_Opener for the session for the
   --  Window_Service role, or the null cap when there is none (#1270), a
   --  surface of the display server that petal opens for the command for
   --  the Surface_Service role, or the null cap when there is no display
   --  server (#1330), petal's own interpreter, the object that runs only
   --  background lines, for the Interpreter_Service role (ADR 0063,
   --  section 8; #1720), the zone of the user's time zone setting for
   --  the Zone_Service role, and the zones process's Time.Zones for the
   --  Zones_Service role, or the null cap when there is none (ADR 0079,
   --  section 5; #2158), the random driver's Entropy.Random for the
   --  Random_Service role, or the null cap when there is none (ADR
   --  0016; #1874), its Entropy.Sink for the Sink_Service role, or the
   --  null cap (#1875), the packages server's Packages.Installed view
   --  of the system's layer for the Installed_Service role, or the null
   --  cap when there is none (ADR 0077, section 2; #2078), the user's
   --  own layer of packages for the User_Packages role, or the null cap
   --  (ADR 0077, section 3; #2083), the shell's
   --  current directory, narrowed to the
   --  role's view, for the three current-directory roles (ADR 0045,
   --  section 2), the session's names server's Directory_Names for the
   --  Named_Directories role (ADR 0045, section 3; #1396), the package's
   --  directory in home/package-state for the
   --  Package_State role (ADR 0040) and in the library for the
   --  Package_Library role (ADR 0060), the state directory of the newest
   --  older major of the command's package, read-only, or the null
   --  directory, for the Previous_Package_State role (ADR 0077, section
   --  9; #2084), another package's directory in the
   --  library for a library role (ADR 0062), or a role the shell does not
   --  supply.

   type Role_Cap_Record is
      record
         Kind      : Role_Cap_Kind := Other_Role_Cap;
         Name      : Slice;
         Cap_Index : Natural := 0;
         Category  : Slice;
         --  The role's category (ADR 0021), empty if it has none. The
         --  authority of a categorised role comes from the rights
         --  broker, and not from petal.
         Optional  : Boolean := False;
         --  The command takes the categorised role as optional: petal asks
         --  for it only under a sudo that covers its category, and gives
         --  the null cap otherwise (ADR 0021, section 3).
         Library   : Slice;
         --  For a Library_Role_Cap, the package whose directory in the
         --  library the role gives, as Language.Raven (ADR 0062). The
         --  metadata gives it, as "library <role> <package>", after the
         --  member's cap line.
         Major     : Slice;
         --  For a Library_Role_Cap, the package's major, as 1, if the
         --  role names one: the metadata's line is then "library <role>
         --  <package> <major>" (ADR 0077, section 9; idle#185). Petal
         --  binds the role to that major's directory, from the packages
         --  server, and to the base system's library/<package> if the
         --  major isn't installed (#2078). Empty if the role names no
         --  major.
         Interface_Name : Slice;
         --  The interface of the cap, as Time.Clock, from the metadata's
         --  "cap <name> <interface> <index>" line, or empty for a
         --  "system" line (#1038).
      end record;

   type Role_Cap_Array is array (1 .. Max_Role_Caps) of Role_Cap_Record;

   type Member_Record is
      record
         Name      : Slice;
         Cap_Index : Natural := 0;
      end record;
   --  The name of a role member's cap in the manifest of a launch call,
   --  which is its role's full name, such as Streams.Standard_Output, and
   --  its place (ADR 0052). The metadata gives it, as "member <name>
   --  <index>", after the stream, system or cap line of the member.

   type Member_Array is array (1 .. Max_Role_Caps) of Member_Record;

   type Signature is
      record
         Valid          : Boolean := False;
         Text           : String (1 .. Max_Text);
         Length         : Natural := 0;
         Name           : Slice;
         Package_Name   : Slice;
         Title          : Slice;
         Version        : Slice;
         Copyright      : Slice;
         Authors        : Slice;
         License        : Slice;
         Help_Footer    : Slice;
         Summary        : Slice;
         Description    : Slice;
         Argument_Count : Natural := 0;
         Arguments      : Argument_Array;
         Result_Count   : Natural := 0;
         Results        : Result_Array;
         --  The command's out arguments of an interface. Parse keeps them
         --  out of Arguments, which are what a launcher gives, and drops
         --  any other out argument.
         Stream_Count   : Natural := 0;
         Streams        : Stream_Array;
         Role_Cap_Count : Natural := 0;
         Role_Caps      : Role_Cap_Array;
         Member_Count   : Natural := 0;
         Members        : Member_Array;
         Type_Parameter : Slice;
         Bound          : Slice;
         --  A command generic over its records: its type parameter, and
         --  the record it is bounded by, if it is (idle#142).
      end record;

   procedure Parse
     (Text   : String;
      Result : out Signature);
   --  The signature in the metadata Text. Result.Valid is False if Text is
   --  not command metadata.

   function Cap_Name
     (Item      : Signature;
      Cap_Index : Natural)
      return String;
   --  The name of cap Cap_Index of the command's launch call: its role
   --  member's, or its cap argument's, or the Interrupt cap of one, or ""
   --  if it has none of them.

   procedure Write_Manifest
     (Item       : Signature;
      Cap_Count  : Natural;
      Word_Count : Natural;
      Manifest   : in out Rose.Launch_Manifests.Writer);
   --  Add to Manifest the names (ADR 0052) of a launch call of the
   --  command that sends caps 0 .. Cap_Count - 1 and data words 0 ..
   --  Word_Count - 1 at their places in Item, and its strings as buffer
   --  items in the order of their places, the strings of its list last. A
   --  cap or word with no name in Item is named so that the command
   --  ignores it.

   function Is_Typed (Stream : Stream_Record) return Boolean
   is (Stream.Record_Name.Last >= Stream.Record_Name.First);
   --  True if Stream carries records, and not text (#1216).

   function Is_Categorised (Role : Role_Cap_Record) return Boolean
   is (Role.Category.Last >= Role.Category.First);
   --  True if Role has a category.

   function Value
     (Item  : Signature;
      Field : Slice)
      return String;
   --  The value of Field, with its escapes replaced.

   function Is_Writable_Directory
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then (Value (Item, Argument.Interface_Name)
                   = "Files.Writable_Directory"
                 or else Value (Item, Argument.Interface_Name)
                           = "Files.Rekinding_Directory"));
   --  True if Argument is an in Writable_Directory, which petal gives its
   --  own writable cap (ADR 0012, section 4), or an in Rekinding_Directory,
   --  which that cap also serves (ADR 0074).

   function Is_In_Directory
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Is_Writable_Directory (Item, Argument)
       or else (Argument.Of_Type = Interface_Type
                and then Argument.Mode = In_Mode
                and then Value (Item, Argument.Interface_Name)
                           = "Files.Directory"));
   --  True if Argument is an in Directory or an in Writable_Directory. It
   --  names a directory, and is bound to the current directory if it is
   --  not given (ADR 0003, section 6; #342).

   function Is_Input_Stream
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Value (Item, Argument.Interface_Name) = "Streams.Reader");
   --  True if Argument is an in Reader (#395; idle#52; #1385). It names a
   --  file, which the shell opens a reader on. The command is given the
   --  Read cap, as it is for the Standard_Input role, and can't tell a
   --  file from standard input.

   function Defaults_To_Standard_Input
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Is_Input_Stream (Item, Argument)
       and then Argument.Has_Default
       and then Value (Item, Argument.Default)
                  = "Streams.Standard_Input");
   --  True if Argument is an in Reader whose default is standard input.
   --  If it is not given, it is the shell's own standard input, or a
   --  pipe. A Reader without a default must be given.

   function Defaults_To_Null
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Argument.Has_Default
       and then Value (Item, Argument.Default) = "null");
   --  True if Argument is an in interface whose default is null
   --  (idle#191, #2301): it may be left out, and then the command is
   --  given the null cap for it, which it tests before it uses the
   --  argument, as florist does for the archive that only install takes
   --  (#2082).

   function Is_Output_Stream
     (Item     : Signature;
      Argument : Argument_Record)
      return Boolean
   is (Argument.Of_Type = Interface_Type
       and then Argument.Mode = In_Mode
       and then Argument.Has_Default
       and then Value (Item, Argument.Default)
                  = "Streams.Standard_Output");
   --  True if Argument is an in Writer whose default is standard output
   --  (idle#142, #1226). It names a file, which the shell writes as it
   --  does for "> FILE", or if it is not given, it is the job's standard
   --  output: the console, or the file that ">" names. The command is
   --  given the Write cap of either.

   function Carries_Records (Argument : Argument_Record) return Boolean
   is (Argument.Carries.Last >= Argument.Carries.First);
   --  True if Argument is a stream that carries records, not text.

   function Carried
     (Item     : Signature;
      Argument : Argument_Record)
      return String;
   --  What a stream that carries records carries: the type parameter, or
   --  the record's name, without its type id.

   function Is_Generic (Item : Signature) return Boolean
   is (Item.Type_Parameter.Last >= Item.Type_Parameter.First);

   function Is_Bounded (Item : Signature) return Boolean
   is (Item.Bound.Last >= Item.Bound.First);

   function Same_Name
     (Item     : Signature;
      Argument : Argument_Record;
      Name     : String)
      return Boolean;
   --  True if Name, as written on the command line, names Argument: case
   --  does not matter, and a hyphen is the same as an underscore.

end Rose.Command_Signatures;
