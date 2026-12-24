with Rose.Capabilities;

with Rose.Invocation;
with Rose.Launch_Manifests;
private with Rose.Words;

package Rose.Command_Line.Launch is

   --  The launch invocation of a command (ADR 0002). When the kernel
   --  creates a command's process, it gives it the receive cap of a
   --  command endpoint (Rose.Capabilities.Standard.Command_Endpoint_Cap),
   --  and gives the matching endpoint cap to whoever launched it. The
   --  shell calls that endpoint once, with the command's arguments. The
   --  main that the IDL compiler generates for the command receives the
   --  call, decodes the arguments, calls the command, and replies.
   --
   --  The call names what it sends (ADR 0052): its first buffer item is
   --  a manifest (Rose.Launch_Manifests) that names each cap, data word
   --  and string, in the order sent. A cap is named by its role, such as
   --  Streams.Standard_Output, and an argument by its own name. An
   --  invocation carries at most four caps, so a call with more comes in
   --  parts: the parts before the last have the Continued flag and only
   --  caps, and Receive keeps their caps, in order, before those of the
   --  last part (#234).
   --
   --    caps        the members of the command's roles, and its cap
   --                arguments
   --    data words  Boolean (zero is False), Natural and Positive
   --                arguments, and the number of strings in a
   --                String_List argument
   --    buffer      the manifest, then String arguments, and the strings
   --                of a String_List argument
   --
   --  The main that the IDL compiler generates declares each name, with
   --  the place where the command reads it: a cap index, a data word, or
   --  a buffer item, numbered as if the call sent its declarations in
   --  declaration order, with no manifest (blancolioni/idle#2). Receive
   --  binds the call's names to those places:
   --
   --    * a cap that isn't sent is the null cap;
   --    * an argument that isn't sent takes its default, and if it has
   --      none, the launch fails with "missing argument NAME";
   --    * a name that isn't declared is ignored, and its cap deleted;
   --    * a name that is sent twice fails the launch.
   --
   --  The buffer is a sequence of items, numbered from 1. Each is a
   --  32-bit length, then that many characters, then padding to a
   --  multiple of four bytes.
   --
   --  The reply's first data word is zero if the command completed, and
   --  one if it failed. A reply that completes the call also holds the
   --  command's results: its out and in out scalars in data words 1
   --  onwards, and its cap results as caps from 0, each in declaration
   --  order.
   --
   --  The reply's text goes into the caller's buffer, if the caller lent
   --  it writable, since the command's own buffer goes when the command
   --  ends (#431). When the command fails, the text is its message, and
   --  data word 1 is the message's length. When it completes, the text
   --  is its out and in out strings, as items in the format of the launch
   --  buffer, if they fit.

   Max_Buffer_Length : constant := 4096;
   --  The most argument text a call can carry, and the most result text
   --  a reply can carry.

   Max_Result_Length : constant := 1024;
   --  The longest string result.

   Max_Result_Words : constant := Rose.Invocation.Max_Parameter_Words - 1;
   --  The most scalar results: the reply's first word says that the
   --  command completed (#985).

   Max_Result_Caps : constant := 4;
   --  The most cap results.

   Max_Argument_Caps : constant := Rose.Launch_Manifests.Max_Caps;
   --  The most caps a launch call can bring, in all its parts. A call
   --  with more fails.

   type Launch_Call is limited private;

   procedure Declare_Cap
     (Call     : in out Launch_Call;
      Name     : String;
      Index    : Natural;
      Required : Boolean := False);
   --  Declare a role's cap, or a cap argument, which the command reads as
   --  cap Index. A role's cap that isn't sent is the null cap. A Required
   --  cap argument has no default, and a launch that doesn't send it
   --  fails.

   procedure Declare_Boolean
     (Call : in out Launch_Call;
      Name : String;
      Word : Natural);

   procedure Declare_Boolean
     (Call    : in out Launch_Call;
      Name    : String;
      Word    : Natural;
      Default : Boolean);

   procedure Declare_Natural
     (Call : in out Launch_Call;
      Name : String;
      Word : Natural);

   procedure Declare_Natural
     (Call    : in out Launch_Call;
      Name    : String;
      Word    : Natural;
      Default : Natural);
   --  Declare a scalar argument, or a selector word, which the command
   --  reads as data word Word: with no Default, it is required.

   procedure Declare_String
     (Call : in out Launch_Call;
      Name : String;
      Item : Positive);

   procedure Declare_String
     (Call    : in out Launch_Call;
      Name    : String;
      Item    : Positive;
      Default : String);
   --  Declare a String argument, which the command reads as item Item:
   --  with no Default, it is required.

   procedure Declare_List
     (Call       : in out Launch_Call;
      Name       : String;
      First_Item : Positive;
      Count_Word : Natural);
   --  Declare a String_List argument, which the command reads as items
   --  First_Item onwards, whose number is in data word Count_Word. It
   --  is empty if it isn't sent. The command's lists come after its
   --  strings.

   procedure Receive (Call : in out Launch_Call);
   --  Wait for the launch invocation, and bind its names to those
   --  declared. From now on, the program has no standard streams but
   --  those given to it by the Use_ procedures, and an unhandled
   --  exception fails the call. If the call is wrong, as when it has no
   --  required argument, Receive raises Command_Failed with why.

   function Boolean_Argument
     (Call : Launch_Call;
      Word : Natural)
      return Boolean;

   function Natural_Argument
     (Call : Launch_Call;
      Word : Natural)
      return Natural;

   function Cap_Argument
     (Call  : Launch_Call;
      Index : Natural)
      return Rose.Capabilities.Capability;

   function String_Argument
     (Call : Launch_Call;
      Item : Positive)
      return String;

   function String_List_Argument
     (Call       : Launch_Call;
      First_Item : Positive;
      Count_Word : Natural)
      return String_List;
   --  The list of the strings in items First_Item onwards, whose number is
   --  in data word Count_Word.

   procedure Set_Command_Line
     (Name      : String;
      Arguments : String_List := Empty_List);
   --  Make Name and Arguments what Ada.Command_Line reports. The command's
   --  main calls this before the command, with the full name of the
   --  command and its String_List argument, if it has one (#498).
   --  Complete then fails the command, with the message "exit status N",
   --  if the program has called Ada.Command_Line.Set_Exit_Status with a
   --  status N that is not zero.

   procedure Use_Standard_Input
     (Call      : Launch_Call;
      Cap_Index : Natural);

   procedure Use_Standard_Output
     (Call      : Launch_Call;
      Cap_Index : Natural);

   procedure Use_Standard_Error
     (Call      : Launch_Call;
      Cap_Index : Natural);
   --  Give the stream in cap Cap_Index of Call to Ada.Text_IO. For now, the
   --  shell sends the stream's Read or Write cap, not its interface.

   procedure Use_Role
     (Call      : Launch_Call;
      Name      : String;
      Cap_Index : Natural);
   --  Give the run-time system the role member Name, as the launch call
   --  names it (Streams.Standard_Output, Time.Clock_Service), whose cap
   --  is cap Cap_Index of Call (ADR 0045, section 6). The main that the
   --  IDL compiler generates calls this for each of the command's role
   --  members, and the run-time system keeps the ones it knows and
   --  ignores the rest, so that a new role needs no change to the IDL
   --  compiler. The standard streams go to Ada.Text_IO, as the Use_
   --  procedures above give them. Time.Clock_Service's clock is opened
   --  with Rose.Clock.Open, so that Ada.Calendar.Clock works before the
   --  command's main runs (#1455), and Time.Zone_Service's zone with
   --  Rose.Local_Zone.Open, so that Ada.Calendar's local time is the
   --  zone's (#2157). The current-directory roles and
   --  Files.Named_Directories go to Rose.Paths, which opens files by
   --  name for Ada.Text_IO. The cap stays the command's: the command's
   --  own client of it is unchanged.

   --  What the launch call gave the process, as the command declared it
   --  (#1038): for the holds command, which lists the caps a process
   --  holds, and what it was told each one is. The process learns nothing
   --  here that it wasn't told: the names are its own declarations, and
   --  the caps are the slots that Receive put them in.

   function Declared_Count return Natural;
   --  The number of names the command declared, of every kind.

   function Declared_Name (Index : Positive) return String
     with Pre => Index <= Declared_Count;
   --  The Index'th declared name: a role member, as the launch call names
   --  it (Streams.Standard_Output), or an argument's name.

   function Declared_Cap
     (Index : Positive)
      return Rose.Capabilities.Capability
     with Pre => Index <= Declared_Count;
   --  The cap that the launch call sent for the Index'th declared name,
   --  or the null cap if it is not a cap, or wasn't sent.

   function Launch_Reply_Cap return Rose.Capabilities.Capability;
   --  The reply cap of the launch call, which the command holds until it
   --  replies, or the null cap before Receive.

   procedure Use_Library
     (Call         : Launch_Call;
      Package_Name : String;
      Cap_Index    : Natural);
   --  Give the run-time system a library role (ADR 0062): the directory
   --  of the package Package_Name in the library, whose cap is cap
   --  Cap_Index of Call. The main that the IDL compiler generates calls
   --  this, and not Use_Role, for each member of a role with the Library
   --  aspect. Rose.Paths names it //library/<package>. The cap stays the
   --  command's.

   procedure Boolean_Result
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Boolean);

   procedure Natural_Result
     (Call  : in out Launch_Call;
      Word  : Positive;
      Value : Natural);

   procedure String_Result
     (Call  : in out Launch_Call;
      Item  : Positive;
      Value : String);
   procedure Cap_Result
     (Call  : in out Launch_Call;
      Index : Natural;
      Cap   : Rose.Capabilities.Capability);
   --  Set a result that Complete sends: data word Word, buffer item Item,
   --  or cap Index. String results are set in the order of their items.

   procedure Complete (Call : in out Launch_Call);
   --  Reply that the command completed, with its results.

   procedure Fail
     (Call    : in out Launch_Call;
      Message : String);
   --  Reply that the command failed, with Message.

private

   subtype Launch_Buffer is
     System.Storage_Elements.Storage_Array (1 .. Max_Buffer_Length);

   type Result_Word_Array is
     array (1 .. Max_Result_Words) of Rose.Words.Word;

   type Result_Cap_Array is
     array (0 .. Max_Result_Caps - 1) of Rose.Capabilities.Capability;

   type Argument_Cap_Array is
     array (0 .. Max_Argument_Caps - 1) of Rose.Capabilities.Capability;

   type Argument_Word_Array is
     array (0 .. Rose.Invocation.Max_Parameter_Words - 1) of
       Rose.Words.Word;

   type Launch_Call is limited
      record
         Params        : aliased Rose.Invocation.Invocation_Record;
         Argument_Caps : Argument_Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Argument_Count : Natural := 0;
         --  The caps, at their declared places.
         Words         : Argument_Word_Array := (others => 0);
         --  The data words, at their declared places.
         Buffer        : Launch_Buffer;
         Buffer_Length : System.Storage_Elements.Storage_Count := 0;
         --  The strings, as the items of their declared places.
         Result_Words  : Result_Word_Array := (others => 0);
         Word_Count    : Natural := 0;
         Result_Caps   : Result_Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Cap_Count     : Natural := 0;
         Results       : Launch_Buffer;
         Results_Length : System.Storage_Elements.Storage_Count := 0;
      end record;
   --  The buffer is copied out of the invocation, because the kernel maps
   --  the buffer of each message the process receives, replies included,
   --  at the same place. The declarations are the package's own, since a
   --  process receives one launch call.

end Rose.Command_Line.Launch;
