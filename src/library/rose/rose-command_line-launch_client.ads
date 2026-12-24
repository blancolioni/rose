with Rose.Capabilities;

private with Ada.Finalization;
private with Rose.Invocation;
private with Rose.Launch_Manifests;
private with Rose.Words;

package Rose.Command_Line.Launch_Client is

   --  The launch call of a command (ADR 0002), as the program that
   --  launched it makes it: the caller's half of Rose.Command_Line.Launch.
   --  The client that the user-mode IDL target generates for a command,
   --  <Command>_Client (blancolioni/idle#103), is made of these calls, so
   --  a program calls that client, if it can, and not these.
   --
   --  Each cap and argument is set by its name (ADR 0052): a role's cap by
   --  the role, such as Streams.Standard_Output, and an argument by its
   --  own name. They are sent in the order in which they are set, and
   --  Invoke sends the manifest that names them as the first buffer item
   --  (Rose.Launch_Manifests). A command that doesn't declare a name
   --  ignores it, and one that the call doesn't send takes its default.
   --
   --  The results are read after Invoke. Out strings come back in the
   --  call's buffer, so they must be read before the call is started
   --  again or ends.
   --
   --  Each call has a buffer of its own from Start until it ends, so that
   --  tasks can make calls at once (#2150): the buffers are kept in a
   --  pool, which grows to the most calls that have been made at once.
   type Launch_Call is limited private;

   procedure Start
     (Call     : in out Launch_Call;
      Endpoint : Rose.Capabilities.Capability);
   --  Start a launch call on Endpoint, the command endpoint that
   --  Launch.Launch_Command returned.

   procedure Cap_Argument
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability);
   --  Send Cap as Name, even if it is the null cap. Raises
   --  Constraint_Error if the call has Launch.Max_Argument_Caps caps
   --  already.

   procedure Optional_Cap_Argument
     (Call : in out Launch_Call;
      Name : String;
      Cap  : Rose.Capabilities.Capability);
   --  Send Cap as Name, unless it is the null cap: as a replaceable
   --  server's Previous and Saved are, so that a fresh start sends
   --  neither (Rose ADR 0032).

   procedure Boolean_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : Boolean);

   procedure Natural_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : Natural);
   --  Send Value as Name, in a data word. Raises Constraint_Error if
   --  every data word is in use.

   procedure String_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : String);
   --  Send Value as Name, in a buffer item.

   procedure String_List_Argument
     (Call  : in out Launch_Call;
      Name  : String;
      Value : String_List);
   --  Send the strings of Value as Name: their number in a data word, and
   --  each in a buffer item.

   procedure Invoke (Call : in out Launch_Call);
   --  Make the call. Raises Rose.Interfaces.Objects.Invocation_Error if the
   --  call fails, or if the command fails, with the command's message, if
   --  it sent one, but Rose.Interfaces.Objects.Interrupted if an Interrupt
   --  that this program handles cancelled the call. Raises
   --  Constraint_Error if the arguments don't fit in the buffer.

   function Cap_Result
     (Call  : Launch_Call;
      Index : Natural)
      return Rose.Capabilities.Capability;
   --  The command's cap result Index, or the null cap if it sent none.

   function Boolean_Result
     (Call : Launch_Call;
      Word : Positive)
      return Boolean;

   function Natural_Result
     (Call : Launch_Call;
      Word : Positive)
      return Natural;

   function String_Result
     (Call : Launch_Call;
      Item : Positive)
      return String;
   --  The command's string result Item, or "" if it sent none.

private

   Max_Caps : constant := Rose.Launch_Manifests.Max_Caps;

   type Cap_Array is
     array (0 .. Max_Caps - 1) of Rose.Capabilities.Capability;

   type Word_Array is
     array (0 .. Rose.Invocation.Max_Parameter_Words - 1) of
       Rose.Words.Word;

   type Call_Slot;
   type Slot_Access is access all Call_Slot;
   --  A call's buffer, string items and manifest, from the pool.

   type Launch_Call is new Ada.Finalization.Limited_Controlled with
      record
         Slot       : Slot_Access := null;
         Endpoint   : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Caps       : Cap_Array :=
           (others => Rose.Capabilities.Null_Capability);
         Cap_Count  : Natural := 0;
         Words      : Word_Array := (others => 0);
         Word_Count : Natural := 0;
         Params     : aliased Rose.Invocation.Invocation_Record;
      end record;

   overriding procedure Finalize (Call : in out Launch_Call);
   --  Give the call's slot back to the pool.

end Rose.Command_Line.Launch_Client;
