with Rose.Capabilities;
with Rose.Objects;
with Rose.Words;

package Init.Calls is

   type Array_Of_Words is
     array (Positive range <>) of Rose.Words.Word;

   type Array_Of_Capabilities is
     array (Positive range <>) of Rose.Capabilities.Capability;

   function Call
     (Cap    : Rose.Capabilities.Capability;
      Data   : Array_Of_Words)
      return Rose.Capabilities.Capability;

   function Call
     (Cap      : Rose.Capabilities.Capability;
      Sent_Cap : Rose.Capabilities.Capability;
      Data     : Array_Of_Words)
      return Rose.Capabilities.Capability;

   function Call
     (Cap    : Rose.Capabilities.Capability;
      Data   : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is (Call (Cap, (1 => Data)));

   procedure Call
     (Cap         : Rose.Capabilities.Capability;
      Data        : Array_Of_Words;
      Result_Caps : out Array_Of_Capabilities);

   procedure Send
     (Cap    : Rose.Capabilities.Capability;
      Data   : Array_Of_Words);

   procedure Send
     (Cap    : Rose.Capabilities.Capability);

   procedure Receive
     (Cap : Rose.Capabilities.Capability);

   procedure Send_Cap
     (Cap      : Rose.Capabilities.Capability;
      Sent_Cap : Rose.Capabilities.Capability;
      Data     : Array_Of_Words);

   procedure Send_String
     (Cap     : Rose.Capabilities.Capability;
      Message : String);

   procedure Send_String
     (Message : String);
   --  Send Message to the console set by Set_Console, or the cap of the
   --  last Send_String with a cap.  Nothing is sent if there is neither.

   procedure Set_Console
     (Cap : Rose.Capabilities.Capability);

   function Find_In_Map
     (Find_Cap : Rose.Capabilities.Capability;
      Key      : String)
      return Rose.Capabilities.Capability;

   function Create_Cap_Set_With
     (Create_Cap_Set  : Rose.Capabilities.Capability;
      Caps            : Array_Of_Capabilities)
      return Rose.Capabilities.Capability;

   function Launch_Boot_Module
     (Cap             : Rose.Capabilities.Capability;
      Module_Index    : Rose.Words.Word;
      Oid             : Rose.Objects.Object_Id;
      Priority        : Rose.Words.Word;
      Create_Endpoint : Rose.Capabilities.Capability;
      Create_Cap_Set  : Rose.Capabilities.Capability;
      Launch_Caps     : Array_Of_Capabilities)
      return Rose.Capabilities.Capability;
   --  Launch a boot module with object id Oid, and return a copy cap for
   --  it, or the null cap if the launch failed.  The module's first cap
   --  is Create_Endpoint.

   procedure Get_Interface
     (Cap            : Rose.Capabilities.Capability;
      Interface_Caps : out Array_Of_Capabilities);
   --  Every cap of the reply to an invocation of Cap, which isn't an
   --  interface's.

   type Array_Of_Endpoint_Ids is
     array (Positive range <>) of Rose.Objects.Endpoint_Id;

   procedure Open_Interface
     (Cap            : Rose.Capabilities.Capability;
      Ids            : Array_Of_Endpoint_Ids;
      Interface_Caps : out Array_Of_Capabilities);
   --  The caps of the operations Ids of the interface whose cap is Cap,
   --  bound by endpoint id (ADR 0075): the I'th of Interface_Caps is the
   --  cap of the I'th id, or null if the interface has no such
   --  operation. Every cap is null if the bind is refused: there is no
   --  asking for caps by position (#2206).

end Init.Calls;
