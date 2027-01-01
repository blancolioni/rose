with Interfaces;

with System;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.Words;

package Rose.System_Calls is

   type Sent_Words_Array is array (Positive range <>) of Rose.Words.Word;
   No_Sent_Words : Sent_Words_Array (1 .. 0);

   subtype Sent_Caps_Array is Rose.Capabilities.Capability_Array;
   No_Sent_Caps : Sent_Caps_Array (1 .. 0);

   type Invocation_Flag_Array is
     array (Positive range <>) of Rose.Invocation.Invocation_Flag;

   procedure Invoke_Capability
     (Item : aliased in out Rose.Invocation.Invocation_Record);
   --  If Item already has an error that a send routine set, it returns
   --  without entering the kernel and Item keeps that error:
   --  No_Invoke_Buffer, Buffer_Too_Small, Too_Many_Capabilities if
   --  Send_Cap had no room for another cap, or Too_Many_Words if
   --  Send_Word had no room for another word.

   type Call_Hook is access procedure
     (Params  : in out Rose.Invocation.Invocation_Record;
      Handled : out Boolean);

   procedure Set_Call_Hook (Hook : Call_Hook);
   --  Give Hook each call that Invoke_Capability makes and waits for the
   --  reply to: one that sends with Block and Create_Reply_Cap, and
   --  doesn't receive, reply or make an open call. If Hook sets Handled,
   --  it has made the call, and Params has the reply; if not,
   --  Invoke_Capability makes the call. Rose.Threads sets it, so that a
   --  call waits only in the thread that makes it (#363).

   procedure Invoke
     (Cap       : Rose.Capabilities.Capability;
      Flags     : Invocation_Flag_Array;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array);

   procedure Invoke_Blocking_Send
     (Cap       : Rose.Capabilities.Capability;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array);

   procedure Invoke_Reply
     (Cap       : Rose.Capabilities.Capability;
      In_Words  : Sent_Words_Array;
      In_Caps   : Sent_Caps_Array;
      Out_Words : out Sent_Words_Array;
      Out_Caps  : out Sent_Caps_Array);

   procedure Send_Text
     (Params : in out Rose.Invocation.Invocation_Record;
      Text   : String);

   procedure Send_Storage_Array
     (Params   : in out Rose.Invocation.Invocation_Record;
      Storage  : System.Storage_Elements.Storage_Array;
      Writable : Boolean);

   --  Several strings and arrays travel in the one invoke buffer as
   --  items (idle#58): each is its length in four bytes, little-endian,
   --  then its bytes, padded to a multiple of four. A client starts the
   --  items and sends each in turn, and a server finds each by its index.

   procedure Start_Items
     (Params : in out Rose.Invocation.Invocation_Record);

   procedure Send_Text_Item
     (Params : in out Rose.Invocation.Invocation_Record;
      Text   : String);

   procedure Send_Storage_Item
     (Params  : in out Rose.Invocation.Invocation_Record;
      Storage : System.Storage_Elements.Storage_Array);

   type Buffer_Item is
      record
         Address : System.Address := System.Null_Address;
         Length  : System.Storage_Elements.Storage_Count := 0;
      end record;

   function Get_Buffer_Item
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Positive)
      return Buffer_Item;
   --  The item Index of the buffer of Params, or an empty one if there is
   --  no such item.

   procedure Send_Cap
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability);
   --  If Params already holds as many caps as an invocation carries, it
   --  gets the error Too_Many_Capabilities instead (idle#101).

   procedure Send_Caps
     (Params : in out Rose.Invocation.Invocation_Record;
      Caps   : Rose.Capabilities.Capability_Array);
   --  Send Caps with the call in Params, which has none yet, however many
   --  there are. An invocation carries at most four, so all but the last
   --  four or fewer go first, four at a time, in calls to Params.Cap with
   --  the Continued flag, which the receiver answers with nothing (#234).
   --  If one of them fails, Params gets its error and is not sent.

   procedure Send_Buffer
      (Params   : in out Rose.Invocation.Invocation_Record;
       Bytes    : System.Storage_Elements.Storage_Count;
       Buffer   : System.Address;
       Writable : Boolean);

--     procedure Receive_Buffer
--       (Params   : in out Rose.Invocation.Invocation_Record;
--        Buffer   : System.Address;
--        Writable : Boolean);

   procedure Expect_Buffer
     (Params : in out Rose.Invocation.Invocation_Record);
   --  Params, a receive, expects the sender's buffer, if it has one. The
   --  kernel gives a process the buffer of a message it receives only if
   --  it receives with Send_Buffer set (#2), and Params.Buffer_Address and
   --  Params.Buffer_Length then describe the buffer that arrived.

   procedure Receive_Buffer
     (Params : in out Rose.Invocation.Invocation_Record);

   procedure Receive_Buffer
     (Params     : in out Rose.Invocation.Invocation_Record;
      Max_Length : System.Storage_Elements.Storage_Count);

   procedure Copy_Received_Buffer
     (Max_Bytes : System.Storage_Elements.Storage_Count;
      To        : System.Address);

   procedure Copy_Storage_Array
     (Params    : Rose.Invocation.Invocation_Record;
      To        : out System.Storage_Elements.Storage_Array;
      Last      : out System.Storage_Elements.Storage_Count);

   function Copy_Received_Caps
     (Params    : Rose.Invocation.Invocation_Record;
      Start     : Rose.Invocation.Capability_Index;
      To        : in out Rose.Capabilities.Capability_Array)
      return Natural;

   procedure Copy_Text
     (Params   : Rose.Invocation.Invocation_Record;
      Count    : Natural;
      To       : out String;
      Last     : out Natural);

   function Get_Word
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Rose.Words.Word
   is (Rose.Invocation.Sent_Word (Params, Index));
   --  The word at Index, for the IDL type Word: one data word, as wide as
   --  the machine's word (ADR 0069, #188). A word that wasn't sent reads
   --  as 0.

   function Get_Word_32
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
     return Rose.Words.Word_32;

   function Get_Word_64
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Rose.Words.Word_64;

   function Get_Integer_32
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Standard.Interfaces.Integer_32;
   --  The word at Index as a two's complement value, for the IDL type
   --  Integer_32 (blancolioni/idle#68).

   function Get_Integer_64
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Standard.Interfaces.Integer_64;
   --  The words from Index as a two's complement value, for the IDL type
   --  Integer_64. It takes the same words as Get_Word_64.

   function Get_Object_Id
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Rose.Invocation.Parameter_Word_Index)
      return Rose.Objects.Object_Id
   is (Rose.Objects.Object_Id (Get_Word_64 (Params, Index)));

   procedure Initialize_Send
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability);

   procedure Initialize_Open_Call
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability);
   --  As Initialize_Send, for an open call (ADR 0043, section 3; #1068):
   --  Invoke_Capability returns once the server has the call, with Reply
   --  and Open_Call set, and Call_Number (Params) is then its number. A
   --  kernel cap makes no open call: it answers at once, and its reply
   --  doesn't have Open_Call (#363). The reply comes later, to
   --  a receive on every endpoint, with Reply set and the same number.
   --  The call fails with Request_Would_Block if the process already has
   --  Rose.Limits.Max_Open_Calls open calls.

   function Call_Number
     (Params : Rose.Invocation.Invocation_Record)
      return Rose.Objects.Call_Number
   is (Rose.Objects.Call_Number (Params.Identifier));
   --  The number of the open call that Params made, or that the reply in
   --  Params answers (#1068).

   procedure Initialize_Receive
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability);

   procedure Initialize_Reply
     (Params : in out Rose.Invocation.Invocation_Record;
      Cap    : Rose.Capabilities.Capability);

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Natural);

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word_32);

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word);

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Rose.Words.Word_64);
   --  If Params already holds as many words as an invocation carries, it
   --  gets the error Too_Many_Words instead of wrapping around (#985).
   --  The same goes for the other Send_Word procedures.

   procedure Send_Integer_32
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Standard.Interfaces.Integer_32);
   --  Send Value in one word, as its two's complement.

   procedure Send_Integer_64
     (Params : in out Rose.Invocation.Invocation_Record;
      Value  : Standard.Interfaces.Integer_64);
   --  Send Value as Send_Word sends a Word_64, as its two's complement.

   procedure Send_Endpoint
     (Params   : in out Rose.Invocation.Invocation_Record;
      Endpoint : Rose.Objects.Endpoint_Id);

   procedure Send_Object_Id
     (Params : in out Rose.Invocation.Invocation_Record;
      Oid    : Rose.Objects.Object_Id);

   procedure Send_Storage_Offset
     (Params : in out Rose.Invocation.Invocation_Record;
      Offset : System.Storage_Elements.Storage_Offset);

   procedure Send_Error
     (Params : in out Rose.Invocation.Invocation_Record;
      Error  : Rose.Invocation.Invocation_Error);

   procedure Receive_Words
     (Params : in out Rose.Invocation.Invocation_Record;
      Count  : Natural);

   procedure Receive_Caps
     (Params : in out Rose.Invocation.Invocation_Record;
      Count  : Natural);

   function Create_Endpoint_Capability return Rose.Capabilities.Capability;
   function Delete_Cap_Capability return Rose.Capabilities.Capability;
   function Rescind_Cap_Capability return Rose.Capabilities.Capability;
   --  The process's caps for creating endpoints and for rescinding caps:
   --  the ones given to Use_Capabilities, and a null cap for the others.
   --  Delete_Cap_Capability is retired, and always null (#1023):
   --  Delete_Cap below doesn't need it (#1022).

   procedure Delete_Cap (Cap : Rose.Capabilities.Capability);
   --  Delete Cap from the process's table, by invoking it with the Delete
   --  flag (#1022). Any process can, with no cap to delete with. Nothing
   --  happens if Cap is null.

   procedure Rescind_Cap (Cap : Rose.Capabilities.Capability);
   --  Rescind Cap. Nothing happens if Cap is null, or if the process has
   --  no cap to rescind with.

   function Next_Slot
     (After : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  The least cap number above After that the process holds, or the
   --  null cap if there is none, from the kernel's Next_Slot flag
   --  (#1038). Next_Slot (0) is the first. It says which numbers are in
   --  use, and nothing of what they hold.

   type Endpoint_Id_Array is
     array (Positive range <>) of Rose.Objects.Endpoint_Id;

   procedure Bind
     (Interface_Cap : Rose.Capabilities.Capability;
      Ids           : Endpoint_Id_Array;
      Caps          : out Rose.Capabilities.Capability_Array;
      Error         : out Rose.Invocation.Invocation_Error);
   --  Bind the operations Ids of the interface whose cap is Interface_Cap
   --  (ADR 0075): Caps (I) is the cap of the I'th id, or null if the
   --  interface has no such member. The server isn't called. Error is
   --  OK, or Invalid_Operation if the server declared no members or the
   --  kernel can't bind the cap, and then every cap is null: there is no
   --  asking the server for caps by position (#2206). Ids has 1 to
   --  Rose.Invocation.Max_Bind_Ids ids, and Caps as many elements; the
   --  rest are ignored.

   procedure Bind_Caps
     (Interface_Cap : Rose.Capabilities.Capability;
      Ids           : Endpoint_Id_Array;
      Caps          : out Rose.Capabilities.Capability_Array);
   --  Bind every one of Ids, Max_Bind_Ids to a call: the I'th cap of
   --  Caps is that of the I'th id, or null if the interface has no such
   --  member. If a bind is refused, every cap is null. Caps has as many
   --  elements as Ids; the rest of the longer is ignored.

   function Bound_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;
   --  The cap of the operation Id of the interface whose cap is
   --  Interface_Cap, from Bind_Caps: null if there is none.

   function Ancestor_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Ancestor      : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;
   --  The interface cap of the ancestor whose interface id is Ancestor,
   --  of the interface whose cap is Interface_Cap, as a generated
   --  client's conversion asks the server for it (#2206): null if the
   --  interface has no such ancestor, or the invocation fails.

   Max_Declared_Members : constant :=
     Rose.Invocation.Max_Parameter_Words / Rose.Invocation.Word_64_Words
     - 1;
   --  The members that one Declare_Members names: three on i686, and
   --  seven on x86_64.

   procedure Declare_Members
     (Interface_Id : Rose.Objects.Endpoint_Id;
      Members      : Endpoint_Id_Array;
      Error        : out Rose.Invocation.Invocation_Error);
   --  Declare Members to be members of the interface Interface_Id, so
   --  that clients can bind them (ADR 0075, section 2), through the
   --  process's Create_Endpoint cap. The process must have registered
   --  every one of them, or Error is Invalid_Endpoint and none is
   --  declared. Error is Invalid_Capability if the process has no
   --  Create_Endpoint cap, Request_Would_Block if the kernel has no room
   --  for the process's member sets yet, and OK if they were declared.
   --  The interface can be bound once it has been declared, even with no
   --  members. Members has at most Max_Declared_Members ids; the rest
   --  are ignored.

   procedure Use_Capabilities
     (Create_Endpoint, Delete_Cap, Rescind_Cap : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability;
      Create_Signal : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability;
      Handle_Signal : Rose.Capabilities.Capability
      := Rose.Capabilities.Null_Capability);
   --  The process's caps for creating endpoints, for rescinding caps,
   --  for making signal caps, and for saying which named signals it
   --  handles (#1075). Only the caps that are not null are
   --  recorded, so a process can give them in more than one call. A local
   --  cap that has not been given is null (#399, #826). Delete_Cap is
   --  retired, and ignored (#1023): a program built for 0.4.0 may still
   --  give it.

   function Create_Signal_Capability return Rose.Capabilities.Capability;
   --  The Create_Signal cap given to Use_Capabilities, or null.

   function Handle_Signal_Capability return Rose.Capabilities.Capability;
   --  The Handle_Signal cap given to Use_Capabilities, or null, which a
   --  launcher gives to the commands that have the Handle_Signal role
   --  (#1663).

   function Create_Signal_Cap
     (Bit : Natural)
      return Rose.Capabilities.Capability;
   --  A new signal cap for the process's own signal Bit, 8 to 31 (ADR
   --  0006, #708). Invoking it sets the bit, which the process is told of
   --  when it next receives (Rose.Server.Set_Signal_Handler), and never
   --  waits. Null if the process has no Create_Signal cap, or the kernel
   --  refuses.

   function Handle_Named_Signal
     (Bit : Natural)
      return Boolean;
   --  Tell the kernel that the process handles the named signal Bit
   --  (Rose.Signals; ADR 0006, section 2; #1075), so that a signal cap
   --  for it sets the bit instead of taking its default action. True if
   --  the kernel agrees; False if the process has no Handle_Signal cap,
   --  or the kernel refuses, as it does for Restored, which is handled
   --  by registering its endpoint (#1077).

   function Ignore_Named_Signal
     (Bit : Natural)
      return Boolean;
   --  Tell the kernel that the process ignores the named signal Bit
   --  (#1663): a signal cap for it does nothing, so that it neither ends
   --  the process nor cuts short its calls. True if the kernel agrees;
   --  False if the process has no Handle_Signal cap, or the kernel
   --  refuses, as it does for Restored. Terminate can never be ignored.
   --  A command asks for this with the Ignores aspect, and its generated
   --  main calls it.

   function Take_Interrupt return Boolean;
   --  True if an Interrupt has reached the process since it last took
   --  one, and take it: its next blocking invocation isn't refused with
   --  Interrupted, and its handler isn't told at its next receive. It
   --  never waits. A process that handles Interrupt and computes without
   --  invoking anything calls it now and then, to stop cleanly (ADR 0006,
   --  section 4; #1664). False if the process has no Handle_Signal cap.

   function Suspend_Self return Boolean;
   --  Take Stop's default action now: the process is suspended, and this
   --  returns when it is continued (ADR 0006, section 3; #1622). A
   --  process that handles Stop calls it when its handler has tidied up,
   --  since it doesn't hold the Suspend cap that its launcher does. True
   --  once it has been continued; False at once if the process has no
   --  Handle_Signal cap, or the kernel refuses.

   procedure Use_Buffer
     (Buffer_Address : System.Address;
      Buffer_Size    : System.Storage_Elements.Storage_Count);

   function Have_Buffer return Boolean;

   function Buffer_Address return System.Address;
   function Buffer_Length return System.Storage_Elements.Storage_Count;
   --  The buffer given to Use_Buffer, so that it can be put back after
   --  being replaced.

end Rose.System_Calls;
