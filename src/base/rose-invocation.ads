with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Objects;
with Rose.Words;                       use Rose.Words;

package Rose.Invocation
  with SPARK_Mode
is

   pragma Preelaborate;

   pragma Assertion_Policy (Pre => Ignore, Post => Ignore);
   --  The contracts below are proved (make prove), not executed: the
   --  boot servers are built with assertions on against a run-time system
   --  that has no System.Assertions to raise Assert_Failure with.

   --  Invocation flags:
   --    Error         An error occurred while processing request.
   --                  The error type can be found in Words (0)
   --    Send          This is an unprompted send
   --    Receive       This is a request for messages
   --    Reply         This is a reply to an earlier message
   --    Block         Sender is willing to block for reply

   --  Receive + Block: sender will be block until a message is received
   --
   --    Continued     The call is the first part of a longer one: it
   --                  carries caps, and the call that ends it, without
   --                  Continued, carries the rest of them and the words
   --                  and buffer. The receiver keeps the caps, in order,
   --                  and replies with nothing. An invocation carries at
   --                  most four caps, and a command launch call more
   --                  (#234). The kernel does not look at it.
   --
   --    Delete        Delete the invoked cap from the caller's table,
   --                  instead of invoking it (#1022). Any process can
   --                  give up a cap that it holds, of any kind, and
   --                  valid or not: it needs no cap to do it. The kernel
   --                  ignores the rest of the record, and replies.
   --
   --    Open_Call     With Create_Reply_Cap, on an endpoint cap: the
   --                  call returns once the receiver has it, with its
   --                  call number in Identifier, instead of waiting for
   --                  the reply (ADR 0043, section 3; #1068). The reply
   --                  is held by the kernel, and a receive on every
   --                  endpoint returns it, with Reply set and the call
   --                  number in Identifier. A process has at most
   --                  Rose.Limits.Max_Open_Calls open calls; one more
   --                  fails with Request_Would_Block.
   --
   --    Next_Slot     Reply with the least cap number above the invoked
   --                  one that the caller holds, in data word 0, or 0 if
   --                  there is none, instead of invoking it (#1038). The
   --                  invoked number needn't be a cap the caller holds,
   --                  and 0 gives the first. Only the numbers in use are
   --                  told, and nothing of what they hold, so any process
   --                  can ask, with no cap to do it with. The kernel
   --                  ignores the rest of the record.
   --
   --  Delete and Next_Slot are one field, the cap operation, which asks
   --  the kernel to do something with the invoked cap instead of
   --  invoking it: neither set invokes it, Delete alone is Delete,
   --  Next_Slot alone is Next_Slot, and both are Bind (ADR 0075). The
   --  flags keep their names and bits, so that src/asm/ARCH/mp.s and
   --  programs built before Bind are unchanged.
   --
   --    Bind          On an interface cap, which is an endpoint cap whose
   --                  server declared the interface's members
   --                  (Declare_Members, Rose.System_Calls), or one that
   --                  the kernel serves: reply with a cap for each
   --                  endpoint id in the data words, up to four, in the
   --                  same order, or the null cap for an id that isn't a
   --                  member. The server isn't called. A bound cap has the
   --                  interface cap's access, derivation and identifier,
   --                  so that rescinding the interface cap's grant revokes
   --                  it too. Bind fails with Invalid_Operation on an
   --                  endpoint whose server declared no members, and on a
   --                  cap of any other kind, and then the client can't
   --                  open the interface: there is no asking the server
   --                  for caps by position (#2206).

   type Invocation_Flag is
     (Writable_Buffer,
      Send_Buffer,
      No_Trace,
      Error,
      Send,
      Receive,
      Reply,
      Block,
      Create_Reply_Cap,
      Send_Words,
      Recv_Words,
      Send_Caps,
      Recv_Caps,
      Continued,
      Delete,
      Next_Slot,
      Open_Call);

   type Invocation_Flags is array (Invocation_Flag) of Boolean;
   pragma Pack (Invocation_Flags);

   type Invocation_Error is
     (OK,
      Invalid_Capability,
      Out_Of_Capabilities,
      Out_Of_Endpoints,
      Unknown_Request,
      Request_Error,
      No_Access,
      Request_Would_Block,
      Closed,
      Invalid_Endpoint,
      Invalid_Operation,
      Invalid_Object,
      Operation_Not_Implemented,
      Missing_Data,
      Unknown_Error,
      Undefined_Error,
      No_Invoke_Buffer,
      Buffer_Too_Small,
      Exception_Raised,
      Too_Many_Capabilities,
      Too_Many_Words,
      Interrupted,
      Buffer_Too_Large,
      Restarted,
      Pausable,
      Signalled,
      Not_Sent);
   --  No_Invoke_Buffer is reported by the user library, and never by the
   --  kernel, when a process sends text or a storage array without having
   --  set up an invoke buffer (#239). Buffer_Too_Small is reported by the
   --  user library too, when the items of an invocation do not fit in the
   --  invoke buffer (idle#58). Exception_Raised is sent by a generated
   --  server when the handler of an operation raises an exception
   --  (idle#60). Too_Many_Capabilities is reported by the user library,
   --  when a process sends more capabilities than an invocation carries
   --  (idle#101), and Too_Many_Words when it sends more data words
   --  (#985). Interrupted is sent by the kernel, when an Interrupt that
   --  the process handles cancels its call or ends its receive, or
   --  refuses its next one (#1076). Buffer_Too_Large is sent by the
   --  kernel, when a call to another process lends a buffer of more than
   --  Rose.Limits.Max_Buffer_Pages pages, and the call isn't delivered
   --  (#1910). Restarted is sent by the kernel, as the reply to an open
   --  call that a restore ended: no restored process could answer it
   --  (#1068). New values go last, so that the others keep their
   --  numbers.
   --
   --  Pausable, Signalled and Not_Sent are statuses, never errors: they
   --  are in the Error field with the Error flag clear, which otherwise
   --  means nothing (ADR 0006, section 5, as amended by #2482). Pausable,
   --  on a call, makes it pausable; on a receive, it is Wait_Reply, which
   --  waits for the paused call's reply. Signalled, on the return, says
   --  that a signal that the process handles paused the call, and
   --  Not_Sent that it withdrew the call before the server took it: data
   --  word 0 has the signal bits, as in a Signalled message. The kernel
   --  clears the status in every call that it delivers and every reply
   --  that it makes, so only the kernel gives one, and only to a pausable
   --  caller.

   subtype Invocation_Status is Invocation_Error range Pausable .. Not_Sent;

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Object_Id;

   Max_Parameter_Words : constant := 8;
   Max_Capabilities    : constant := 4;
   --  An invocation carries at most eight data words and four
   --  capabilities, and so does its reply (#985, #234). More caps are
   --  sent in a cap set, or one at a time.

   type Parameter_Word_Index is mod Max_Parameter_Words;
   type Capability_Index is mod Max_Capabilities;

   type Parameter_Words is
     array (Parameter_Word_Index) of Rose.Words.Word;

   type Capability_Words is
     array (Capability_Index) of Rose.Capabilities.Capability;

   --  The invocation record's layout follows the machine (ADR 0069
   --  decision 4, #189). The header and control word are the same on
   --  every architecture; the data words are machine words; the caps stay
   --  32-bit slot numbers; and the buffer's address and length are as wide
   --  as an address. That makes the record 80 bytes on i686, and 120 on
   --  x86_64. src/asm/ARCH/mp.s copies the record by these offsets, and
   --  scripts/check-invocation-offsets checks its copies of them.

   Word_Bytes    : constant := Standard'Word_Size / 8;
   Address_Bytes : constant := Standard'Address_Size / 8;
   Data_Offset   : constant := 24;
   Caps_Offset   : constant := Data_Offset + Max_Parameter_Words * Word_Bytes;
   Buffer_Offset : constant := Caps_Offset + Max_Capabilities * 4;
   Record_Bytes  : constant := Buffer_Offset + 2 * Address_Bytes;

   pragma Compile_Time_Error
     (Word'Size /= 8 * Word_Bytes,
      "a data word is not the machine's word");

   type Control_Word_Header is new Word_8;

   type Word_1 is mod 2;

   type Control_Word is
      record
         Flags          : Invocation_Flags  := (others => False);
         Last_Sent_Word : Parameter_Word_Index := 0;
         Last_Recv_Word : Parameter_Word_Index := 0;
         Last_Sent_Cap  : Capability_Index     := 0;
         Last_Recv_Cap  : Capability_Index     := 0;
         Error          : Invocation_Error     := OK;
      end record
     with Size => 32;

   for Control_Word use
      record
         Flags          at 0 range  0 .. 16;
         Last_Sent_Word at 0 range 17 .. 19;
         Last_Recv_Word at 0 range 20 .. 22;
         Last_Sent_Cap  at 0 range 23 .. 24;
         Last_Recv_Cap  at 0 range 25 .. 26;
         Error          at 0 range 27 .. 31;
      end record;

   --  The flags took the reserved bits next to them (#994): Delete bit
   --  14 (#1022), Next_Slot bit 15 (#1038) and Open_Call bit 16, the
   --  last (#1068). A new flag now moves the counts and Error. The
   --  kernel's copy in src/asm/ARCH/mp.s reads the flags and counts by
   --  these bit positions (#892), so a change here must change it too.
   --
   --  Error means something only when Flags (Error) is set. It is in the
   --  control word, so that the kernel copies in only the first two words
   --  of the header (#990, #892). Its five bits allow up to 32 errors:
   --  one more, and Size no longer holds (#692).

   type Invocation_Record is
      record
         Control        : Control_Word;
         Cap            : Rose.Capabilities.Capability := 0;
         Reply_Cap      : Rose.Capabilities.Capability := 0;
         Endpoint       : Rose.Objects.Endpoint_Id     := 0;
         Identifier     : Rose.Objects.Capability_Identifier := 0;
         Data          : Parameter_Words := (others => 0);
         Caps           : Capability_Words := (others => 0);
         Buffer_Address : System.Address := System.Null_Address;
         Buffer_Length  : System.Storage_Elements.Storage_Count := 0;
      end record
     with Size => Record_Bytes * 8;

   --  The layout is fixed for each architecture, because the kernel, every
   --  process and every checkpoint share it. The book's diagram,
   --  doc/rose-book/layouts/capabilities.yaml, is checked against it.

   for Invocation_Record use
      record
         Control        at   0 range  0 .. 31;
         Cap            at   4 range  0 .. 31;
         Reply_Cap      at   8 range  0 .. 31;
         Endpoint       at  12 range  0 .. 63;
         Identifier     at  20 range  0 .. 31;
         Data           at Data_Offset
           range 0 .. Max_Parameter_Words * Word_Bytes * 8 - 1;
         Caps           at Caps_Offset
           range 0 .. Max_Capabilities * 32 - 1;
         Buffer_Address at Buffer_Offset
           range 0 .. Address_Bytes * 8 - 1;
         Buffer_Length  at Buffer_Offset + Address_Bytes
           range 0 .. Address_Bytes * 8 - 1;
      end record;

   type Invocation_Access is access all Invocation_Record;

   function Is_Bind (Control : Control_Word) return Boolean
   is (Control.Flags (Delete) and then Control.Flags (Next_Slot));
   --  True if the cap operation is Bind (ADR 0075).

   function Is_Delete (Control : Control_Word) return Boolean
   is (Control.Flags (Delete) and then not Control.Flags (Next_Slot));

   function Is_Next_Slot (Control : Control_Word) return Boolean
   is (Control.Flags (Next_Slot) and then not Control.Flags (Delete));

   Max_Bind_Ids : constant := Max_Capabilities;
   --  The endpoint ids that one Bind takes: four, which fit in the data
   --  words on i686 too, at two words an id.

   function Waiting (Invocation : Invocation_Record) return Boolean
   is (Invocation.Control.Flags (Block)
       or else Invocation.Control.Flags (Receive));

   function Status (Params : Invocation_Record) return Invocation_Error
   is (if Params.Control.Flags (Error) then OK else Params.Control.Error);
   --  Params's status, Pausable, Signalled or Not_Sent, or OK if it has
   --  none, or has an error instead (#2482).

   procedure Set_Status
     (Params : in out Invocation_Record;
      Status : Invocation_Error)
   with Pre  => Status = OK or else Status in Invocation_Status,
        Post => Rose.Invocation.Status (Params) = Status;
   --  Give Params the status Status, or none if Status is OK. The Error
   --  flag is cleared.

   Object_Fits_In_Word : constant Boolean :=
                           Rose.Objects.Object_Id'Size <= Word'Size;

   Word_64_Words : constant := 64 / Standard'Word_Size;
   --  The data words that a 64-bit value takes (Word_64, Integer_64,
   --  Object_Id, Endpoint_Id): two on i686, the low half first, and one
   --  on x86_64 (ADR 0069, decision 4). A word sent after one is that
   --  many words further on, and the code that idle generates places it
   --  with this (#1770).

   pragma Compile_Time_Error
     (Object_Fits_In_Word /= (Word_64_Words = 1),
      "an object id doesn't take Word_64_Words words");

   function Sent_Word_Count (Params : Invocation_Record) return Natural
   is (if Params.Control.Flags (Send_Words)
       then Natural (Params.Control.Last_Sent_Word) + 1
       else 0);
   --  The number of words that have been sent, which is also how many of
   --  Data are in use: Last_Sent_Word is the index of the last one, and is
   --  not meaningful until Send_Words is set.

   function Sent_Cap_Count (Params : Invocation_Record) return Natural
   is (if Params.Control.Flags (Send_Caps)
       then Natural (Params.Control.Last_Sent_Cap) + 1
       else 0);
   --  The same for the capabilities, and Caps.

   function Sent_Buffer_Length
     (Params : Invocation_Record)
      return System.Storage_Elements.Storage_Count
   is (if Params.Control.Flags (Send_Buffer)
       then Params.Buffer_Length
       else 0);
   --  The length of the buffer that has been sent, or 0 if none was:
   --  Buffer_Address and Buffer_Length are not meaningful until
   --  Send_Buffer is set (#892). A writable buffer sets Send_Buffer too.

   function Sent_Word
     (Params : Invocation_Record;
      Index  : Parameter_Word_Index)
      return Rose.Words.Word
   is (if Natural (Index) < Sent_Word_Count (Params)
       then Params.Data (Index)
       else 0);
   --  Data (Index) if it was sent, and 0 if not: a word that wasn't sent
   --  holds whatever was there before (#892).

   function Sent_Cap
     (Params : Invocation_Record;
      Index  : Capability_Index)
      return Rose.Capabilities.Capability
   is (if Natural (Index) < Sent_Cap_Count (Params)
       then Params.Caps (Index)
       else Rose.Capabilities.Null_Capability);
   --  The same for Caps (Index), and the null cap if it wasn't sent.

   function Object_Id_Words return Positive
   is (if Object_Fits_In_Word then 1 else 2);
   --  How many words Send_Object_Id sends.

   --  The indices that count the words and capabilities sent are modular,
   --  so sending one past the end would wrap around and overwrite the
   --  first, instead of failing.  The preconditions say that there is room.

   procedure Send_Object_Id
     (Params : in out Invocation_Record;
      Oid    : Rose.Objects.Object_Id)
   with
     Pre  => Sent_Word_Count (Params) <= Max_Parameter_Words - Object_Id_Words,
     Post => Sent_Word_Count (Params) =
               Sent_Word_Count (Params'Old) + Object_Id_Words
             and then Params.Control.Flags (Send_Words);

   procedure Send_Word
     (Params : in out Invocation_Record;
      Value  : Rose.Words.Word)
   with
     Pre  => Sent_Word_Count (Params) < Max_Parameter_Words,
     Post => Sent_Word_Count (Params) = Sent_Word_Count (Params'Old) + 1
             and then Params.Data (Params.Control.Last_Sent_Word) = Value
             and then (for all I in Parameter_Word_Index =>
                         (if Natural (I) < Sent_Word_Count (Params'Old)
                          then Params.Data (I) = Params'Old.Data (I)));

   procedure Send_Cap
     (Params : in out Invocation_Record;
      Cap    : Rose.Capabilities.Capability)
   with
     Pre  => Sent_Cap_Count (Params) < Max_Capabilities,
     Post => Sent_Cap_Count (Params) = Sent_Cap_Count (Params'Old) + 1
             and then Params.Caps (Params.Control.Last_Sent_Cap) = Cap
             and then (for all I in Capability_Index =>
                         (if Natural (I) < Sent_Cap_Count (Params'Old)
                          then Params.Caps (I) = Params'Old.Caps (I)));

   function Get_Object_Id
     (Params : Invocation_Record;
      Index  : Parameter_Word_Index)
      return Rose.Objects.Object_Id
   with
     Pre  => Natural (Index) <= Max_Parameter_Words - Object_Id_Words,
     Post => Get_Object_Id'Result =
               Rose.Objects.Object_Id (Params.Data (Index))
               + (if Object_Fits_In_Word then 0
                  else Rose.Objects.Object_Id (Params.Data (Index + 1))
                         * 2 ** 32);
   --  The id in Data (Index) and, if it takes two words, the next.

   procedure Set_Error
     (Params  : in out Invocation_Record;
      Error   : Invocation_Error;
      X, Y, Z : Rose.Words.Word := 0)
   with
     Post => Params.Control.Flags (Rose.Invocation.Error)
             and then Params.Control.Error = Error
             and then Sent_Word_Count (Params) = 4;

   procedure For_Each_Sent_Word
     (Params  : Invocation_Record;
      Process : not null access
        procedure (Value : Rose.Words.Word));

end Rose.Invocation;
