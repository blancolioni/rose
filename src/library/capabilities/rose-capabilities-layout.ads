with Rose.Objects;
with Rose.Words;

package Rose.Capabilities.Layout
  with SPARK_Mode
is

   Capability_Header_Bytes : constant := 8;
   Capability_Layout_Bytes : constant := 16;

   type Capability_Type is
     (Null_Cap,
      Page_Object_Cap,
      Meta_Cap,
      Process_Cap,
      Endpoint_Cap,
      Receive_Cap,
      Interrupt_Cap,
      Kernel_Cap,
      Boot_Cap,
      Copy_Cap,
      Physical_Memory_Cap,
      Account_Cap,
      Page_Table_Cap,
      Reply_Cap,
      Arch_Cap,
      Other_Cap)
     with Size => 4;
   --  Account_Cap has the position of the Create cap, which made a cap
   --  from any layout until #115, so that the types after it keep their
   --  values. It is a cap to a kernel account (ADR 0081; #2365).

   type Capability_Header is
      record
         Cap_Type         : Capability_Type                    := Null_Cap;
         Single_Use       : Boolean                            := False;
         Read_Access      : Boolean                            := False;
         Write_Access     : Boolean                            := False;
         Execution_Access : Boolean                            := False;
         Endpoint         : Rose.Objects.Endpoint_Index        := 0;
         Derivation       : Rose.Objects.Derivation_Id         := 0;
         Rescinded_Count  : Rose.Objects.Rescinded_Count       := 0;
      end record
     with Pack, Size => 64;
   --  Derivation is in the 16 bits that held the identifier, and the
   --  rescinded count has the whole second word (#1228).

   type Capability_Layout is
      record
         Header   : Capability_Header;
         Payload  : Rose.Objects.Object_Id := 0;
      end record
        with Pack, Size => 128;

   Empty_Capability : constant Capability_Layout := (others => <>);

   --  The payload of an endpoint, reply, receive or process capability
   --  names a process: its object id, which is at most 32 bits
   --  (Rose.Objects.Process_Object_Id), is the low half, and the
   --  identifier, which says which of the process's objects the
   --  capability reaches, is the high half (#1228). A port I/O capability
   --  (Arch_Cap) has its own payload, and every other kind of capability
   --  carries a whole object id. Read and write the halves only through
   --  Object_Of, Identifier_Of and With_Identifier.

   function Has_Identifier (Cap_Type : Capability_Type) return Boolean
   is (Cap_Type in Process_Cap | Endpoint_Cap | Receive_Cap | Reply_Cap);

   use type Rose.Objects.Object_Id;

   Identifier_Shift : constant := 2 ** 32;

   function Process_Payload
     (Oid        : Rose.Objects.Object_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Object_Id
   is (Oid mod Identifier_Shift
       + Rose.Objects.Object_Id (Identifier) * Identifier_Shift);
   --  The payload that names the process Oid, and its object Identifier.

   function Object_Of
     (Layout : Capability_Layout)
      return Rose.Objects.Object_Id
   is (if Has_Identifier (Layout.Header.Cap_Type)
       then Layout.Payload mod Identifier_Shift
       else Layout.Payload);
   --  The object that Layout names: for a capability with an identifier,
   --  the payload without it.

   function Identifier_Of
     (Layout : Capability_Layout)
      return Rose.Objects.Capability_Identifier
   is (if Has_Identifier (Layout.Header.Cap_Type)
       then Rose.Objects.Capability_Identifier
              (Layout.Payload / Identifier_Shift)
       else 0);

   function With_Identifier
     (Layout     : Capability_Layout;
      Identifier : Rose.Objects.Capability_Identifier)
      return Capability_Layout
   is (Header  => Layout.Header,
       Payload => Process_Payload (Layout.Payload, Identifier));
   --  Layout, with another identifier. Layout must have one
   --  (Has_Identifier).

   type Endpoint_Payload is
      record
         Object     : Rose.Words.Word_32;
         Identifier : Rose.Objects.Capability_Identifier;
      end record
     with Pack, Size => 64;
   --  The payload of a capability with an identifier, as a record, for the
   --  book's diagram (doc/rose-book/layouts/capabilities.yaml), which is
   --  checked against it. The functions above are the same layout, in
   --  arithmetic, which is what the kernel's proofs reason about.

   function Reply_Capability
     (Object_Id : Rose.Objects.Object_Id;
      Cap_Id    : Rose.Objects.Capability_Identifier;
      Call      : Rose.Objects.Call_Number)
      return Capability_Layout
   is ((Cap_Type        => Reply_Cap,
        Single_Use      => True,
        Rescinded_Count => Rose.Objects.Rescinded_Count (Call),
        others          => <>),
       Process_Payload (Object_Id, Cap_Id));
   --  A reply capability for the call numbered Call of the process
   --  Object_Id. A reply cap is never rescinded, so the second header
   --  word holds the call's number (#1076): read it with Call_Of.

   function Call_Of
     (Layout : Capability_Layout)
      return Rose.Objects.Call_Number
   is (Rose.Objects.Call_Number (Layout.Header.Rescinded_Count))
     with Pre => Layout.Header.Cap_Type = Reply_Cap;
   --  The call that the reply capability Layout answers.

   function Receive_Capability
     (Oid      : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Capability_Layout;

   function Endpoint_Capability
     (Oid        : Rose.Objects.Object_Id;
      Endpoint   : Rose.Objects.Endpoint_Index;
      Identifier : Rose.Objects.Capability_Identifier)
      return Capability_Layout;

end Rose.Capabilities.Layout;
