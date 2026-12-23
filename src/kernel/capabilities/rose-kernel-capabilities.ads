with Rose.Capabilities.Layout;
with Rose.Invocation;
with Rose.Objects;

package Rose.Kernel.Capabilities is

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

   procedure Bind
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);
   --  Answer the Bind cap operation on Cap, an interface cap that the
   --  current process holds, with the caps of the members whose endpoint
   --  ids Params sends (ADR 0075, Rose.Invocation).

private

   function Sent_Id_Count
     (Params : Rose.Invocation.Invocation_Record)
      return Natural
   is (Rose.Invocation.Sent_Word_Count (Params)
       / Rose.Invocation.Word_64_Words);
   --  How many endpoint ids Params sends, at Word_64_Words words each.

   function Sent_Id
     (Params : Rose.Invocation.Invocation_Record;
      Index  : Natural)
      return Rose.Objects.Endpoint_Id
     with Pre => Index < Sent_Id_Count (Params);
   --  The endpoint id that Params sends at Index, from 0: in one word on
   --  x86_64, and in two on i686, the low half first.

   type Bound_Caps is
     array (Rose.Invocation.Capability_Index)
     of Rose.Capabilities.Layout.Capability_Layout;

   type Bound_Flags is
     array (Rose.Invocation.Capability_Index) of Boolean;

   procedure Reply_Bound
     (Params  : Rose.Invocation.Invocation_Access;
      Count   : Positive;
      Layouts : Bound_Caps;
      Found   : Bound_Flags)
     with Pre => Count <= Rose.Invocation.Max_Bind_Ids;
   --  Reply to the Bind in Params with Count caps: a new cap in the
   --  current process for each Layouts (I) that is Found, and the null
   --  cap for each that isn't, in order. If the process has no room for
   --  them, it gets none, and the reply is Out_Of_Capabilities.

end Rose.Kernel.Capabilities;
