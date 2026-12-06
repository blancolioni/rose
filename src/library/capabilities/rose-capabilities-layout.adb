package body Rose.Capabilities.Layout
  with SPARK_Mode
is

   -------------------------
   -- Endpoint_Capability --
   -------------------------

   function Endpoint_Capability
     (Oid        : Rose.Objects.Object_Id;
      Endpoint   : Rose.Objects.Endpoint_Index;
      Identifier : Rose.Objects.Capability_Identifier)
      return Capability_Layout
   is
   begin
      return Capability_Layout'
        (Header  => Capability_Header'
           (Cap_Type    => Endpoint_Cap,
            Endpoint    => Endpoint,
            others      => <>),
         Payload => Process_Payload (Oid, Identifier));
   end Endpoint_Capability;

   ------------------------
   -- Receive_Capability --
   ------------------------

   function Receive_Capability
     (Oid      : Rose.Objects.Object_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Capability_Layout
   is
   begin
      return Capability_Layout'
        (Header  => Capability_Header'
           (Cap_Type    => Receive_Cap,
            Endpoint    => Endpoint,
            others      => <>),
         Payload => Process_Payload (Oid, 0));
   end Receive_Capability;

end Rose.Capabilities.Layout;
