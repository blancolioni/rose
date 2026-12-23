with Rose.Capabilities.Layout;

package Rose.Kernel.Capabilities.Endpoint is

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

   procedure Bind
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);
   --  Bind (ADR 0075) on Cap, an endpoint cap: the caps of the members of
   --  its interface, if its server declared them.

end Rose.Kernel.Capabilities.Endpoint;
