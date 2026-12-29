with Rose.Capabilities;

package Http_Writer_Server is

   --  The server of Rose.Core.Http_Writer (ADR 0057, section 7): one URL,
   --  written by PUT, served as a Streams.Transactional_Rewritable.

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Service       : Rose.Capabilities.Capability;
      Host          : String;
      Path          : String;
      Anchors       : Rose.Capabilities.Capability;
      Target        : out Rose.Capabilities.Capability);
   --  Keep Service, Host and Path for the request, which Rewrite sends,
   --  and return the target's cap. Raises if Host or Path can't be sent
   --  as they are.

   procedure Start_Server;
   --  Serve the target until it is released, and then end the process.

end Http_Writer_Server;
