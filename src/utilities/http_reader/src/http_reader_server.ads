with Rose.Capabilities;

package Http_Reader_Server is

   --  The server of Rose.Core.Http_Reader (ADR 0057, section 4): one HTTP
   --  transfer, whose body it serves as a Releasable_Reader.

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Service       : Rose.Capabilities.Capability;
      Host          : String;
      Path          : String;
      Anchors       : Rose.Capabilities.Capability;
      Output        : out Rose.Capabilities.Capability);
   --  Keep Service, Host and Path for the request, which the first read
   --  sends, and return the reader's cap. Raises if Host or Path can't be
   --  sent as they are.

   procedure Start_Server;
   --  Serve the reader until it is released, and then end the process.

end Http_Reader_Server;
