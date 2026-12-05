with Rose.Capabilities;

package Http_Server is

   --  The server of Rose.Core.Http (ADR 0057, section 3): Network.HTTP,
   --  the scheme objects that Get_Scheme makes, and the URL objects that
   --  their Get_Readable makes, each a Streams.Readable whose readers are
   --  transfers in http_reader processes (section 4).

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Reader_Launch : Rose.Capabilities.Capability;
      Service       : out Rose.Capabilities.Capability);
   --  Keep Create_Signal and Reader_Launch, which each transfer needs,
   --  and return the Network.HTTP cap.

   procedure Start_Server;
   --  Serve, for good.

end Http_Server;
