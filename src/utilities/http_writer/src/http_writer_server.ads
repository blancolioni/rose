with Rose.Capabilities;

package Http_Writer_Server is

   --  The server of Rose.Core.Http_Writer: one URL, written by PUT and
   --  served as a Streams.Transactional_Rewritable (ADR 0057, section 7),
   --  or removed by DELETE and served as a Common.Releasable_Removable
   --  (section 8).

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Service       : Rose.Capabilities.Capability;
      Host          : String;
      Path          : String;
      Anchors       : Rose.Capabilities.Capability;
      Delete        : Boolean;
      Target        : out Rose.Capabilities.Capability;
      Removable     : out Rose.Capabilities.Capability);
   --  Keep Service, Host and Path for the request. Without Delete, return
   --  the target's cap, whose Rewrite sends a PUT, and a null Removable;
   --  with Delete, return the removal's cap, whose Remove sends a DELETE,
   --  and a null Target. Raises if Host or Path can't be sent as they
   --  are.

   procedure Start_Server;
   --  Serve the target or the removal until it is released, and then end
   --  the process.

end Http_Writer_Server;
