with Http_Writer_Server;

procedure Rose.Core.Http_Writer
  (Create_Signal  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Random_Service : in out Rose.Interfaces.Entropy.Random.Random_Object'Class;
   Clock_Service  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Service        : in out
     Rose.Interfaces.Network.Service.Service_Object'Class;
   Host           : String;
   Path           : String;
   Anchors        : in out
     Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   Delete         : Boolean := False;
   Target         : out Rose.Capabilities.Capability;
   Removable      : out Rose.Capabilities.Capability)
is
   pragma Unreferenced (Random_Service, Clock_Service);
begin
   --  The roles' caps are opened by the generated main, as Rose.Random's
   --  service and Rose.Clock's clock, which https uses.
   --  The launch call completes with the target's cap, or with the
   --  removal's for a DELETE, and then the generated main runs
   --  Http_Writer_Server.Start_Server, which ends the process when what
   --  it serves is released.

   Http_Writer_Server.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Service       => Service.Service_Cap,
      Host          => Host,
      Path          => Path,
      Anchors       => Anchors.Readable_Cap,
      Delete        => Delete,
      Target        => Target,
      Removable     => Removable);
end Rose.Core.Http_Writer;
