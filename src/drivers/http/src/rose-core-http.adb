with Http_Server;

procedure Rose.Core.Http
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Reader_Launch : in out Rose.Interfaces.Processes.Launch
     .Launch_Object'Class;
   Service       : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the Network.HTTP cap, and then the
   --  generated main runs Http_Server.Start_Server, which never returns.

   Http_Server.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Reader_Launch => Reader_Launch.Launch_Cap,
      Service       => Service);
end Rose.Core.Http;
