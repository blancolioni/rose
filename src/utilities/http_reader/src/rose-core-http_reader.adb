with Http_Reader_Server;

procedure Rose.Core.Http_Reader
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Service       : in out Rose.Interfaces.Network.Service.Service_Object'Class;
   Host          : String;
   Path          : String;
   Output        : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes with the reader's cap, and then the
   --  generated main runs Http_Reader_Server.Start_Server, which ends
   --  the process when the reader is released.

   Http_Reader_Server.Create_Server
     (Create_Signal => Create_Signal.Cap_Cap,
      Service       => Service.Service_Cap,
      Host          => Host,
      Path          => Path,
      Output        => Output);
end Rose.Core.Http_Reader;
