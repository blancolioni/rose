with Null_Stream_Server;

procedure Rose.Core.Null_Stream
  (Clock_Service  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Served         : out Rose.Capabilities.Capability;
   Null_Directory : out Rose.Capabilities.Capability)
is
begin
   Null_Stream_Server.Create_Server
     (Clock_Service.Clock_Cap, Served, Null_Directory);
end Rose.Core.Null_Stream;
