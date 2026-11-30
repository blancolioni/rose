with Kinds_Server;

procedure Rose.Core.Kinds
  (Registry : out Rose.Capabilities.Capability)
is
begin
   Kinds_Server.Create_Server (Registry);
end Rose.Core.Kinds;
