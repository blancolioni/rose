with Media_Server;

procedure Rose.Core.Media
  (Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Root          : out Rose.Capabilities.Capability)
is
begin
   --  The launch call completes, with the root as its result, and then
   --  the generated main runs Media_Server.Start_Server, which never
   --  returns.

   Media_Server.Create_Server
     (Clock => Clock_Service.Clock_Cap,
      Root  => Root);
end Rose.Core.Media;
