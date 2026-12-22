with Zip_View_Server;

procedure Rose.Core.Zip_View
  (Source  : in out Rose.Interfaces.Files.File.File_Object'Class;
   Archive : out Rose.Capabilities.Capability)
is
begin
   Zip_View_Server.Create_Server
     (Source => Source.File_Cap,
      View   => Archive);
end Rose.Core.Zip_View;
