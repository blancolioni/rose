with Count_File_Server;

procedure Rose.Core.Count_File
  (Source  : in out Rose.Interfaces.Files.File.File_Object'Class;
   Counted : out Rose.Capabilities.Capability)
is
begin
   --  The generated main serves Counted once the launch call completes.

   Count_File_Server.Create_Server (Source.File_Cap, Counted);
end Rose.Core.Count_File;
