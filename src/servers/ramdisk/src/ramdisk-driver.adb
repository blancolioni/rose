with Ramdisk.Server;

procedure Ramdisk.Driver is
begin
   Ramdisk.Server.Create_Server;
   Ramdisk.Server.Start_Server;
end Ramdisk.Driver;
