with Package_Holder;

procedure Rose.Core.Hold_Packages
  (Layer    : in out Rose.Interfaces.Packages.Maintenance
    .Maintenance_Object'Class;
   Archives : in out Rose.Interfaces.Files.Writable_Directory
    .Writable_Directory_Object'Class;
   Library  : in out Rose.Interfaces.Files.Directory
    .Directory_Object'Class)
is
begin
   --  The generated main has given Create_Endpoint to Use_Capabilities
   --  and Standard_Output to Ada.Text_IO. The launch call completes, and
   --  then it runs Package_Holder.Start_Server, which never returns.

   Package_Holder.Create_Server
     (Layer    => Layer.Maintenance_Cap,
      Archives => Archives.Writable_Directory_Cap,
      Library  => Library.Directory_Cap);
end Rose.Core.Hold_Packages;
