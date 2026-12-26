with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls;

with Rose.Interfaces.Packages.Maintenance;

package body Init.Packages is

   function Operation
     (Packages : Rose.Capabilities.Capability;
      Id       : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;
   --  The cap for the operation Id of Packages, or null.

   -------------
   -- Install --
   -------------

   function Install
     (Packages : Rose.Capabilities.Capability;
      Archive  : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Install_Cap : constant Rose.Capabilities.Capability :=
        Operation
          (Packages,
           Rose.Interfaces.Packages.Maintenance.Install_Endpoint);
      Params      : aliased Rose.Invocation.Invocation_Record;
      Failed      : Boolean := True;
   begin
      if Install_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Install_Cap);
         Rose.System_Calls.Send_Cap (Params, Archive);
         Rose.System_Calls.Invoke_Capability (Params);
         Failed := Params.Control.Flags (Rose.Invocation.Error);
         Rose.System_Calls.Delete_Cap (Install_Cap);
      end if;

      if Archive /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Archive);
      end if;
      return not Failed;
   end Install;

   ---------------
   -- Operation --
   ---------------

   function Operation
     (Packages : Rose.Capabilities.Capability;
      Id       : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Invocation.Invocation_Error;
      Caps  : Rose.Capabilities.Capability_Array (1 .. 1);
      Error : Rose.Invocation.Invocation_Error;
   begin
      if Packages = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;
      Rose.System_Calls.Bind (Packages, (1 => Id), Caps, Error);
      return (if Error = Rose.Invocation.OK
              then Caps (1)
              else Rose.Capabilities.Null_Capability);
   end Operation;

end Init.Packages;
