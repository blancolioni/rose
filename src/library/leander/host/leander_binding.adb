--  Write the Ada binding of a Leander module when Rose is built (ADR 0065,
--  section 2), as leander --ada-binding does: Leander's own driver isn't
--  built for the build machine (leander_host.gpr).
--
--  leander_binding SHARE SOURCE PACKAGE DIRECTORY
--
--  SHARE is a directory with Leander's library in SHARE/modules, where
--  the module's imports are found (Leander.Resources). SOURCE is the
--  module's path, PACKAGE the name of the Ada package to write, and
--  DIRECTORY where its spec and body go, which is made if it isn't there.
--
--  Fails, with a message on standard error and a failure status, if the
--  module doesn't compile or can't be bound.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Text_IO;

with Leander.Bindings;
with Leander.Resources;

procedure Leander_Binding is

   use Ada.Command_Line;

   Core_Size : constant := 1024 * 1024;
   --  Cells in the machine, as leander_precompile has.

begin
   if Argument_Count /= 4 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: leander_binding SHARE SOURCE PACKAGE DIRECTORY");
      Set_Exit_Status (Failure);
      return;
   end if;

   Leander.Resources.Set_Resource_Path (Argument (1) & "/");
   Leander.Bindings.Write
     (Source_Path  => Argument (2),
      Package_Name => Argument (3),
      Directory    => Argument (4),
      Core_Size    => Core_Size);
   Ada.Text_IO.Put_Line
     ("leander_binding: wrote " & Argument (3) & " in " & Argument (4));

exception
   when E : Leander.Bindings.Binding_Error =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "leander_binding: " & Argument (2) & ": "
         & Ada.Exceptions.Exception_Message (E));
      Set_Exit_Status (Failure);
end Leander_Binding;
