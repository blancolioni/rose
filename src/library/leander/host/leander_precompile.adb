--  Compile Leander modules to images when Rose is built (#1560), so that
--  the leander command can load its standard library from images rather
--  than compile it on its first run, which needs more memory than a small
--  Rose machine has.
--
--  leander_precompile SHARE MODULE...
--
--  SHARE is a directory with the modules in SHARE/modules, which is where
--  Leander looks for an imported module (Leander.Resources). Each MODULE
--  is a source's path below SHARE/modules, such as Data/Map.hs, and its
--  image is written beside it, with the extension skix. The modules are
--  compiled in the order given: one that another imports should come
--  first, so that the importer is built from its image.
--
--  An image records its source by its simple name, size and contents
--  (blancolioni/leander, image version 10), so it is the image of the
--  same file installed in //library/language-leander/modules on Rose.
--
--  Fails, with a message on standard error and a failure status, if a
--  module can't be compiled.

with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Text_IO;

with Leander;
with Leander.Resources;

procedure Leander_Precompile is

   use Ada.Command_Line;

   Core_Size : constant := 1024 * 1024;
   --  Cells in each machine, as Leander's own driver has by default.

begin
   if Argument_Count < 2 then
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "usage: leander_precompile SHARE MODULE...");
      Set_Exit_Status (Failure);
      return;
   end if;

   Leander.Resources.Set_Resource_Path (Argument (1) & "/");

   for Index in 2 .. Argument_Count loop
      declare
         Source : constant String :=
                    Argument (1) & "/modules/" & Argument (Index);
         Image  : constant String :=
                    Ada.Directories.Compose
                      (Ada.Directories.Containing_Directory (Source),
                       Ada.Directories.Base_Name (Source),
                       "skix");
         H      : Leander.Handle := Leander.Create (Core_Size);
      begin
         --  Compiled, even if there is an image already: an image can't
         --  be written from one.
         H.Load_Module (Source, From_Source => True);
         H.Dump_Module (Image, Source, H.Current_Environment);
         H.Close;
         Ada.Text_IO.Put_Line ("leander_precompile: wrote " & Image);
      exception
         when E : others =>
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error,
               "leander_precompile: " & Source & ": "
               & Ada.Exceptions.Exception_Information (E));
            Set_Exit_Status (Failure);
            return;
      end;
   end loop;
end Leander_Precompile;
