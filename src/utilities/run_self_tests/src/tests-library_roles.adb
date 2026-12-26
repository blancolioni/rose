with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Rose.Capabilities;

with Tests.Registry;

package body Tests.Library_Roles is

   function Fail (Message : String) return Boolean;
   --  Write Message after the test's name, and return False.

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": " & Message);
      return False;
   end Fail;

   -----------------------
   -- Library_Role_Test --
   -----------------------

   function Library_Role_Test return Boolean is
      use Ada.Streams;
      use type Rose.Capabilities.Capability;
      Path     : constant String :=
                   "//library/language-leander/modules/Prelude.hs";
      Expected : constant String := "module Prelude";
      File     : Ada.Streams.Stream_IO.File_Type;
      Buffer   : Stream_Element_Array (1 .. 1024);
      Last     : Stream_Element_Offset;
   begin
      Ada.Text_IO.Put ("Library role test");

      if Tests.Registry.Leander_Library
        = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory for Language.Leander_Library");
      end if;

      --  The Prelude's module line may come after a comment.

      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Path);
      Ada.Streams.Stream_IO.Read (File, Buffer, Last);
      Ada.Streams.Stream_IO.Close (File);

      for Start in Buffer'First .. Last - Expected'Length + 1 loop
         declare
            Found : Boolean := True;
         begin
            for I in Expected'Range loop
               if Character'Val
                 (Buffer (Start + Stream_Element_Offset (I - Expected'First)))
                 /= Expected (I)
               then
                  Found := False;
                  exit;
               end if;
            end loop;
            if Found then
               return True;
            end if;
         end;
      end loop;

      return Fail (Path & " has no " & Expected);
   exception
      when Ada.IO_Exceptions.Name_Error =>
         return Fail ("no " & Path);
   end Library_Role_Test;

end Tests.Library_Roles;
