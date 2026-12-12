--  Rose's body of Raven.Paths (#1524), in place of Raven's minimal one
--  (blancolioni/raven#208), which it follows except for where the
--  library is. Stream_IO opens Rose names through Rose.Paths: a file
--  exists if it opens, and a path's directory is what comes before its
--  last '/'.
--
--  Raven's Scheme libraries are installed in library/language-raven, and
--  a command that links Raven declares the library role
--  Language.Raven_Library, which the run-time system names
--  //library/language-raven (ADR 0062). Without the role, reading
--  (scheme base) there fails with Name_Error, which Raven reports as a
--  failed import.

with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;

package body Raven.Paths is

   --------------------------
   -- Containing_Directory --
   --------------------------

   function Containing_Directory (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return (if I = Path'First
                    then "/"
                    else Path (Path'First .. I - 1));
         end if;
      end loop;
      return ".";
   end Containing_Directory;

   ------------
   -- Exists --
   ------------

   function Exists (Path : String) return Boolean is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Open (File, In_File, Path);
      Close (File);
      return True;
   exception
      when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error =>
         return False;
   end Exists;

   -------------------------
   -- Installed_Libraries --
   -------------------------

   function Installed_Libraries return String
   is ("//library/language-raven");

end Raven.Paths;
