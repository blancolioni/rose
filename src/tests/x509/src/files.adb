with Ada.Directories;
with Ada.Streams.Stream_IO;

package body Files is

   use System.Storage_Elements;

   ----------
   -- Read --
   ----------

   function Read (Path : String) return Storage_Array is
      use Ada.Streams;
      Size   : constant Stream_Element_Offset :=
                 Stream_Element_Offset (Ada.Directories.Size (Path));
      Buffer : Stream_Element_Array (1 .. Size);
      Last   : Stream_Element_Offset;
      File   : Stream_IO.File_Type;
      Result : Storage_Array (1 .. Storage_Offset (Size));
   begin
      Stream_IO.Open (File, Stream_IO.In_File, Path);
      Stream_IO.Read (File, Buffer, Last);
      Stream_IO.Close (File);
      if Last /= Size then
         raise Constraint_Error with Path & ": short read";
      end if;
      for I in Buffer'Range loop
         Result (Storage_Offset (I)) := Storage_Element (Buffer (I));
      end loop;
      return Result;
   end Read;

   ----------
   -- Text --
   ----------

   function Text (Item : String) return Storage_Array is
      Result : Storage_Array (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Storage_Offset (I - Item'First + 1)) :=
           Character'Pos (Item (I));
      end loop;
      return Result;
   end Text;

end Files;
