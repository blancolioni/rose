with Rose.Interfaces.Archives.Zip_Archive;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Text.Lines;

package body Rose.Kind_Names is

   use type Rose.Objects.Endpoint_Id;

   type Name_Access is access constant String;

   type Kind_Record is
      record
         Name    : Name_Access;
         Kind    : Rose.Objects.Endpoint_Id;
         Archive : Boolean := False;
      end record;

   Text_Name : aliased constant String := "Text.Lines";
   File_Name : aliased constant String := "Files.File";
   List_Name : aliased constant String := "Records.Sequence";
   Zip_Name  : aliased constant String := "Archives.Zip_Archive";

   Kinds : constant array (Positive range <>) of Kind_Record :=
     ((Text_Name'Access, Rose.Interfaces.Text.Lines.Lines_Interface, False),
      (File_Name'Access, Rose.Interfaces.Files.File.File_Interface, False),
      (List_Name'Access, Rose.Interfaces.Records.Sequence.Sequence_Interface,
       False),
      (Zip_Name'Access,
       Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface, True));

   function Same (Left, Right : String) return Boolean;
   --  Left and Right are the same name, without regard to case.

   ---------------------
   -- Is_Archive_Kind --
   ---------------------

   function Is_Archive_Kind (Kind : Rose.Objects.Endpoint_Id) return Boolean
   is
   begin
      for Item of Kinds loop
         if Item.Kind = Kind then
            return Item.Archive;
         end if;
      end loop;
      return False;
   end Is_Archive_Kind;

   ---------------
   -- Kind_Name --
   ---------------

   function Kind_Name (Kind : Rose.Objects.Endpoint_Id) return String is
   begin
      if Kind = Rose.Interfaces.Files.File.File_Interface then
         return Text_Name;
      end if;

      for Item of Kinds loop
         if Item.Kind = Kind then
            return Item.Name.all;
         end if;
      end loop;
      return "";
   end Kind_Name;

   -------------
   -- Kind_Of --
   -------------

   function Kind_Of (Name : String) return Rose.Objects.Endpoint_Id is
   begin
      for Item of Kinds loop
         if Same (Item.Name.all, Name) then
            return Item.Kind;
         end if;
      end loop;
      return 0;
   end Kind_Of;

   ----------
   -- Same --
   ----------

   function Same (Left, Right : String) return Boolean is

      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);

   begin
      if Left'Length /= Right'Length then
         return False;
      end if;

      for I in 0 .. Left'Length - 1 loop
         if Lower (Left (Left'First + I)) /= Lower (Right (Right'First + I))
         then
            return False;
         end if;
      end loop;
      return True;
   end Same;

end Rose.Kind_Names;
