with Rose.Interfaces.Archives.Zip_Archive;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Text.Lines;

package body Rose.Kind_Names is

   use type Rose.Objects.Endpoint_Id;

   type Name_Access is access constant String;

   type Signature_Access is
     access constant Rose.Content_Signatures.Signature;

   type Kind_Record is
      record
         Name      : Name_Access;
         Kind      : Rose.Objects.Endpoint_Id;
         Archive   : Boolean := False;
         Signature : Signature_Access := null;
      end record;

   Text_Name : aliased constant String := "Text.Lines";
   File_Name : aliased constant String := "Files.File";
   List_Name : aliased constant String := "Records.Sequence";
   Zip_Name  : aliased constant String := "Archives.Zip_Archive";

   Zip_Signature : aliased constant Rose.Content_Signatures.Signature :=
     (Length => 4,
      Bytes  => "PK" & Character'Val (5) & Character'Val (6),
      Within => Rose.Content_Signatures.At_End,
      Window => 65_557);
   --  A zip archive's end of central directory record, 22 bytes and a
   --  comment of at most 65,535 (65,557 in all), at the end of the archive.

   Kinds : constant array (Positive range <>) of Kind_Record :=
     ((Text_Name'Access, Rose.Interfaces.Text.Lines.Lines_Interface,
       False, null),
      (File_Name'Access, Rose.Interfaces.Files.File.File_Interface,
       False, null),
      (List_Name'Access, Rose.Interfaces.Records.Sequence.Sequence_Interface,
       False, null),
      (Zip_Name'Access,
       Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface,
       True, Zip_Signature'Access));

   function Find (Kind : Rose.Objects.Endpoint_Id) return Natural;
   --  The index of Kind in Kinds, or 0.

   function Same (Left, Right : String) return Boolean;
   --  Left and Right are the same name, without regard to case.

   ----------
   -- Find --
   ----------

   function Find (Kind : Rose.Objects.Endpoint_Id) return Natural is
   begin
      for I in Kinds'Range loop
         if Kinds (I).Kind = Kind then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   -------------------
   -- Has_Signature --
   -------------------

   function Has_Signature (Kind : Rose.Objects.Endpoint_Id) return Boolean
   is
      Index : constant Natural := Find (Kind);
   begin
      return Index /= 0 and then Kinds (Index).Signature /= null;
   end Has_Signature;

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

   ---------------------------
   -- Iterate_Archive_Kinds --
   ---------------------------

   procedure Iterate_Archive_Kinds
     (Process : not null access procedure
        (Kind : Rose.Objects.Endpoint_Id))
   is
   begin
      for Item of Kinds loop
         if Item.Archive then
            Process (Item.Kind);
         end if;
      end loop;
   end Iterate_Archive_Kinds;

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

   ---------------
   -- Signature --
   ---------------

   function Signature
     (Kind : Rose.Objects.Endpoint_Id)
      return Rose.Content_Signatures.Signature
   is (Kinds (Find (Kind)).Signature.all);

end Rose.Kind_Names;
