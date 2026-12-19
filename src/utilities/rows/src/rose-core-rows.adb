with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Command_Line;
with Rose.Objects;

with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.Kinded_Directory.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Records.Sequence.Client;

procedure Rose.Core.Rows
  (Name      : String;
   Field     : String := "";
   Directory : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is
   use type Rose.Interfaces.Files.Directory.File_Kind;
   use type Rose.Objects.Endpoint_Id;

   Index : constant Natural := Directory.Find_Entry (Name);

   procedure Fail (Message : String)
     with No_Return;
   --  Fail the launch call with Message.

   function Hex_Image (Id : Rose.Objects.Endpoint_Id) return String;
   --  Id as 16#XXXX_XXXX_XXXX_XXXX#, as interfaces/endpoint-ids.txt
   --  writes it.

   function Is_Record_File return Boolean;
   --  True if the file at Index is of Records.Sequence's kind (ADR 0047,
   --  section 1).

   function Trim (Image : String) return String;
   --  Image without its leading space, if it has one.

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   ---------------
   -- Hex_Image --
   ---------------

   function Hex_Image (Id : Rose.Objects.Endpoint_Id) return String is
      Hex_Digits : constant String := "0123456789ABCDEF";
      Result     : String (1 .. 19) := (others => '_');
      Rest       : Rose.Objects.Endpoint_Id := Id;
   begin
      for I in reverse Result'Range loop
         if I mod 5 /= 0 then
            Result (I) := Hex_Digits (Natural (Rest mod 16) + 1);
            Rest := Rest / 16;
         end if;
      end loop;
      return "16#" & Result & "#";
   end Hex_Image;

   --------------------
   -- Is_Record_File --
   --------------------

   function Is_Record_File return Boolean is
      Kinded : Rose.Interfaces.Files.Kinded_Directory.Client
        .Kinded_Directory_Client;
   begin

      --  A directory gives Kinded_Directory as its Directory interface.
      --  The client isn't closed, which would delete the cap that
      --  Directory holds too.

      Kinded.Open (Directory.Directory_Cap);
      return Kinded.Entry_Kind (Index)
        = Rose.Interfaces.Records.Sequence.Sequence_Interface;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Is_Record_File;

   ----------
   -- Trim --
   ----------

   function Trim (Image : String) return String
   is (if Image'Length > 0 and then Image (Image'First) = ' '
       then Image (Image'First + 1 .. Image'Last)
       else Image);

begin
   if Index = 0 then
      Fail ("there is no entry '" & Name & "'");
   elsif Directory.Entry_File_Kind (Index)
     /= Rose.Interfaces.Files.Directory.Ordinary_File
     or else not Is_Record_File
   then
      Fail ("'" & Name & "' is not a record file");
   end if;

   declare
      use Rose.Interfaces.Records.Sequence;
      File   : Rose.Interfaces.Files.File.File_Object'Class :=
        Directory.Get_Ordinary_File (Index);
      Rows   : Client.Sequence_Client;
      Column : Natural := 0;
   begin

      --  The kind's command serves the file's Files.File as its
      --  Records.Sequence (Files.Kind_Table).

      Client.Open (Rows, File.File_Cap);

      if Field = "" then
         declare
            use Ada.Strings.Unbounded;
            Names : Unbounded_String;
         begin
            for I in 1 .. Rows.Field_Count loop
               if I > 1 then
                  Append (Names, ", ");
               end if;
               Append (Names, Rows.Field_Name (I));
            end loop;
            Ada.Text_IO.Put_Line
              (Name & ":" & Rows.Row_Count'Image & " rows of "
               & Hex_Image (Rows.Type_Id) & ": " & To_String (Names));
         end;
         return;
      end if;

      for I in 1 .. Rows.Field_Count loop
         if Rows.Field_Name (I) = Field then
            Column := I;
         end if;
      end loop;

      if Column = 0 then
         Fail ("'" & Name & "' has no field '" & Field & "'");
      end if;

      declare
         Kind : constant Value_Kind := Rows.Field_Kind (Column);
      begin
         for Row in 1 .. Rows.Row_Count loop
            begin
               case Kind is
                  when Unsigned_Value =>
                     Ada.Text_IO.Put_Line
                       (Trim (Rows.Get_Unsigned (Row, Column)'Image));
                  when Signed_Value =>
                     Ada.Text_IO.Put_Line
                       (Trim (Rows.Get_Signed (Row, Column)'Image));
                  when Boolean_Value =>
                     Ada.Text_IO.Put_Line
                       (if Rows.Get_Boolean (Row, Column)
                        then "true" else "false");
                  when Enumeration_Value =>
                     Ada.Text_IO.Put_Line
                       (Rows.Get_Enumeration (Row, Column));
                  when String_Value =>
                     Ada.Text_IO.Put_Line (Rows.Get_String (Row, Column));
               end case;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Ada.Text_IO.Put_Line ("-");
            end;
         end loop;
      end;
   end;
exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      Fail ("cannot read '" & Name & "'");
end Rose.Core.Rows;
