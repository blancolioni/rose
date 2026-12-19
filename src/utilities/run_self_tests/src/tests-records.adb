with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Lists.Typed;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Records.Sequence.Client;
with Rose.Interfaces.Records.Sequence_Version.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Files;
with Tests.Registry;

package body Tests.Records is

   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type Rose.Words.Word_64;
   use type System.Storage_Elements.Storage_Offset;
   use type Rose.Interfaces.Records.Sequence.Value_Kind;

   package Core_Files renames Rose.Interfaces.Core.Files;
   package Sequences renames Rose.Interfaces.Records.Sequence.Client;
   package Versions renames Rose.Interfaces.Records.Sequence_Version.Client;

   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;

   package Info_Lists is
     new Rose.Lists.Typed
       (Element_Type   => Core_Files.File_Info,
        Type_Id        => Core_Files.File_Info_Type_Id,
        Fields         => Core_Files.File_Info_Fields,
        Encoded_Length => Core_Files.Encoded_Length,
        Encode         => Core_Files.Encode,
        Decode         => Core_Files.Decode);

   function Info
     (Name : String;
      Kind : Rose.Interfaces.Files.Directory.File_Kind;
      Size : Natural)
      return Core_Files.File_Info
   is (Name => To_Unbounded_String (Name),
       Kind => Kind,
       Size => Rose.Interfaces.Core.Units.Bytes (Size),
       others => <>);

   First  : constant Core_Files.File_Info :=
     Info ("first", Rose.Interfaces.Files.Directory.Directory, 0);
   Second : constant Core_Files.File_Info :=
     Info ("second", Rose.Interfaces.Files.Directory.Ordinary_File, 1234);
   Third  : constant Core_Files.File_Info :=
     Info ("third", Rose.Interfaces.Files.Directory.Special_File, 7);

   function Encoding
     (Item : Core_Files.File_Info)
      return Stream_Element_Array;
   --  Item's encoding, as a row.

   function Decoded
     (Bytes : Stream_Element_Array)
      return Core_Files.File_Info;

   function Same (Left, Right : Core_Files.File_Info) return Boolean;
   --  Left and Right have the same name, kind and size, compared field
   --  by field.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   procedure Write_List
     (File  : in out Writable_File_Class;
      Items : Natural);
   --  Rewrite File as a list of First, Second and Third's first Items.

   -------------
   -- Decoded --
   -------------

   function Decoded
     (Bytes : Stream_Element_Array)
      return Core_Files.File_Info
   is
      use System.Storage_Elements;
      Buffer : Storage_Array (1 .. Bytes'Length);
      Last   : Storage_Offset := 0;
      Result : Core_Files.File_Info;
   begin
      for I in Buffer'Range loop
         Buffer (I) :=
           Storage_Element
             (Bytes (Bytes'First + Stream_Element_Offset (I) - 1));
      end loop;
      Core_Files.Decode (Buffer, Last, Result);
      return Result;
   end Decoded;

   --------------
   -- Encoding --
   --------------

   function Encoding
     (Item : Core_Files.File_Info)
      return Stream_Element_Array
   is
      use System.Storage_Elements;
      Buffer : Storage_Array (1 .. Core_Files.Encoded_Length (Item));
      Last   : Storage_Offset := 0;
   begin
      Core_Files.Encode (Item, Buffer, Last);
      return Result : Stream_Element_Array (1 .. Stream_Element_Offset (Last))
      do
         for I in Result'Range loop
            Result (I) := Stream_Element (Buffer (Storage_Offset (I)));
         end loop;
      end return;
   end Encoding;

   ------------------
   -- Records_Test --
   ------------------

   function Records_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Records test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Records_Test;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      use Rose.Interfaces.Records.Sequence;
      Kinds  : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank);
      Top    : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;
   begin
      if Kinds = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no kinds server");
         return False;
      end if;

      Top.Open (Tests.Registry.Launch_Directory (Bank, Kinds));
      if Top.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no directory");
         return False;
      end if;

      declare
         File : Writable_File_Class :=
           Top.Create_File_Of_Kind ("infos", Tests.Registry.Records_Kind);
         Rows : Sequences.Sequence_Client;
      begin
         if File.Writable_File_Cap = Rose.Capabilities.Null_Capability
           or else Top.Entry_Kind (1) /= Tests.Registry.Records_Kind
         then
            Ada.Text_IO.Put (": no record file");
            return False;
         end if;

         Rows.Open (File.File_Cap);

         --  An empty record file is an empty list, of no record.

         if Rows.Type_Id /= 0 or else Rows.Row_Count /= 0 then
            Ada.Text_IO.Put (": an empty record file has rows");
            return False;
         end if;

         --  A list written to it is read by row and field.

         Write_List (File, 2);
         if Rows.Type_Id /= Core_Files.File_Info_Type_Id
           or else Rows.Row_Count /= 2
           or else Rows.Field_Count /= 5
           or else Rows.Field_Name (1) /= "name"
           or else Rows.Field_Name (3) /= "size"
           or else Rows.Field_Name (4) /= "created"
           or else Rows.Field_Name (5) /= "modified"
           or else Rows.Field_Kind (2) /= Enumeration_Value
           or else Rows.Field_Kind (3) /= Unsigned_Value
         then
            Ada.Text_IO.Put (": the file's record is wrong");
            return False;
         end if;

         if Rows.Get_String (1, 1) /= "first"
           or else Rows.Get_Enumeration (2, 2) /= "ordinary_file"
           or else Rows.Get_Unsigned (2, 3) /= 1234
         then
            Ada.Text_IO.Put (": a row's values are wrong");
            return False;
         end if;

         begin
            declare
               Value : constant Boolean := Rows.Get_Boolean (1, 1);
               pragma Unreferenced (Value);
            begin
               Ada.Text_IO.Put (": a string was read as a Boolean");
               return False;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         begin
            declare
               Value : constant String := Rows.Get_String (3, 1);
               pragma Unreferenced (Value);
            begin
               Ada.Text_IO.Put (": a row that isn't there was read");
               return False;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         --  A row's encoding decodes as the record written.

         declare
            Buffer : Stream_Element_Array (1 .. 256);
            Last   : Stream_Element_Offset;
         begin
            Rows.Read_Row (2, Buffer, Last);
            if not Same (Decoded (Buffer (1 .. Last)), Second) then
               Ada.Text_IO.Put (": a row doesn't decode");
               return False;
            end if;
         end;

         --  A version changes the file only when it is committed.

         declare
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                File.New_Version;
            Version     : Versions.Sequence_Version_Client;
         begin
            Version.Open (New_Version.Transactional_Writable_File_Cap);
            Version.Append_Row (Encoding (Third));
            if Version.Row_Count /= 3 or else Rows.Row_Count /= 2 then
               Ada.Text_IO.Put (": an appended row isn't in the version");
               return False;
            end if;

            Version.Commit;
            if Rows.Row_Count /= 3 or else Rows.Get_String (3, 1) /= "third"
            then
               Ada.Text_IO.Put (": a committed row isn't in the file");
               return False;
            end if;

            Version.Set_Row (1, Encoding (Third));
            Version.Delete_Row (3);
            Version.Commit;
            if Rows.Row_Count /= 2
              or else Rows.Get_String (1, 1) /= "third"
              or else Rows.Get_String (2, 1) /= "second"
            then
               Ada.Text_IO.Put (": a set or deleted row is wrong");
               return False;
            end if;

            begin
               Version.Append_Row (Encoding (First) (1 .. 6));
               Ada.Text_IO.Put (": a row that isn't one record was added");
               return False;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;

            Version.Release;
         end;

         --  The file's bytes are still a list.

         declare
            Opened : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
            Reader : aliased Rose.Interfaces.Streams.Releasable_Reader.Client
              .Releasable_Reader_Client;
         begin
            Reader.Open (Opened.Releasable_Reader_Cap);
            declare
               Input : Info_Lists.Cursor (Reader'Access, 64);
            begin
               Input.Start;
               if not Input.Has_Element
                 or else not Same (Input.Element, Third)
               then
                  Ada.Text_IO.Put (": the bytes aren't the rows");
                  return False;
               end if;
               Input.Next;
               if not Input.Has_Element
                 or else not Same (Input.Element, Second)
               then
                  Ada.Text_IO.Put (": the bytes aren't the rows");
                  return False;
               end if;
               Input.Next;
               if Input.Has_Element then
                  Ada.Text_IO.Put (": the bytes have too many rows");
                  return False;
               end if;
            end;
            Reader.Release;
         end;

         --  A list appended to a version goes after the file's rows,
         --  without its header, if its header is the file's (#1755), in
         --  whatever pieces it is written: here its header ends inside
         --  the second write. A list whose header isn't the file's, as
         --  another record's, and bytes that aren't a list, are refused,
         --  and the version keeps none of them.

         declare
            Source      : Writable_File_Class :=
              Top.Create_File_Of_Kind ("source", Tests.Registry.Records_Kind);
            List        : Stream_Element_Array (1 .. 1024);
            List_Last   : Stream_Element_Offset;
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                File.New_Version;
            Version     : Versions.Sequence_Version_Client;

            function Appended (Bytes : Stream_Element_Array) return Boolean;
            --  Append Bytes to the version, in three writes, and whether
            --  every write was taken.

            --------------
            -- Appended --
            --------------

            function Appended (Bytes : Stream_Element_Array) return Boolean
            is
               Opened : Rose.Interfaces.Streams.Releasable_Writer
                 .Releasable_Writer_Object'Class := Version.Append;
               Writer : Rose.Interfaces.Streams.Releasable_Writer.Client
                 .Releasable_Writer_Client;
               Taken  : Boolean := True;
            begin
               Writer.Open (Opened.Releasable_Writer_Cap);
               begin
                  Writer.Write (Bytes (Bytes'First .. Bytes'First + 9));
                  Writer.Write (Bytes (Bytes'First + 10 .. Bytes'Last - 5));
                  Writer.Write (Bytes (Bytes'Last - 4 .. Bytes'Last));
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     Taken := False;
               end;
               Writer.Release;
               return Taken;
            end Appended;

         begin
            Write_List (Source, 2);
            declare
               Opened : Rose.Interfaces.Streams.Releasable_Reader
                 .Releasable_Reader_Object'Class := Source.Open_Reader;
               Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
                 .Releasable_Reader_Client;
            begin
               Reader.Open (Opened.Releasable_Reader_Cap);
               Reader.Read (List, List_Last);
               Reader.Release;
            end;

            Version.Open (New_Version.Transactional_Writable_File_Cap);

            if not Appended (List (1 .. List_Last))
              or else Version.Row_Count /= 4
              or else Version.Get_String (3, 1) /= "first"
              or else Version.Get_String (4, 1) /= "second"
            then
               Ada.Text_IO.Put (": an appended list's rows are wrong");
               return False;
            end if;

            --  The type id's first byte, the header's fifth, changes.

            List (5) := List (5) + 1;
            if Appended (List (1 .. List_Last)) then
               Ada.Text_IO.Put (": another record's list was appended");
               return False;
            end if;

            if Appended
              ((Character'Pos ('h'), Character'Pos ('i'), 10, 10, 10, 10,
                10, 10, 10, 10, 10, 10, 10, 10, 10, 10))
            then
               Ada.Text_IO.Put (": text was appended to a list");
               return False;
            end if;

            Version.Commit;
            if Rows.Row_Count /= 4 or else Rows.Get_String (4, 1) /= "second"
            then
               Ada.Text_IO.Put (": a refused list changed the file");
               return False;
            end if;
            Version.Release;
         end;
      end;

      --  An empty record file refuses a row, since it has no record.

      declare
         File    : Writable_File_Class :=
           Top.Create_File_Of_Kind ("empty", Tests.Registry.Records_Kind);
         Version : Versions.Sequence_Version_Client;
      begin
         declare
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                File.New_Version;
         begin
            Version.Open (New_Version.Transactional_Writable_File_Cap);
         end;
         begin
            Version.Append_Row (Encoding (First));
            Ada.Text_IO.Put (": a row was added to an empty file");
            return False;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Version.Release;
      end;

      --  A record file whose bytes aren't a list has no rows.

      declare
         File : Writable_File_Class :=
           Top.Create_File_Of_Kind ("text", Tests.Registry.Records_Kind);
         Rows : Sequences.Sequence_Client;
      begin
         Tests.Files.Append
           (File, (Character'Pos ('h'), Character'Pos ('i'), 10));
         Rows.Open (File.File_Cap);
         begin
            declare
               Count : constant Natural := Rows.Row_Count;
               pragma Unreferenced (Count);
            begin
               Ada.Text_IO.Put (": text was read as records");
               return False;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         if File.Size /= 3 then
            Ada.Text_IO.Put (": the bytes of text weren't kept");
            return False;
         end if;
      end;

      return True;
   end Run;

   ----------
   -- Same --
   ----------

   function Same (Left, Right : Core_Files.File_Info) return Boolean is
      use type Rose.Interfaces.Core.Units.Bytes;
      use type Rose.Interfaces.Files.Directory.File_Kind;
   begin
      return To_String (Left.Name) = To_String (Right.Name)
        and then Left.Kind = Right.Kind
        and then Left.Size = Right.Size;
   end Same;

   ----------------
   -- Write_List --
   ----------------

   procedure Write_List
     (File  : in out Writable_File_Class;
      Items : Natural)
   is
      Stream : aliased Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
      All_Of : constant array (1 .. 3) of Core_Files.File_Info :=
        (First, Second, Third);
   begin
      declare
         Opened : Rose.Interfaces.Streams.Releasable_Writer
           .Releasable_Writer_Object'Class := File.Rewrite;
      begin
         Stream.Open (Opened.Releasable_Writer_Cap);
      end;

      declare
         Output : Info_Lists.Writer (Stream'Access, 256);
      begin
         for I in 1 .. Items loop
            Output.Put (All_Of (I));
         end loop;
         Output.Flush;
      end;
      Stream.Release;
   end Write_List;

end Tests.Records;
