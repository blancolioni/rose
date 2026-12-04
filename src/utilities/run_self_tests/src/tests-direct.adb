with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Records.Direct;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Records.Sequence.Client;
with Rose.Interfaces.Records.Writable_Sequence.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Registry;

package body Tests.Direct is

   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;

   package Core_Files renames Rose.Interfaces.Core.Files;

   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;

   package Info_Files is
     new Rose.Records.Direct
       (Element_Type   => Core_Files.File_Info,
        Type_Id        => Core_Files.File_Info_Type_Id,
        Fields         => Core_Files.File_Info_Fields,
        Encoded_Length => Core_Files.Encoded_Length,
        Encode         => Core_Files.Encode,
        Decode         => Core_Files.Decode);

   package Wrong_Files is
     new Rose.Records.Direct
       (Element_Type   => Core_Files.File_Info,
        Type_Id        => Rose.Interfaces.Records.Sequence.Sequence_Interface,
        Fields         => Core_Files.File_Info_Fields,
        Encoded_Length => Core_Files.Encoded_Length,
        Encode         => Core_Files.Encode,
        Decode         => Core_Files.Decode);
   --  The same codec with another type id, as a program built with
   --  another record would have.

   use type Info_Files.Count;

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
   Long   : constant Core_Files.File_Info :=
     Info ((1 .. 300 => 'x'),
           Rose.Interfaces.Files.Directory.Ordinary_File, 99);
   --  A row longer than Rose.Records.Direct's first read of one.

   function Same (Left, Right : Core_Files.File_Info) return Boolean;
   --  Left and Right have the same name, kind and size.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   procedure Write_Text
     (File : in out Writable_File_Class;
      Text : String);
   --  Rewrite File with Text's bytes.

   -----------------
   -- Direct_Test --
   -----------------

   function Direct_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Direct test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Direct_Test;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Passed : Boolean := True;
      Doing  : Unbounded_String;
      --  What the test was doing, for a call that fails.
      Kinds  : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank);
      Top    : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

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
         Made     : Writable_File_Class :=
           Top.Create_File_Of_Kind ("infos", Tests.Registry.Records_Kind);
         Rows     : Rose.Interfaces.Records.Sequence.Client.Sequence_Client;
         Writable : Rose.Interfaces.Records.Writable_Sequence.Client
           .Writable_Sequence_Client;
         File     : Info_Files.File_Type;
         Version  : Info_Files.Version_Type;
         Item     : Core_Files.File_Info;
      begin
         if Made.Writable_File_Cap = Rose.Capabilities.Null_Capability then
            Ada.Text_IO.Put (": no record file");
            return False;
         end if;

         Rows.Open (Made.File_Cap);
         Writable.Open (Made.Writable_File_Cap);

         --  An empty record file opens, with no rows, and a version of it
         --  is given the list's header.

         Doing := To_Unbounded_String ("open the empty file");
         File.Open (Rows);
         Check ("an empty file has rows", File.Size = 0);

         Doing := To_Unbounded_String ("open the first version");
         Version.Open (Writable);
         Version.Append (First);
         Version.Append (Long);
         Check ("appended rows aren't in the version", Version.Size = 2);
         Check ("rows are in the file before a commit", File.Size = 0);

         Doing := To_Unbounded_String ("commit the first rows");
         Version.Commit;
         Check ("committed rows aren't in the file", File.Size = 2);
         Doing := To_Unbounded_String ("read the rows");
         File.Read (Item, 1);
         Check ("the first row reads wrong", Same (Item, First));
         File.Read (Item, 2);
         Check ("a long row reads wrong", Same (Item, Long));

         --  A rollback drops the changes since the commit.

         Doing := To_Unbounded_String ("replace and delete");
         Version.Replace (Second, 1);
         Version.Delete (2);
         Version.Read (Item, 1);
         Check ("a replaced row isn't in the version",
                Same (Item, Second) and then Version.Size = 1);
         Check ("a change is in the file before a commit",
                File.Size = 2);

         Doing := To_Unbounded_String ("roll back");
         Version.Rollback;
         Version.Read (Item, 1);
         Check ("a rollback kept a change",
                Same (Item, First) and then Version.Size = 2);

         --  Replaced, deleted and appended rows, committed.

         Doing := To_Unbounded_String ("commit the changes");
         Version.Replace (Third, 1);
         Version.Delete (2);
         Version.Append (Second);
         Version.Commit;
         Check ("committed changes have the wrong number of rows",
                File.Size = 2);
         File.Read (Item, 1);
         Check ("a replaced row reads wrong", Same (Item, Third));
         File.Read (Item, 2);
         Check ("an appended row reads wrong", Same (Item, Second));

         Doing := To_Unbounded_String ("close the version");
         Version.Close;
         Check ("a closed version is open", not Version.Is_Open);

         --  A version of a file that has rows adds to them.

         Doing := To_Unbounded_String ("the second version");
         Version.Open (Writable);
         Version.Append (First);
         Version.Commit;
         Version.Close;
         Check ("a second version's row isn't in the file",
                File.Size = 3);
         File.Read (Item, 3);
         Check ("a second version's row reads wrong", Same (Item, First));

         --  A program built with another record can open neither the
         --  file nor a version of it.

         Doing := To_Unbounded_String ("open as another record");
         declare
            Wrong : Wrong_Files.File_Type;
         begin
            begin
               Wrong.Open (Rows);
               Check ("a file of another record opened", False);
            exception
               when Rose.Records.Type_Error =>
                  null;
            end;
            Check ("a refused file is open", not Wrong.Is_Open);
         end;

         declare
            Wrong : Wrong_Files.Version_Type;
         begin
            begin
               Wrong.Open (Writable);
               Check ("a version of another record opened", False);
            exception
               when Rose.Records.Type_Error =>
                  null;
            end;
            Check ("a refused version is open", not Wrong.Is_Open);
         end;
         Check ("a refused version changed the file", File.Size = 3);

         File.Close;
         Check ("a closed file is open", not File.Is_Open);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Check ("a call to the record file failed: "
                   & To_String (Doing), False);
         when Rose.Records.Type_Error =>
            Check ("a file of its own record was refused", False);
      end;

      --  Bytes that aren't a list don't open.

      declare
         Made : Writable_File_Class :=
           Top.Create_File_Of_Kind ("text", Tests.Registry.Records_Kind);
         Rows : Rose.Interfaces.Records.Sequence.Client.Sequence_Client;
         File : Info_Files.File_Type;
      begin
         Write_Text (Made, "not a list of records");
         Rows.Open (Made.File_Cap);
         begin
            File.Open (Rows);
            Check ("bytes that aren't a list opened", False);
         exception
            when Rose.Records.Type_Error =>
               null;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Check ("a call to the text file failed", False);
      end;

      return Passed;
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
   -- Write_Text --
   ----------------

   procedure Write_Text
     (File : in out Writable_File_Class;
      Text : String)
   is
      use Ada.Streams;
      Stream : Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
      Bytes  : Stream_Element_Array (1 .. Text'Length);
   begin
      for I in Bytes'Range loop
         Bytes (I) :=
           Character'Pos (Text (Text'First + Natural (I) - 1));
      end loop;

      declare
         Opened : Rose.Interfaces.Streams.Releasable_Writer
           .Releasable_Writer_Object'Class := File.Rewrite;
      begin
         Stream.Open (Opened.Releasable_Writer_Cap);
      end;
      Stream.Write (Bytes);
      Stream.Close;
   end Write_Text;

end Tests.Direct;
