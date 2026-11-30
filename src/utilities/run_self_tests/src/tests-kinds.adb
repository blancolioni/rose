with Ada.Streams;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Objects;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Files.Kind_Table;
with Rose.Interfaces.Files.Kinded_Directory.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Text.Lines;

with Tests.Files;
with Tests.Registry;

package body Tests.Kinds is

   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;
   use type System.Storage_Elements.Storage_Offset;

   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   subtype Writable_Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;

   Text_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Text.Lines.Lines_Interface;
   --  The kind of an ordinary file.

   Unknown_Kind : constant Rose.Objects.Endpoint_Id :=
     Rose.Interfaces.Files.Kind_Table.Kind_Table_Interface;
   --  An interface's id that no table has.

   Hello : constant Ada.Streams.Stream_Element_Array (1 .. 5) :=
     (Character'Pos ('h'), Character'Pos ('e'), Character'Pos ('l'),
      Character'Pos ('l'), Character'Pos ('o'));

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   function Refuses
     (Directory : in out Rose.Interfaces.Files.Kinded_Writable_Directory
        .Client.Kinded_Writable_Directory_Client;
      Name      : String;
      Kind      : Rose.Objects.Endpoint_Id)
      return Boolean;
   --  True if Directory refuses to create Name as a file of Kind.

   ---------------
   -- Kind_Test --
   ---------------

   function Kind_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Kind test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Kind_Test;

   -------------
   -- Refuses --
   -------------

   function Refuses
     (Directory : in out Rose.Interfaces.Files.Kinded_Writable_Directory
        .Client.Kinded_Writable_Directory_Client;
      Name      : String;
      Kind      : Rose.Objects.Endpoint_Id)
      return Boolean
   is
   begin
      declare
         File : Writable_File_Class :=
           Directory.Create_File_Of_Kind (Name, Kind);
      begin
         return File.Writable_File_Cap = Rose.Capabilities.Null_Capability;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Refuses;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Kinds  : constant Rose.Capabilities.Capability :=
        Tests.Registry.Test_Kinds (Bank);
      Top    : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .Kinded_Writable_Directory_Client;
      Reader : Rose.Interfaces.Files.Kinded_Directory.Client
        .Kinded_Directory_Client;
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

      --  An ordinary file is text.

      declare
         Plain : Writable_File_Class := Top.Create_File ("plain");
      begin
         if Plain.Writable_File_Cap = Rose.Capabilities.Null_Capability
           or else Top.Entry_Kind (1) /= Text_Kind
         then
            Ada.Text_IO.Put (": an ordinary file isn't text");
            return False;
         end if;
      end;

      --  An unknown kind makes no entry.

      if not Refuses (Top, "odd", Unknown_Kind)
        or else Top.Entry_Count /= 1
      then
         Ada.Text_IO.Put (": made a file of an unknown kind");
         return False;
      end if;

      --  A file of the test kind is a process of its own, which the
      --  directory says is of that kind, to a reader too.

      declare
         Typed : Writable_File_Class :=
           Top.Create_File_Of_Kind ("typed", Tests.Registry.Test_Kind);
      begin
         Tests.Files.Append (Typed, Hello);
         if Typed.Size /= Hello'Length
           or else Top.Entry_Size (2) /= Hello'Length
         then
            Ada.Text_IO.Put (": a file of a kind isn't written");
            return False;
         end if;
      end;

      if Top.Entry_Kind (2) /= Tests.Registry.Test_Kind then
         Ada.Text_IO.Put (": the file has the wrong kind");
         return False;
      end if;

      Reader.Open (Top.Directory_Cap);
      if Reader.Entry_Kind (1) /= Text_Kind
        or else Reader.Entry_Kind (2) /= Tests.Registry.Test_Kind
      then
         Ada.Text_IO.Put (": a reader gets the wrong kinds");
         return False;
      end if;

      --  A name in use, as an entry of another kind, is refused.

      if not Refuses (Top, "plain", Tests.Registry.Test_Kind) then
         Ada.Text_IO.Put (": made a file of a kind over an ordinary one");
         return False;
      end if;

      --  A subdirectory has the directory's kinds, and its Entry_Kind
      --  refuses an entry that isn't a file.

      declare
         Sub      : Writable_Directory_Class := Top.Create_Directory ("sub");
         Sub_Kind : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
           .Kinded_Writable_Directory_Client;
      begin
         begin
            if Top.Entry_Kind (3) /= 0 then
               Ada.Text_IO.Put (": a directory has a kind");
               return False;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         Sub_Kind.Open (Sub.Writable_Directory_Cap);
         declare
            Inner : Writable_File_Class :=
              Sub_Kind.Create_File_Of_Kind
                ("inner", Tests.Registry.Test_Kind);
         begin
            if Inner.Writable_File_Cap = Rose.Capabilities.Null_Capability
              or else Sub_Kind.Entry_Kind (1) /= Tests.Registry.Test_Kind
            then
               Ada.Text_IO.Put (": a subdirectory lacks the kinds");
               return False;
            end if;
         end;
      end;

      --  A directory without a table makes only ordinary files, also
      --  when asked for one by its kind.

      declare
         Plain_Dir : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
           .Kinded_Writable_Directory_Client;
      begin
         Plain_Dir.Open (Tests.Registry.Launch_Directory (Bank));
         if not Refuses (Plain_Dir, "x", Tests.Registry.Test_Kind) then
            Ada.Text_IO.Put (": a directory without kinds made one");
            return False;
         end if;

         declare
            Text : Writable_File_Class :=
              Plain_Dir.Create_File_Of_Kind ("y", Text_Kind);
         begin
            if Text.Writable_File_Cap = Rose.Capabilities.Null_Capability
              or else Plain_Dir.Entry_Kind (1) /= Text_Kind
            then
               Ada.Text_IO.Put (": the text kind isn't an ordinary file");
               return False;
            end if;
         end;
      end;

      return True;
   end Run;

end Tests.Kinds;
