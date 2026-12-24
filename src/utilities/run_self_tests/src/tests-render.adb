with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Core.Render_Client;
with Rose.Lists.Typed;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Registry;

package body Tests.Render is

   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;

   package Core_Files renames Rose.Interfaces.Core.Files;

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

   type Input_Kind is (A_List, Not_A_List);

   function Rendered
     (Bank      : Rose.Capabilities.Capability;
      Directory : in out Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;
      Name      : String;
      Canonical : Boolean;
      Input     : Input_Kind;
      Columns   : String := "";
      Defaults  : String := "")
      return String;
   --  Launch render against Bank, with its standard output the new file
   --  Name in Directory, Columns and Defaults, write First and Second to
   --  it as a list, or text that isn't a list, release its writer, and return
   --  what the file holds then. Raises Invocation_Error if a call fails.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   -----------------
   -- Render_Test --
   -----------------

   function Render_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Render test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Render_Test;

   --------------
   -- Rendered --
   --------------

   function Rendered
     (Bank      : Rose.Capabilities.Capability;
      Directory : in out Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;
      Name      : String;
      Canonical : Boolean;
      Input     : Input_Kind;
      Columns   : String := "";
      Defaults  : String := "")
      return String
   is
      File     : Rose.Interfaces.Files.Writable_File
        .Writable_File_Object'Class :=
          Directory.Create_File (Name);
      Output   : Rose.Interfaces.Streams.Releasable_Writer
        .Releasable_Writer_Object'Class :=
          File.Rewrite;
      Program  : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Tests.Registry.Launcher ("render").all;
      Endpoint : constant Rose.Capabilities.Capability :=
        Program.Launch_Command (Bank);
      Writes   : Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
      Taker    : Rose.Capabilities.Capability;
      Stream   : aliased Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
   begin
      --  A command's standard output is a stream's Write cap, as
      --  Ada.Text_IO uses it (Rose.Standard_Streams).

      Writes.Open (Output.Releasable_Writer_Cap);
      Rose.Core.Render_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Tests.Registry.Create_Endpoint,
         Standard_Output => Writes.Get_Write_Cap,
         Clock_Service   => Tests.Registry.Clock,
         Zone_Service    => Rose.Capabilities.Null_Capability,
         Canonical       => Canonical,
         Columns         => Columns,
         Default_Columns => Defaults,
         Input           => Taker);
      Stream.Open (Taker);

      case Input is
         when A_List =>
            declare
               Writer : Info_Lists.Writer (Stream'Access, 256);
            begin
               Writer.Put (First);
               Writer.Put (Second);
               Writer.Flush;
            end;
         when Not_A_List =>
            declare
               Text  : constant String := "this is not a list of records";
               Bytes : Stream_Element_Array (1 .. Text'Length);
            begin
               for I in Bytes'Range loop
                  Bytes (I) :=
                    Character'Pos (Text (Text'First + Natural (I) - 1));
               end loop;
               Stream.Write (Bytes);
            end;
      end case;

      --  Releasing render's writer ends the list, and render has written
      --  everything once the call returns.

      Stream.Close;
      Output.Release;

      declare
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := File.Open_Reader;
         Buffer : Stream_Element_Array (1 .. 256);
         Last   : Stream_Element_Offset;
         Result : Unbounded_String;
      begin
         loop
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            for Item of Buffer (Buffer'First .. Last) loop
               Append (Result, Character'Val (Item));
            end loop;
         end loop;
         Reader.Release;
         return To_String (Result);
      end;
   end Rendered;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      LF        : constant String := (1 => ASCII.LF);
      Passed    : Boolean := True;
      Directory : Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;

      procedure Check
        (Name     : String;
         Got      : String;
         Expected : String);

      -----------
      -- Check --
      -----------

      procedure Check
        (Name     : String;
         Got      : String;
         Expected : String)
      is
      begin
         if Got /= Expected then
            Ada.Text_IO.Put (": " & Name & ": [" & Got & "]");
            Passed := False;
         end if;
      end Check;

   begin
      Directory.Open (Tests.Registry.Launch_Directory (Bank));
      if Directory.Get_Interface_Cap = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (": no directory");
         return False;
      end if;

      Check ("the canonical form",
             Rendered (Bank, Directory, "lines", True, A_List),
             Core_Files.Image (First) & LF & Core_Files.Image (Second) & LF);

      --  The records' times are 0, which the display shows as unknown
      --  (ADR 0053, #1401), whether or not render's clock can be trusted
      --  (#1403). The test doesn't open the clock itself, since a later
      --  test needs it unopened.

      declare
         function Table (Epoch : String) return String
         is ("name  " & "  " & "kind         " & "  " & "   size"
             & "  " & "created" & (1 .. Epoch'Length - 7 => ' ')
             & "  " & "modified" & LF
             & "first " & "  " & "directory    " & "  " & "    0 B"
             & "  " & Epoch & "  " & Epoch & LF
             & "second" & "  " & "ordinary_file" & "  " & "1.2 KiB"
             & "  " & Epoch & "  " & Epoch & LF);

         Got : constant String :=
           Rendered (Bank, Directory, "table", False, A_List);
      begin
         Check ("the display form", Got, Table ("unknown"));
      end;

      --  Columns chosen by name, in their order (#1403), and a name that
      --  the records don't have, which render reports instead of the
      --  table.

      Check ("chosen columns",
             Rendered (Bank, Directory, "columns", False, A_List,
                       Columns => "Size, name"),
             "   size" & "  " & "name" & LF
             & "    0 B" & "  " & "first" & LF
             & "1.2 KiB" & "  " & "second" & LF);
      Check ("an unknown column",
             Rendered (Bank, Directory, "no-column", False, A_List,
                       Columns => "name,colour"),
             "render: the records have no field 'colour'" & LF);
      Check ("default columns, one the records lack",
             Rendered (Bank, Directory, "defaults", False, A_List,
                       Defaults => "name,colour,size"),
             "name  " & "  " & "   size" & LF
             & "first " & "  " & "    0 B" & LF
             & "second" & "  " & "1.2 KiB" & LF);
      Check ("columns over the defaults",
             Rendered (Bank, Directory, "both", False, A_List,
                       Columns => "size", Defaults => "name"),
             "   size" & LF & "    0 B" & LF & "1.2 KiB" & LF);
      Check ("columns in the canonical form",
             Rendered (Bank, Directory, "all-lines", True, A_List,
                       Columns => "name"),
             Core_Files.Image (First) & LF & Core_Files.Image (Second) & LF);

      Check ("bytes that aren't a list",
             Rendered (Bank, Directory, "text", False, Not_A_List),
             "this is not a list of records");

      return Passed;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put (": a call failed");
         return False;
   end Run;

end Tests.Render;
