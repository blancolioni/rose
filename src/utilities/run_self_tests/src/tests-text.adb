with System.Storage_Elements;

with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;

with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Text.Lines.Client;
with Rose.Interfaces.Text.Transactional_Lines.Client;
with Rose.Interfaces.Text.Writable_Lines.Client;

with Tests.Files;
with Tests.Registry;

package body Tests.Text is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;
   use type System.Storage_Elements.Storage_Offset;

   package Lines renames Rose.Interfaces.Text.Lines.Client;
   package Writable_Lines renames Rose.Interfaces.Text.Writable_Lines.Client;
   package Transactional_Lines renames
     Rose.Interfaces.Text.Transactional_Lines.Client;

   subtype Version_Class is
     Rose.Interfaces.Files.Transactional_Writable_File
       .Transactional_Writable_File_Object'Class;

   LF : constant Character := Character'Val (10);
   CR : constant Character := Character'Val (13);

   function Bytes (Text : String) return Stream_Element_Array;

   function Shows
     (File     : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
      Expected : String)
      return Boolean;
   --  True if File's lines, each followed by "|", are Expected.

   function Refuses_Line
     (File  : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
      Index : Positive)
      return Boolean;
   --  True if Get_Line (Index) fails.

   -----------
   -- Bytes --
   -----------

   function Bytes (Text : String) return Stream_Element_Array is
   begin
      return Result : Stream_Element_Array (1 .. Text'Length) do
         for I in Result'Range loop
            Result (I) :=
              Character'Pos (Text (Text'First + Natural (I) - 1));
         end loop;
      end return;
   end Bytes;

   --------------------
   -- Line_Edit_Test --
   --------------------

   function Line_Edit_Test return Boolean is
      File : Writable_Lines.Writable_Lines_Client;
   begin
      Ada.Text_IO.Put ("Line edit test");

      File.Open (Tests.Registry.Launch_File);
      if File.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no file server");
         return False;
      end if;

      Tests.Files.Append
        (File, Bytes ("one" & LF & "two" & CR & LF & "three"));

      declare
         Version_Client : Version_Class := File.New_Version;
         Version        : Transactional_Lines.Transactional_Lines_Client;
      begin
         Version.Open (Version_Client.Transactional_Writable_File_Cap);

         --  Replacing keeps the line's ending, here a carriage return and
         --  a line feed.

         Version.Replace_Line (2, "TWO");
         Version.Insert_Line (1, "zero");

         --  The last line has no line feed, so adding one after it gives
         --  it one first.

         Version.Insert_Line (Version.Line_Count + 1, "four");
         Version.Delete_Line (4);

         if not Shows (Version, "zero|one|TWO|four|") then
            Ada.Text_IO.Put (": wrong lines after editing");
            return False;
         end if;

         if Version.Size /= 19 then
            Ada.Text_IO.Put (": wrong bytes after editing");
            return False;
         end if;

         if not Shows (File, "one|two|three|") then
            Ada.Text_IO.Put (": editing a version changed its file");
            return False;
         end if;

         begin
            Version.Replace_Line (1, "a" & LF & "b");
            Ada.Text_IO.Put (": a line with a line feed was accepted");
            return False;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         begin
            Version.Delete_Line (5);
            Ada.Text_IO.Put (": deleted a line that isn't there");
            return False;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         begin
            Version.Insert_Line (6, "six");
            Ada.Text_IO.Put (": inserted past the end");
            return False;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;

         Version.Commit;
         Version.Release;
      end;

      if not Shows (File, "zero|one|TWO|four|") then
         Ada.Text_IO.Put (": wrong lines after commit");
         return False;
      end if;

      return True;
   end Line_Edit_Test;

   ----------------
   -- Lines_Test --
   ----------------

   function Lines_Test return Boolean is
      File      : Writable_Lines.Writable_Lines_Client;
      Read_Only : Lines.Lines_Client;
      As_File   : Rose.Interfaces.Files.File.Client.File_Client;
      Text      : constant String :=
        "one" & LF & "two" & CR & LF & LF & "four";
   begin
      Ada.Text_IO.Put ("Lines test");

      File.Open (Tests.Registry.Launch_File);
      if File.Get_Interface_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no file server");
         return False;
      end if;

      if File.Line_Count /= 0 then
         Ada.Text_IO.Put (": an empty file has lines");
         return False;
      end if;

      Tests.Files.Append (File, Bytes (Text));
      if not Shows (File, "one|two||four|") then
         Ada.Text_IO.Put (": wrong lines");
         return False;
      end if;

      if not Refuses_Line (File, 5) then
         return False;
      end if;

      --  A line feed at the end doesn't start another line, and the
      --  index is made again after a write.

      Tests.Files.Append (File, Bytes ((1 => LF)));
      if not Shows (File, "one|two||four|") then
         Ada.Text_IO.Put (": a last line feed added a line");
         return False;
      end if;

      --  The read-only interface that the directory gives is text, and a
      --  File client can use it as a file.

      Read_Only.Open (File.File_Cap);
      if not Shows (Read_Only, "one|two||four|") then
         Ada.Text_IO.Put (": wrong lines through File_Cap");
         return False;
      end if;

      As_File.Open (File.File_Cap);
      if As_File.Size /= Text'Length + 1 then
         Ada.Text_IO.Put (": File_Cap is not a file");
         return False;
      end if;

      Tests.Files.Rewrite (File, Bytes (""));
      if Read_Only.Line_Count /= 0 then
         Ada.Text_IO.Put (": a rewritten file kept its lines");
         return False;
      end if;

      return True;
   end Lines_Test;

   ------------------
   -- Refuses_Line --
   ------------------

   function Refuses_Line
     (File  : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
      Index : Positive)
      return Boolean
   is
   begin
      declare
         Line : constant String := File.Get_Line (Index);
      begin
         Ada.Text_IO.Put (": line" & Index'Image & " is """ & Line & """");
         return False;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Refuses_Line;

   -----------
   -- Shows --
   -----------

   function Shows
     (File     : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
      Expected : String)
      return Boolean
   is
      function Join (From : Positive) return String
      is (if From > File.Line_Count then ""
          else File.Get_Line (From) & "|" & Join (From + 1));
   begin
      return Join (1) = Expected;
   end Shows;

end Tests.Text;
