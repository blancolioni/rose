with Ada.Streams;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Stream.Client;
with Rose.Interfaces.Time.Clock.Client;

with Tests.Files;
with Tests.Registry;

package body Tests.Times is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Core.Units.Time;

   subtype Time is Rose.Interfaces.Core.Units.Time;

   subtype Version_Class is
     Rose.Interfaces.Files.Transactional_Writable_File
       .Transactional_Writable_File_Object'Class;
   subtype Writable_File_Class is
     Rose.Interfaces.Files.Writable_File.Writable_File_Object'Class;
   subtype Writable_Directory_Class is
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;

   Hello : constant Stream_Element_Array (1 .. 5) :=
     (Character'Pos ('h'), Character'Pos ('e'), Character'Pos ('l'),
      Character'Pos ('l'), Character'Pos ('o'));

   ----------------
   -- Times_Test --
   ----------------

   function Times_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      --  The directory, and every entry it launches, end with this bank.
      Clock     : Rose.Interfaces.Time.Clock.Client.Clock_Client;
      Top       : Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;
      Passed    : Boolean := True;

      Before, After : Time := 0;
      --  Clock readings on either side of the step being checked: a time
      --  that the step set is in Before .. After.

      Top_Created : Time;
      --  When Top was created.

      Top_Changed : Time;
      --  When an entry of Top was last added, removed or renamed.

      File_Created, File_Changed : Time;
      --  The times of the file the test makes.

      function Now return Time
      is (Time (Clock.Realtime));

      procedure Check
        (Name : String;
         Ok   : Boolean);
      --  Fail the test, naming the check, if Ok is False.

      procedure Start_Step;
      --  Wait until the clock moves on from its reading now, so that a
      --  time set by the next step can't equal one set before it, and set
      --  Before.

      procedure End_Step;
      --  Set After.

      function Is_Now (T : Time) return Boolean
      is (T >= Before and then T <= After);
      --  True if T was set during the step just ended.

      procedure Check_Entry
        (Name     : String;
         Created  : Time;
         Modified : Time);
      --  Check that Top gives the entry Name the times Created and
      --  Modified.

      -----------
      -- Check --
      -----------

      procedure Check
        (Name : String;
         Ok   : Boolean)
      is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      -----------------
      -- Check_Entry --
      -----------------

      procedure Check_Entry
        (Name     : String;
         Created  : Time;
         Modified : Time)
      is
         Index : constant Natural := Top.Find_Entry (Name);
      begin
         if Index = 0 then
            Check (Name & " is missing", False);
         else
            Check (Name & ": wrong Entry_Created",
                   Top.Entry_Created (Index) = Created);
            Check (Name & ": wrong Entry_Modified",
                   Top.Entry_Modified (Index) = Modified);
         end if;
      end Check_Entry;

      --------------
      -- End_Step --
      --------------

      procedure End_Step is
      begin
         After := Now;
      end End_Step;

      ----------------
      -- Start_Step --
      ----------------

      procedure Start_Step is
         Start : constant Time := Now;
      begin
         for Attempt in 1 .. 1_000_000 loop
            Before := Now;
            exit when Before > Start;
         end loop;
         if Before <= Start then
            Check ("the clock doesn't move", False);
         end if;
      end Start_Step;

   begin
      Ada.Text_IO.Put ("Times test");

      if Tests.Registry.Clock = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no clock)");
         Test_Bank.Destroy;
         return True;
      end if;

      Clock.Open (Tests.Registry.Clock);

      --  A new directory was created when it was launched, and hasn't
      --  changed since.

      Start_Step;
      Top.Open (Tests.Registry.Launch_Directory (Test_Bank.Bank_Cap));
      End_Step;
      if Top.Writable_Directory_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no directory server");
         Test_Bank.Destroy;
         return False;
      end if;

      Top_Created := Top.Created;
      Top_Changed := Top.Modified;
      Check ("a new directory's Created isn't now", Is_Now (Top_Created));
      Check ("a new directory has changed", Top_Changed = Top_Created);

      --  Create_File: the file's times are now, and so is the directory's
      --  Modified.

      Start_Step;
      declare
         File : Writable_File_Class := Top.Create_File ("b");
      begin
         End_Step;
         File_Created := File.Created;
         File_Changed := File.Modified;
         Top_Changed := Top.Modified;
         Check ("a new file's Created isn't now", Is_Now (File_Created));
         Check ("a new file has changed", File_Changed = File_Created);
         Check ("creating a file didn't change the directory",
                Is_Now (Top_Changed));
         Check ("the directory's Created changed",
                Top.Created = Top_Created);
         Check_Entry ("b", File_Created, File_Changed);

         --  A write through Append, or Rewrite, on the file itself
         --  changes the file, and not the directory.

         Start_Step;
         Tests.Files.Append (File, Hello);
         End_Step;
         File_Changed := File.Modified;
         Check ("appending didn't change the file", Is_Now (File_Changed));
         Check ("appending changed Created", File.Created = File_Created);
         Check ("appending changed the directory",
                Top.Modified = Top_Changed);
         Check_Entry ("b", File_Created, File_Changed);

         Start_Step;
         Tests.Files.Rewrite (File, Hello (1 .. 2));
         End_Step;
         File_Changed := File.Modified;
         Check ("rewriting didn't change the file", Is_Now (File_Changed));

         --  A write into a version changes the version, which a command
         --  holding it sees, and not the file. Its commit changes the
         --  file, at the time of the commit.

         declare
            Version : Version_Class := File.New_Version;
         begin
            Check ("a new version doesn't have the file's time",
                   Version.Modified = File_Changed);

            Start_Step;
            Tests.Files.Rewrite (Version, Hello (3 .. 5));
            End_Step;
            Check ("a write into a version didn't change it",
                   Is_Now (Version.Modified));
            Check ("a write into a version changed the file",
                   File.Modified = File_Changed);

            Start_Step;
            Version.Commit;
            End_Step;
            File_Changed := File.Modified;
            Check ("a commit didn't change the file", Is_Now (File_Changed));
            Check ("a commit changed Created", File.Created = File_Created);
            Check ("a commit changed the directory",
                   Top.Modified = Top_Changed);

            --  A rollback, and a release, change nothing.

            Start_Step;
            Tests.Files.Append (Version, Hello);
            Version.Rollback;
            End_Step;
            Check ("a rollback changed the file",
                   File.Modified = File_Changed);
            Check ("a rolled back version doesn't have the file's time",
                   Version.Modified = File_Changed);

            Start_Step;
            Tests.Files.Append (Version, Hello);
            Version.Release;
            End_Step;
            Check ("a release changed the file",
                   File.Modified = File_Changed);
         end;
         Check_Entry ("b", File_Created, File_Changed);
      end;

      --  Rename changes the directory, and the file keeps its times.

      Start_Step;
      Top.Rename ("b", "c");
      End_Step;
      Check ("renaming didn't change the directory", Is_Now (Top.Modified));
      Top_Changed := Top.Modified;
      Check_Entry ("c", File_Created, File_Changed);

      --  Create_Directory and Add_Special_File: the entry's times are
      --  now, and so is the directory's Modified. A special file's times
      --  are when it was added, which the directory keeps.

      Start_Step;
      declare
         Sub : Writable_Directory_Class := Top.Create_Directory ("sub");
      begin
         End_Step;
         Check ("a new subdirectory's Created isn't now",
                Is_Now (Sub.Created));
         Check ("a new subdirectory has changed",
                Sub.Modified = Sub.Created);
         Check ("creating a directory didn't change its parent",
                Is_Now (Top.Modified));
         Check_Entry ("sub", Sub.Created, Sub.Modified);
      end;

      declare
         Null_Stream : Rose.Interfaces.Streams.Stream.Client.Stream_Client;
      begin
         Null_Stream.Open (Tests.Registry.Launch_Null_Stream);
         if Null_Stream.Stream_Cap = Rose.Capabilities.Null_Capability then
            Check ("no null stream", False);
         else
            Start_Step;
            Top.Add_Special_File ("null", Null_Stream);
            End_Step;
            Top_Changed := Top.Modified;
            Check ("adding a special file didn't change the directory",
                   Is_Now (Top_Changed));
            Check_Entry ("null", Top_Changed, Top_Changed);
         end if;
      end;

      --  Deleting a file or a directory changes the directory.

      Start_Step;
      Top.Delete_File ("c");
      End_Step;
      Check ("deleting a file didn't change the directory",
             Is_Now (Top.Modified));

      Start_Step;
      Top.Delete_Directory ("sub");
      End_Step;
      Check ("deleting a directory didn't change its parent",
             Is_Now (Top.Modified));
      Check ("the directory's Created changed", Top.Created = Top_Created);

      --  An entry that isn't there has no times.

      begin
         declare
            T : constant Time := Top.Entry_Created (Top.Entry_Count + 1);
            pragma Unreferenced (T);
         begin
            Check ("an entry that isn't there has times", False);
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      Test_Bank.Destroy;
      return Passed;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put (": a call failed");
         Test_Bank.Destroy;
         return False;
   end Times_Test;

end Tests.Times;
