with Ada.Calendar;
with Ada.Directories;
with Ada.IO_Exceptions;
with Ada.Text_IO;

with Rose.Paths;

procedure Rose.Core.Tests.State_Test
  (Package_State   : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Package_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Part            : String)
is

   --  The run-time system reaches both roles itself, as //state and
   --  //cache (ADR 0060). The command declares them so that petal gives
   --  them, and uses nothing else, apart from Library_Part's use of
   --  Package_Library.

   pragma Unreferenced (Package_State);

   package Dirs renames Ada.Directories;

   use type Dirs.File_Kind;

   Modules : constant String := "//state/modules";
   --  A directory that the library has, with a directory below it.

   Greeting : constant String := Modules & "/Greeting.txt";
   Inner    : constant String := Modules & "/deep/Inner.txt";
   Notes    : constant String := "//state/Notes.txt";
   --  The library's files (src/utilities/state_test/library).

   Entry_Path : constant String := "//cache/images/entry.txt";
   --  What the first part keeps in the cache for the second.

   procedure Fail (Message : String)
     with No_Return;
   --  Report Message and fail the command.

   procedure Check (Condition : Boolean; Message : String);
   --  Fail with Message unless Condition.

   procedure Check_Line (Path, Expected : String);
   --  Fail unless the first line of Path is Expected.

   procedure Write_File (Path, Line : String);
   --  Create Path with Ada.Text_IO, holding Line.

   function First_Line (Path : String) return String;
   --  The first line of Path, read with Ada.Text_IO.

   function Count_Entries (Directory : String) return Natural;
   --  The number of entries that a search of Directory finds.

   procedure Clean_Up;
   --  Delete what the first part writes in the package state, if it is
   --  there, so that a run that failed half way doesn't spoil the next.

   type Change is
     (Append_Library, Delete_Library, Rename_Library,
      Create_Existing_Directory);

   procedure Expect_Error (Item : Change);
   --  Fail unless the change Item raises Use_Error.

   Library_Root : constant String := "//library/rose-core-tests";
   --  The package's directory, as a library role gives it (ADR 0062).

   type Library_Change is
     (Create_File, Append_File, Delete_File, Create_Directory,
      Root_Modified);

   procedure Expect_Library_Error (Item : Library_Change);
   --  Fail unless the change Item, under //library, raises Use_Error.

   procedure Library_Part;
   --  Read the package's library files through //library/rose-core-tests,
   --  list //library, and check that nothing there can be changed. Petal
   --  doesn't bind library roles yet (#1521), so this gives the run-time
   --  system the Package_Library role's directory as one.

   procedure First_Part;
   --  Read, override and restore the library's files, and fill the
   --  cache.

   procedure Second_Part;
   --  Read the cache back, delete it, and find it made again.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Fail (Message);
      end if;
   end Check;

   ----------------
   -- Check_Line --
   ----------------

   procedure Check_Line (Path, Expected : String) is
      Got : constant String := First_Line (Path);
   begin
      if Got /= Expected then
         Fail (Path & ": expected '" & Expected & "' but got '"
               & Got & "'");
      end if;
   end Check_Line;

   --------------
   -- Clean_Up --
   --------------

   procedure Clean_Up is

      procedure Delete (Path : String; Is_Directory : Boolean);
      --  Delete Path from the package state, if it is there. A name that
      --  is only in the library raises Use_Error, and one that is in
      --  neither raises Name_Error: both are left alone.

      ------------
      -- Delete --
      ------------

      procedure Delete (Path : String; Is_Directory : Boolean) is
      begin
         if Is_Directory then
            Dirs.Delete_Directory (Path);
         else
            Dirs.Delete_File (Path);
         end if;
      exception
         when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error =>
            null;
      end Delete;

   begin
      Delete (Greeting, False);
      Delete (Inner, False);
      Delete (Notes, False);
      Delete (Modules & "/Extra.txt", False);
      Delete (Modules & "/Copy.txt", False);
      Delete (Modules & "/deep", True);
      Delete (Modules, True);
      Delete ("//state/fresh", True);
   end Clean_Up;

   -------------------
   -- Count_Entries --
   -------------------

   function Count_Entries (Directory : String) return Natural is
      Count : Natural := 0;

      procedure Process (Item : Dirs.Directory_Entry_Type);

      -------------
      -- Process --
      -------------

      procedure Process (Item : Dirs.Directory_Entry_Type) is
         pragma Unreferenced (Item);
      begin
         Count := Count + 1;
      end Process;

   begin
      Dirs.Search (Directory, "*", (others => True), Process'Access);
      return Count;
   end Count_Entries;

   ------------------
   -- Expect_Error --
   ------------------

   procedure Expect_Error (Item : Change) is
      File : Ada.Text_IO.File_Type;
   begin
      case Item is
         when Append_Library =>
            Ada.Text_IO.Open (File, Ada.Text_IO.Append_File, Notes);
            Ada.Text_IO.Close (File);
         when Delete_Library =>
            Dirs.Delete_File (Notes);
         when Rename_Library =>
            Dirs.Rename (Notes, "//state/Renamed.txt");
         when Create_Existing_Directory =>
            Dirs.Create_Directory (Modules);
      end case;
      Fail (Change'Image (Item) & " was not refused");
   exception
      when Ada.IO_Exceptions.Use_Error =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Expect_Error;

   --------------------------
   -- Expect_Library_Error --
   --------------------------

   procedure Expect_Library_Error (Item : Library_Change) is
      File : Ada.Text_IO.File_Type;
   begin
      case Item is
         when Create_File =>
            Ada.Text_IO.Create
              (File, Ada.Text_IO.Out_File, Library_Root & "/New.txt");
            Ada.Text_IO.Close (File);
         when Append_File =>
            Ada.Text_IO.Open
              (File, Ada.Text_IO.Append_File, Library_Root & "/Notes.txt");
            Ada.Text_IO.Close (File);
         when Delete_File =>
            Dirs.Delete_File (Library_Root & "/Notes.txt");
         when Create_Directory =>
            Dirs.Create_Directory (Library_Root & "/fresh");
         when Root_Modified =>
            declare
               Unused : constant Ada.Calendar.Time :=
                 Dirs.Modification_Time ("//library");
            begin
               null;
            end;
      end case;
      Fail (Library_Change'Image (Item) & " was not refused");
   exception
      when Ada.IO_Exceptions.Use_Error =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
   end Expect_Library_Error;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Ada.Text_IO.Put_Line ("state test failed: " & Message);
      raise Program_Error with Message;
   end Fail;

   ----------------
   -- First_Line --
   ----------------

   function First_Line (Path : String) return String is
      File   : Ada.Text_IO.File_Type;
      Buffer : String (1 .. 80);
      Last   : Natural;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
      Ada.Text_IO.Get_Line (File, Buffer, Last);
      Ada.Text_IO.Close (File);
      return Buffer (1 .. Last);
   end First_Line;

   ----------------
   -- First_Part --
   ----------------

   procedure First_Part is
   begin
      Clean_Up;

      --  The library's files, through //state, two directories down.

      Check_Line (Greeting, "library greeting");
      Check_Line (Inner, "library inner");
      Check (Dirs.Exists (Notes), "Exists (" & Notes & ")");
      Check (Dirs.Kind (Modules) = Dirs.Directory, "Kind (" & Modules & ")");
      Check (Count_Entries (Modules) = 2,
             Modules & " doesn't list Greeting.txt and deep");

      --  A library file can't be changed in place (ADR 0060, section
      --  3).

      for Item in Change loop
         Expect_Error (Item);
      end loop;

      --  An override hides the library's file, and the directory it is
      --  in lists each name once.

      Write_File (Greeting, "user greeting");
      Check_Line (Greeting, "user greeting");
      Check (Count_Entries (Modules) = 2,
             Modules & " doesn't list each name once");
      Write_File (Modules & "/Extra.txt", "extra");
      Check (Count_Entries (Modules) = 3,
             Modules & " doesn't list Extra.txt");

      --  Below a directory that the package state has, in one that only
      --  the library has.

      Write_File (Inner, "user inner");
      Check_Line (Inner, "user inner");

      --  Deleting an override shows the library's file again.

      Dirs.Delete_File (Greeting);
      Check_Line (Greeting, "library greeting");
      Dirs.Delete_File (Inner);
      Check_Line (Inner, "library inner");

      --  A file of the package state's own can be appended to.

      declare
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Open (File, Ada.Text_IO.Append_File,
                           Modules & "/Extra.txt");
         Ada.Text_IO.Put_Line (File, "more");
         Ada.Text_IO.Close (File);
      end;
      Check_Line (Modules & "/Extra.txt", "extra");

      --  Copying writes in the package state, over a library file too.

      Dirs.Copy_File (Notes, Modules & "/Copy.txt");
      Check_Line (Modules & "/Copy.txt", "library notes");
      Dirs.Copy_File (Modules & "/Extra.txt", Notes);
      Check_Line (Notes, "extra");
      Dirs.Delete_File (Notes);
      Check_Line (Notes, "library notes");

      Dirs.Create_Directory ("//state/fresh");
      Check (Dirs.Kind ("//state/fresh") = Dirs.Directory,
             "Create_Directory (//state/fresh)");

      --  Deleting the package state's directory shows the library's.

      Clean_Up;
      Check (not Dirs.Exists ("//state/fresh"), "//state/fresh is left");
      Check (not Dirs.Exists (Modules & "/Extra.txt"),
             Modules & "/Extra.txt is left");
      Check_Line (Greeting, "library greeting");

      --  The cache is made when it is first named, in the package state.

      Dirs.Create_Path ("//cache/images");
      Write_File (Entry_Path, "cached");
      Check_Line (Entry_Path, "cached");
      Check_Line ("//state/cache/images/entry.txt", "cached");

      Library_Part;
   end First_Part;

   ------------------
   -- Library_Part --
   ------------------

   procedure Library_Part is
   begin
      Rose.Paths.Use_Library
        ("Rose.Core.Tests", Package_Library.Directory_Cap);

      --  The library's files, without the package state over them.

      Check_Line (Library_Root & "/modules/Greeting.txt", "library greeting");
      Check_Line (Library_Root & "/modules/deep/Inner.txt", "library inner");
      Check (Dirs.Kind (Library_Root) = Dirs.Directory,
             "Kind (" & Library_Root & ")");
      Check (Count_Entries (Library_Root & "/modules") = 2,
             Library_Root & "/modules doesn't list Greeting.txt and deep");

      --  Without the names role, //library lists the library roles'
      --  packages, and nothing else.

      Check (Dirs.Exists ("//library"), "//library doesn't exist");
      Check (Dirs.Kind ("//library") = Dirs.Directory, "Kind (//library)");
      Check (Count_Entries ("//library") = 1,
             "//library doesn't list one package");
      Check (Dirs.Exists (Library_Root), Library_Root & " is not listed");

      --  A package that has no library role isn't there.

      Check (not Dirs.Exists ("//library/nonesuch"),
             "//library/nonesuch exists");
      declare
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Open
           (File, Ada.Text_IO.In_File, "//library/nonesuch/Notes.txt");
         Ada.Text_IO.Close (File);
         Fail ("//library/nonesuch/Notes.txt was opened");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;

      --  Nothing in the library can be changed.

      for Item in Library_Change loop
         Expect_Library_Error (Item);
      end loop;

      --  Relative names follow the default directory, under //library
      --  too. This comes last: the command has no current directory to
      --  go back to.

      Dirs.Set_Directory ("//library");
      Check_Line ("rose-core-tests/Notes.txt", "library notes");
      Dirs.Set_Directory ("rose-core-tests/modules");
      Check_Line ("Greeting.txt", "library greeting");
      Check_Line ("../Notes.txt", "library notes");
   end Library_Part;

   -----------------
   -- Second_Part --
   -----------------

   procedure Second_Part is
   begin

      --  The cache is kept between runs.

      Check_Line (Entry_Path, "cached");

      --  Anyone can delete the cache (ADR 0060, section 2), and it is
      --  made again, empty, the next time it is named.

      Dirs.Delete_Tree ("//state/cache");
      Check (not Dirs.Exists ("//state/cache"), "//state/cache is left");
      Check (not Dirs.Exists (Entry_Path), Entry_Path & " is left");
      Check (Dirs.Kind ("//state/cache") = Dirs.Directory,
             "//cache was not made again");
      Check (Count_Entries ("//cache") = 0, "//cache is not empty");

      Check (Count_Entries (Modules) = 2,
             Modules & " doesn't list the library's entries");
   end Second_Part;

   ----------------
   -- Write_File --
   ----------------

   procedure Write_File (Path, Line : String) is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
      Ada.Text_IO.Put_Line (File, Line);
      Ada.Text_IO.Close (File);
   end Write_File;

begin
   if Part = "first" then
      First_Part;
   elsif Part = "second" then
      Second_Part;
   else
      Fail ("PART is first or second, not '" & Part & "'");
   end if;

   Ada.Text_IO.Put_Line ("state test passed: " & Part);
end Rose.Core.Tests.State_Test;
