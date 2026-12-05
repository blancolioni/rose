with Ada.Calendar;
with Ada.Directories.Hierarchical_File_Names;
with Ada.IO_Exceptions;
with Ada.Text_IO;

with Rose.Paths;

procedure Rose.Core.Directories_Test
  (Current_Writable_Directory : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Name                       : String)
is

   --  The run-time system reaches the current directory itself (ADR
   --  0045, ADR 0056). The command asks for the role so that petal gives
   --  it, and uses its caps only to make the current directory read-only
   --  for the second part of the test, and writable again after it.

   package Dirs renames Ada.Directories;
   package Names renames Ada.Directories.Hierarchical_File_Names;

   use type Dirs.File_Kind;
   use type Dirs.File_Size;
   use type Dirs.Name_Case_Kind;
   use type Rose.Paths.View;

   Root : constant String := "//./" & Name;
   --  The directory the test works in, under the granted directory.

   Ordinary_Only  : constant Dirs.Filter_Type :=
     (Dirs.Ordinary_File => True, others => False);
   Directory_Only : constant Dirs.Filter_Type :=
     (Dirs.Directory => True, others => False);

   procedure Fail (Message : String)
     with No_Return;
   --  Report Message and fail the command.

   procedure Check (Condition : Boolean; Message : String);
   --  Fail with Message unless Condition.

   procedure Check_Equal (Got, Expected, What : String);
   --  Fail unless Got is Expected.

   procedure Write_File (Path, Line : String);
   --  Create Path with Ada.Text_IO, holding Line.

   function First_Line (Path : String) return String;
   --  The first line of Path, read with Ada.Text_IO.

   function Count_Entries
     (Directory : String;
      Pattern   : String;
      Filter    : Dirs.Filter_Type := (others => True))
      return Natural;
   --  The number of entries that a search finds.

   procedure Refused_Name (Path : String);
   --  Fail unless Full_Name (Path) raises Name_Error.

   procedure Refused_Directory (Path : String);
   --  Fail unless Set_Directory (Path) raises Name_Error.

   type Change is
     (Create_Directory, Create_Path, Delete_File, Delete_Directory,
      Delete_Tree, Rename, Copy_New, Copy_Replace, Text_Create,
      Text_Rewrite);

   procedure Expect_Use_Error (Item : Change);
   --  Fail unless the change Item raises Use_Error.

   procedure Writable_Part;
   --  Changes, searches and names, under a writable current directory.

   procedure Read_Only_Part;
   --  Use_Error for each change, under a read-only current directory.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         Fail (Message);
      end if;
   end Check;

   -----------------
   -- Check_Equal --
   -----------------

   procedure Check_Equal (Got, Expected, What : String) is
   begin
      if Got /= Expected then
         Fail (What & ": expected '" & Expected & "' but got '"
               & Got & "'");
      end if;
   end Check_Equal;

   -------------------
   -- Count_Entries --
   -------------------

   function Count_Entries
     (Directory : String;
      Pattern   : String;
      Filter    : Dirs.Filter_Type := (others => True))
      return Natural
   is
      Count : Natural := 0;

      procedure Process (Item : Dirs.Directory_Entry_Type);

      -------------
      -- Process --
      -------------

      procedure Process (Item : Dirs.Directory_Entry_Type) is
      begin
         Check (Filter (Dirs.Kind (Item)),
                Dirs.Simple_Name (Item) & " doesn't pass the filter");
         Count := Count + 1;
      end Process;

   begin
      Dirs.Search (Directory, Pattern, Filter, Process'Access);
      return Count;
   end Count_Entries;

   ----------------------
   -- Expect_Use_Error --
   ----------------------

   procedure Expect_Use_Error (Item : Change) is
      File : Ada.Text_IO.File_Type;
   begin
      case Item is
         when Create_Directory =>
            Dirs.Create_Directory ("new");
         when Create_Path =>
            Dirs.Create_Path ("new/path");
         when Delete_File =>
            Dirs.Delete_File ("one.txt");
         when Delete_Directory =>
            Dirs.Delete_Directory ("empty");
         when Delete_Tree =>
            Dirs.Delete_Tree ("a");
         when Rename =>
            Dirs.Rename ("one.txt", "renamed.txt");
         when Copy_New =>
            Dirs.Copy_File ("one.txt", "new.txt");
         when Copy_Replace =>
            Dirs.Copy_File ("one.txt", "two.ads");
         when Text_Create =>
            Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, "new.txt");
            Ada.Text_IO.Close (File);
         when Text_Rewrite =>
            Ada.Text_IO.Open (File, Ada.Text_IO.Out_File, "one.txt");
            Ada.Text_IO.Close (File);
      end case;
      Fail (Change'Image (Item) & " was not refused");
   exception
      when Ada.IO_Exceptions.Use_Error =>
         null;
      when Ada.IO_Exceptions.Name_Error =>

         --  Ada.Text_IO's Create of a new name raises Name_Error for a
         --  missing right, as GNAT's System.File_IO decides (#1124).

         if Item /= Text_Create then
            Fail (Change'Image (Item) & " raised Name_Error");
         end if;
   end Expect_Use_Error;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Ada.Text_IO.Put_Line ("directories test failed: " & Message);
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

   --------------------
   -- Read_Only_Part --
   --------------------

   procedure Read_Only_Part is
   begin

      --  The granted directory, //., is now read-only, as if the command
      --  had declared Files.Current_Directory. The default directory
      --  stays where it was, and its rights follow //.

      Rose.Paths.Use_Role
        ("Files.Current_Directory",
         Current_Writable_Directory.Directory_Cap);
      Check (Rose.Paths.Current_View = Rose.Paths.Read_Only,
             "the current directory is not read-only");
      Check_Equal (Dirs.Current_Directory, Root,
                   "the default directory after the view changed");

      for Item in Change loop
         Expect_Use_Error (Item);
      end loop;

      --  Nothing changed, and looking still works.

      Check (Dirs.Exists ("one.txt"), "one.txt went");
      Check (Dirs.Exists ("empty"), "empty went");
      Check (Dirs.Exists ("a/b/c/deep.txt"), "a/b/c/deep.txt went");
      Check (not Dirs.Exists ("new.txt"), "new.txt was made");
      Check (not Dirs.Exists ("new"), "new was made");
      Check (not Dirs.Exists ("renamed.txt"), "renamed.txt was made");
      Check_Equal (First_Line ("one.txt"), "hello", "one.txt read-only");
      Check_Equal (First_Line ("two.ads"), "two", "two.ads read-only");
      Check (Dirs.Size ("one.txt") = 6, "the size of one.txt read-only");
      Check (Count_Entries (".", "*.ad?", Ordinary_Only) = 2,
             "a read-only search");

      Rose.Paths.Use_Role
        ("Files.Current_Writable_Directory",
         Current_Writable_Directory.Writable_Directory_Cap);
      Check (Rose.Paths.Current_View = Rose.Paths.Writable,
             "the current directory is not writable again");
   end Read_Only_Part;

   -----------------------
   -- Refused_Directory --
   -----------------------

   procedure Refused_Directory (Path : String) is
   begin
      Dirs.Set_Directory (Path);
      Fail ("Set_Directory (" & Path & ") was not refused");
   exception
      when Ada.IO_Exceptions.Name_Error =>
         null;
   end Refused_Directory;

   ------------------
   -- Refused_Name --
   ------------------

   procedure Refused_Name (Path : String) is
   begin
      Check_Equal (Dirs.Full_Name (Path), "(refused)",
                   "Full_Name (" & Path & ")");
   exception
      when Ada.IO_Exceptions.Name_Error =>
         null;
   end Refused_Name;

   -------------------
   -- Writable_Part --
   -------------------

   procedure Writable_Part is
   begin

      --  Full names, and the default directory.

      Check_Equal (Dirs.Current_Directory, "//.", "the initial directory");
      Check_Equal (Dirs.Full_Name ("x/y"), "//./x/y", "Full_Name (x/y)");
      Check_Equal (Dirs.Full_Name ("x/../y"), "//./y", "Full_Name (x/../y)");
      Check_Equal (Dirs.Full_Name ("//./x/./y/"), "//./x/y",
                   "Full_Name (//./x/./y/)");
      Check_Equal (Dirs.Full_Name ("//system/version"), "//system/version",
                   "Full_Name (//system/version)");
      Refused_Name ("..");
      Refused_Name ("x/../..");
      Refused_Name ("//system/..");
      Refused_Name ("/x");
      Refused_Name ("a//b");
      Refused_Name ("x:y");

      --  Arithmetic on names.

      Check_Equal (Dirs.Simple_Name ("//./x/y.z"), "y.z", "Simple_Name");
      Check_Equal (Dirs.Containing_Directory ("//./x/y.z"), "//./x",
                   "Containing_Directory");
      Check_Equal (Dirs.Containing_Directory ("y.z"), "//.",
                   "Containing_Directory of a simple name");
      Check_Equal (Dirs.Extension ("//./x/y.z"), "z", "Extension");
      Check_Equal (Dirs.Base_Name ("//./x/y.z"), "y", "Base_Name");
      Check_Equal (Dirs.Compose ("//./x", "y", "z"), "//./x/y.z", "Compose");
      Check (Dirs.Name_Case_Equivalence ("x") = Dirs.Case_Sensitive,
             "Name_Case_Equivalence");
      begin
         Check_Equal (Dirs.Containing_Directory ("//."), "(refused)",
                      "Containing_Directory of //.");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;

      Check (Names.Is_Root_Directory_Name ("//."), "//. is not a root");
      Check (Names.Is_Root_Directory_Name ("//system/"),
             "//system/ is not a root");
      Check (not Names.Is_Root_Directory_Name ("//./a"), "//./a is a root");
      Check (Names.Is_Full_Name ("//system/version"), "Is_Full_Name");
      Check (not Names.Is_Full_Name ("a/b"), "a/b is a full name");
      Check (Names.Is_Relative_Name ("a/b"), "Is_Relative_Name");
      Check (Names.Is_Simple_Name ("b.c"), "Is_Simple_Name");
      Check (not Names.Is_Simple_Name ("a/b"), "a/b is a simple name");
      Check (Names.Is_Parent_Directory_Name (".."),
             "Is_Parent_Directory_Name");
      Check (Names.Is_Current_Directory_Name ("."),
             "Is_Current_Directory_Name");
      Check_Equal (Names.Initial_Directory ("//./a/b"), "//.",
                   "Initial_Directory of a full name");
      Check_Equal (Names.Relative_Name ("//./a/b"), "a/b",
                   "Relative_Name of a full name");
      Check_Equal (Names.Initial_Directory ("a/b"), "a",
                   "Initial_Directory of a relative name");
      Check_Equal (Names.Relative_Name ("a/b"), "b",
                   "Relative_Name of a relative name");
      Check_Equal (Names.Compose ("//.", "a/b", "c"), "//./a/b.c",
                   "Hierarchical_File_Names.Compose");

      --  A run that failed part way may have left the directory.

      if Dirs.Exists (Name) then
         Dirs.Delete_Tree (Name);
      end if;
      Check (not Dirs.Exists (Name), Name & " is still there");

      --  Creating directories.

      Dirs.Create_Path (Name & "/a/b/c");
      Check (Dirs.Kind (Name & "/a/b/c") = Dirs.Directory,
             "Create_Path made no directory");
      Dirs.Create_Path (Name & "/a/b/c");
      Dirs.Create_Directory (Name & "/sub");
      Dirs.Create_Directory (Name & "/empty");
      begin
         Dirs.Create_Directory (Name & "/sub");
         Fail ("Create_Directory of an existing name was not refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;

      --  Moving the default directory, with ".." no higher than //.

      Dirs.Set_Directory (Name);
      Check_Equal (Dirs.Current_Directory, Root, "Set_Directory (Name)");
      Check_Equal (Dirs.Full_Name ("a"), Root & "/a", "Full_Name (a)");
      Check_Equal (Dirs.Full_Name (".."), "//.", "Full_Name (..)");
      Refused_Name ("../..");
      Dirs.Set_Directory ("a/b");
      Check_Equal (Dirs.Current_Directory, Root & "/a/b",
                   "Set_Directory (a/b)");
      Dirs.Set_Directory ("..");
      Check_Equal (Dirs.Current_Directory, Root & "/a",
                   "Set_Directory (..)");
      Dirs.Set_Directory (Dirs.Current_Directory);
      Check_Equal (Dirs.Current_Directory, Root & "/a",
                   "Set_Directory (Current_Directory)");
      Dirs.Set_Directory ("//.");
      Check_Equal (Dirs.Current_Directory, "//.", "Set_Directory (//.)");
      Dirs.Set_Directory (Root);
      Check_Equal (Dirs.Current_Directory, Root, "Set_Directory (Root)");
      Refused_Directory ("nosuch");
      Refused_Directory ("//nosuch");
      Refused_Directory ("../..");
      Check_Equal (Dirs.Current_Directory, Root,
                   "the directory after a refused Set_Directory");

      --  Ada.Text_IO's relative names start from the default directory.

      Write_File ("one.txt", "hello");
      Write_File ("two.ads", "two");
      Write_File ("three.adb", "three");
      Check (Dirs.Exists (Root & "/one.txt"),
             "Text_IO didn't create one.txt in the default directory");
      Check (not Dirs.Exists ("//./one.txt"),
             "Text_IO created one.txt in //.");

      --  Kinds, sizes and times.

      Check (Dirs.Kind ("one.txt") = Dirs.Ordinary_File, "Kind (one.txt)");
      Check (Dirs.Kind ("a") = Dirs.Directory, "Kind (a)");
      Check (Dirs.Kind ("//.") = Dirs.Directory, "Kind (//.)");
      Check (Dirs.Size ("one.txt") = 6, "Size (one.txt)");
      Check (Dirs.Exists (".."), ".. doesn't exist");
      Check (not Dirs.Exists ("nosuch"), "nosuch exists");
      Check (not Dirs.Exists ("nosuch/x"), "nosuch/x exists");
      Check (not Dirs.Exists ("//nosuch/x"), "//nosuch/x exists");
      begin
         Check (Dirs.Size ("a") = 0, "Size (a)");
         Fail ("Size of a directory was not refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;
      begin
         Check (Dirs.Kind ("nosuch") = Dirs.Directory, "Kind (nosuch)");
         Fail ("Kind of a missing name was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;

      declare
         Search   : Dirs.Search_Type;
         Item     : Dirs.Directory_Entry_Type;
         Has_Time : Boolean := True;
         Time     : Ada.Calendar.Time;
      begin
         begin
            Time := Dirs.Modification_Time ("one.txt");
            Check (Ada.Calendar.Year (Time) >= 2020,
                   "one.txt's time is before 2020");
         exception
            when Ada.IO_Exceptions.Use_Error =>
               Has_Time := False;
         end;

         Dirs.Start_Search (Search, ".", "one.txt");
         Check (Dirs.More_Entries (Search), "no one.txt in a search");
         Dirs.Get_Next_Entry (Search, Item);
         Check (not Dirs.More_Entries (Search), "two one.txt in a search");
         begin
            Check (Has_Time
                   and then Ada.Calendar."=" (Dirs.Modification_Time (Item),
                                              Time),
                   "a search's time is not Modification_Time's");
         exception
            when Ada.IO_Exceptions.Use_Error =>
               Check (not Has_Time, "a search has no time for one.txt");
         end;
         Dirs.End_Search (Search);

         Ada.Text_IO.Put_Line
           (if Has_Time then "directories test: files have times"
            else "directories test: files have no times");
      end;

      --  Searches, with patterns and filters.

      Check (Count_Entries (".", "*.ad?", Ordinary_Only) = 2,
             "a search for *.ad?");
      Check (Count_Entries (".", "", Directory_Only) = 3,
             "a search for directories");
      Check (Count_Entries (".", "[ot]*") = 3, "a search for [ot]*");
      Check (Count_Entries (Root, "*") = 6, "a search of everything");
      Check (Count_Entries ("a/b", "") = 1, "a search of a/b");

      begin
         Check (Count_Entries (".", "[") = 0, "a search for [");
         Fail ("the pattern [ was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;

      begin
         Check (Count_Entries ("one.txt", "") = 0, "a search of one.txt");
         Fail ("a search of a file was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;

      declare
         Search : Dirs.Search_Type;
         Item   : Dirs.Directory_Entry_Type;
         Count  : Natural := 0;
      begin
         Dirs.Start_Search (Search, ".", "*.ad?", Ordinary_Only);

         --  The search read the directory when it started.

         Write_File ("four.ads", "four");

         while Dirs.More_Entries (Search) loop
            Dirs.Get_Next_Entry (Search, Item);
            Count := Count + 1;
            Check_Equal (Dirs.Full_Name (Item),
                         Root & "/" & Dirs.Simple_Name (Item),
                         "a search entry's full name");
            Check (Dirs.Kind (Item) = Dirs.Ordinary_File,
                   "a search entry's kind");
            Check (Dirs.Size (Item) = Dirs.Size (Dirs.Simple_Name (Item)),
                   "a search entry's size");
         end loop;
         Dirs.End_Search (Search);

         Check (Count = 2, "a search saw a file made after it started");
         Check (Dirs.Exists ("four.ads"), "four.ads wasn't made");
         Dirs.Delete_File ("four.ads");
         Check (not Dirs.Exists ("four.ads"), "four.ads wasn't deleted");
      end;

      --  Rename, within one directory only.

      Dirs.Rename ("one.txt", "uno.txt");
      Check (not Dirs.Exists ("one.txt") and then Dirs.Exists ("uno.txt"),
             "Rename (one.txt, uno.txt)");
      Dirs.Rename (Root & "/uno.txt", "one.txt");
      Check (Dirs.Exists ("one.txt"), "Rename by full name");
      Dirs.Rename ("sub", "sub2");
      Check (Dirs.Kind ("sub2") = Dirs.Directory, "Rename of a directory");
      Dirs.Rename ("sub2", "sub");
      begin
         Dirs.Rename ("one.txt", "a/one.txt");
         Fail ("Rename between directories was not refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;
      begin
         Dirs.Rename ("one.txt", "two.ads");
         Fail ("Rename to an existing name was not refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;
      begin
         Dirs.Rename ("nosuch", "other");
         Fail ("Rename of a missing name was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;
      Check_Equal (First_Line ("one.txt"), "hello", "one.txt after Rename");

      --  Copy_File, to a new file and over one.

      Dirs.Copy_File ("one.txt", "copy.txt");
      Check_Equal (First_Line ("copy.txt"), "hello", "a new copy");
      Dirs.Copy_File ("two.ads", "copy.txt");
      Check_Equal (First_Line ("copy.txt"), "two", "a replacing copy");
      Check (Dirs.Size ("copy.txt") = 4, "the size of a replacing copy");
      Dirs.Copy_File ("one.txt", "a/b/c/deep.txt");
      Check_Equal (First_Line ("a/b/c/deep.txt"), "hello", "a deep copy");
      begin
         Dirs.Copy_File ("a", "x");
         Fail ("Copy_File of a directory was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;
      begin
         Dirs.Copy_File ("one.txt", "a");
         Fail ("Copy_File over a directory was not refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;

      --  Deleting.

      Dirs.Delete_File ("copy.txt");
      Check (not Dirs.Exists ("copy.txt"), "Delete_File (copy.txt)");
      begin
         Dirs.Delete_File ("a");
         Fail ("Delete_File of a directory was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;
      begin
         Dirs.Delete_File ("nosuch");
         Fail ("Delete_File of a missing name was not refused");
      exception
         when Ada.IO_Exceptions.Name_Error =>
            null;
      end;
      begin
         Dirs.Delete_Directory ("a");
         Fail ("Delete_Directory of a directory with entries was not"
               & " refused");
      exception
         when Ada.IO_Exceptions.Use_Error =>
            null;
      end;
      Dirs.Delete_Directory ("sub");
      Check (not Dirs.Exists ("sub"), "Delete_Directory (sub)");
   end Writable_Part;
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
   Writable_Part;
   Read_Only_Part;

   --  Delete_Tree, depth first, and never of a root.

   Dirs.Set_Directory ("//.");
   begin
      Dirs.Delete_Tree ("//.");
      Fail ("Delete_Tree (//.) was not refused");
   exception
      when Ada.IO_Exceptions.Use_Error =>
         null;
   end;
   Dirs.Delete_Tree (Name);
   Check (not Dirs.Exists (Name), "Delete_Tree left " & Name);

   Ada.Text_IO.Put_Line ("directories test passed");
end Rose.Core.Directories_Test;
