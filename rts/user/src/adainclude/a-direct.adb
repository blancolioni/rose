with Ada.Unchecked_Deallocation;

with System.Regexp;

with Rose.Named_Files;

package body Ada.Directories is

   --  Not GNAT's body: Rose's own, over Rose.Named_Files (ADR 0056). This
   --  body does the arithmetic on names and keeps the searches; the
   --  provider that Rose.Paths sets resolves the names, from the default
   --  directory, and makes the changes. Full names start with "//", and
   --  "//." is the directory that the command was granted.

   package Named renames Rose.Named_Files;

   use Ada.Strings.Unbounded;
   use type Named.Entry_Kind;
   use type Named.Time_Stamp;

   type Entry_Node;
   type Entry_Access is access Entry_Node;

   type Entry_Node is
      record
         Name     : Unbounded_String;
         Kind     : File_Kind;
         Size     : File_Size;
         Modified : Named.Time_Stamp;
         Next     : Entry_Access;
      end record;
   --  An entry of a directory, as it was when it was read.

   type Search_State is
      record
         Directory : Unbounded_String;
         --  The directory's full name.
         First     : Entry_Access;
         --  The entries not yet given by Get_Next_Entry.
      end record;

   procedure Free is
     new Ada.Unchecked_Deallocation (Entry_Node, Entry_Access);

   procedure Free is
     new Ada.Unchecked_Deallocation (Search_State, Search_Ptr);

   procedure Free_List (First : in out Entry_Access);
   --  Free First and the entries after it.

   type Receiver_Type is limited new Named.Entry_Receiver with
      record
         First, Last : Entry_Access;
         Filter      : Filter_Type := [others => True];
         Has_Pattern : Boolean := False;
         Pattern     : System.Regexp.Regexp;
         Names_Only  : Boolean := False;
         --  Keep each wanted entry's name and kind, without asking for
         --  its size and time (Delete_Tree).
      end record;

   overriding function Want
     (Receiver : in out Receiver_Type;
      Name     : String;
      Kind     : Named.Entry_Kind)
      return Boolean;

   overriding procedure Add
     (Receiver : in out Receiver_Type;
      Name     : String;
      Kind     : Named.Entry_Kind;
      Size     : Named.Byte_Count;
      Modified : Named.Time_Stamp);

   procedure Append
     (Receiver : in out Receiver_Type'Class;
      Name     : String;
      Kind     : File_Kind;
      Size     : File_Size;
      Modified : Named.Time_Stamp);

   function To_Kind (Kind : Named.Entry_Kind) return File_Kind
   is (case Kind is
          when Named.Directory     => Directory,
          when Named.Ordinary_File => Ordinary_File,
          when Named.Special_File  => Special_File);

   function To_Time (Stamp : Named.Time_Stamp) return Ada.Calendar.Time;
   --  Stamp, which isn't 0, as an Ada.Calendar time. Rose's times are UTC,
   --  and so is Ada.Calendar's, since Rose has no time zones (#497).

   function Provider return not null access Named.Named_File_Provider'Class;
   --  The provider; Use_Error if the program has none, which means it
   --  has no directories.

   function Rebase (Text : String) return String;
   --  Text, with a lower bound of 1.

   procedure Check_Name (Name : String);
   --  Raise Name_Error unless Name is a valid name.

   ---------
   -- Add --
   ---------

   overriding procedure Add
     (Receiver : in out Receiver_Type;
      Name     : String;
      Kind     : Named.Entry_Kind;
      Size     : Named.Byte_Count;
      Modified : Named.Time_Stamp)
   is
   begin
      Append (Receiver, Name, To_Kind (Kind), File_Size (Size), Modified);
   end Add;

   ------------
   -- Append --
   ------------

   procedure Append
     (Receiver : in out Receiver_Type'Class;
      Name     : String;
      Kind     : File_Kind;
      Size     : File_Size;
      Modified : Named.Time_Stamp)
   is
      Node : constant Entry_Access :=
        new Entry_Node'(Name     => To_Unbounded_String (Name),
                        Kind     => Kind,
                        Size     => Size,
                        Modified => Modified,
                        Next     => null);
   begin
      if Receiver.Last = null then
         Receiver.First := Node;
      else
         Receiver.Last.Next := Node;
      end if;
      Receiver.Last := Node;
   end Append;

   ---------------
   -- Base_Name --
   ---------------

   function Base_Name (Name : String) return String is
      Simple : constant String := Simple_Name (Name);
   begin
      if Simple = "." or else Simple = ".." then
         return Simple;
      end if;

      for I in reverse Simple'Range loop
         if Simple (I) = '.' then
            return Simple (Simple'First .. I - 1);
         end if;
      end loop;
      return Simple;
   end Base_Name;

   ----------------
   -- Check_Name --
   ----------------

   procedure Check_Name (Name : String) is
   begin
      if not Named.Is_Valid_Name (Name) then
         raise Name_Error with "'" & Name & "' is not a valid name";
      end if;
   end Check_Name;

   -------------
   -- Compose --
   -------------

   function Compose
     (Containing_Directory : String := "";
      Name                 : String;
      Extension            : String := "") return String
   is
   begin
      if Containing_Directory /= "" then
         Check_Name (Containing_Directory);
      end if;

      Check_Name (Name);
      for Ch of Name loop
         if Ch = '/' then
            raise Name_Error with "'" & Name & "' is not a simple name";
         end if;
      end loop;

      for Ch of Extension loop
         if Ch = '/' then
            raise Name_Error
              with "'" & Extension & "' is not an extension";
         end if;
      end loop;

      declare
         Prefix : constant String :=
           (if Containing_Directory = "" then ""
            else Named.Without_Slash (Containing_Directory) & "/");
         Suffix : constant String :=
           (if Extension = "" then "" else "." & Extension);
      begin
         return Rebase (Prefix & Name & Suffix);
      end;
   end Compose;

   --------------------------
   -- Containing_Directory --
   --------------------------

   function Containing_Directory (Name : String) return String is
   begin
      Check_Name (Name);

      if Named.Is_Root (Name) then
         raise Use_Error
           with "'" & Name & "' is a root, which has no containing directory";
      end if;

      declare
         Text      : constant String := Named.Without_Slash (Name);
         Separator : constant Natural := Named.Last_Separator (Text);
         Last      : constant String :=
           Text ((if Separator = 0 then Text'First else Separator + 1)
                 .. Text'Last);
      begin

         --  A "." or ".." is resolved first (ADR 0056, section 7), and a
         --  simple name is in the default directory.

         if Last = "." or else Last = ".." then
            return Containing_Directory (Full_Name (Name));
         elsif Separator = 0 then
            return Current_Directory;
         else
            return Rebase (Text (Text'First .. Separator - 1));
         end if;
      end;
   end Containing_Directory;

   ---------------
   -- Copy_File --
   ---------------

   procedure Copy_File
     (Source_Name   : String;
      Target_Name   : String;
      Form          : String := "")
   is
      pragma Unreferenced (Form);
   begin
      Provider.Copy_File (Source_Name, Target_Name);
   end Copy_File;

   ----------------------
   -- Create_Directory --
   ----------------------

   procedure Create_Directory
     (New_Directory : String;
      Form          : String := "")
   is
      pragma Unreferenced (Form);
   begin
      Provider.Create_Directory (New_Directory);
   end Create_Directory;

   -----------------
   -- Create_Path --
   -----------------

   procedure Create_Path
     (New_Directory : String;
      Form          : String := "")
   is
      pragma Unreferenced (Form);
      Full : constant String := Provider.Full_Name (New_Directory);
      Root : constant Natural := Named.Root_Last (Full);
   begin

      --  Each step that is missing is created, in order (ADR 0056,
      --  section 3). Full has no "." or "..", and no "/" at its end.

      if Provider.Kind (Full (Full'First .. Root)) /= Named.Directory then
         raise Name_Error with Full (Full'First .. Root) & ": not found";
      end if;

      for I in Root + 1 .. Full'Last + 1 loop
         if I > Full'Last or else (I > Root + 1 and then Full (I) = '/') then
            declare
               Step : String renames Full (Full'First .. I - 1);
            begin
               if not Provider.Exists (Step) then
                  Provider.Create_Directory (Step);
               elsif Provider.Kind (Step) /= Named.Directory then
                  raise Use_Error with Step & " is not a directory";
               end if;
            end;
         end if;
      end loop;
   end Create_Path;

   -----------------------
   -- Current_Directory --
   -----------------------

   function Current_Directory return String is
   begin
      return Rebase (Provider.Current_Directory);
   end Current_Directory;

   ----------------------
   -- Delete_Directory --
   ----------------------

   procedure Delete_Directory (Directory : String) is
   begin
      Provider.Delete_Directory (Directory);
   end Delete_Directory;

   -----------------
   -- Delete_File --
   -----------------

   procedure Delete_File (Name : String) is
   begin
      Provider.Delete_File (Name);
   end Delete_File;

   -----------------
   -- Delete_Tree --
   -----------------

   procedure Delete_Tree (Directory : String) is
      Full : constant String := Provider.Full_Name (Directory);
   begin

      --  Depth first: the directory's files, then its directories, then
      --  itself. What was deleted before a failure stays deleted (ADR
      --  0056, section 6).

      if Named.Is_Root (Full) then
         raise Use_Error with Full & ": a root can't be deleted";
      elsif Provider.Kind (Full) /= Named.Directory then
         raise Name_Error with Full & " is not a directory";
      end if;

      declare
         Receiver : Receiver_Type;
         Node     : Entry_Access;
      begin
         Receiver.Names_Only := True;
         Provider.List (Full, Receiver);

         begin
            Node := Receiver.First;
            while Node /= null loop
               if Node.Kind /= Ada.Directories.Directory then
                  Provider.Delete_File (Full & "/" & To_String (Node.Name));
               end if;
               Node := Node.Next;
            end loop;

            Node := Receiver.First;
            while Node /= null loop
               if Node.Kind = Ada.Directories.Directory then
                  Delete_Tree (Full & "/" & To_String (Node.Name));
               end if;
               Node := Node.Next;
            end loop;
         exception
            when others =>
               Free_List (Receiver.First);
               raise;
         end;

         Free_List (Receiver.First);
      end;

      Provider.Delete_Directory (Full);
   end Delete_Tree;

   ------------
   -- Exists --
   ------------

   function Exists (Name : String) return Boolean is
   begin
      if not Named.Has_Provider then
         Check_Name (Name);
         return False;
      end if;
      return Named.Provider.Exists (Name);
   end Exists;

   ---------------
   -- Extension --
   ---------------

   function Extension (Name : String) return String is
      Simple : constant String := Simple_Name (Name);
   begin
      if Simple = "." or else Simple = ".." then
         return "";
      end if;

      for I in reverse Simple'Range loop
         if Simple (I) = '.' then
            return Rebase (Simple (I + 1 .. Simple'Last));
         end if;
      end loop;
      return "";
   end Extension;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Search : in out Search_Type) is
   begin
      if Search.State /= null then
         Free_List (Search.State.First);
         Free (Search.State);
      end if;
   end Finalize;

   ---------------
   -- Free_List --
   ---------------

   procedure Free_List (First : in out Entry_Access) is
      Next : Entry_Access;
   begin
      while First /= null loop
         Next := First.Next;
         Free (First);
         First := Next;
      end loop;
   end Free_List;

   ---------------
   -- Full_Name --
   ---------------

   function Full_Name (Name : String) return String is
   begin
      return Rebase (Provider.Full_Name (Name));
   end Full_Name;

   function Full_Name (Directory_Entry : Directory_Entry_Type) return String
   is
   begin
      if not Directory_Entry.Valid then
         raise Status_Error with "the directory entry is not valid";
      end if;
      return To_String (Directory_Entry.Full_Name);
   end Full_Name;

   --------------------
   -- Get_Next_Entry --
   --------------------

   procedure Get_Next_Entry
     (Search          : in out Search_Type;
      Directory_Entry : out Directory_Entry_Type)
   is
      Node : Entry_Access;
   begin
      if not More_Entries (Search) then
         raise Status_Error with "the search has no more entries";
      end if;

      Node := Search.State.First;
      Search.State.First := Node.Next;

      Directory_Entry.Valid := True;
      Directory_Entry.Name := Node.Name;
      Directory_Entry.Full_Name :=
        Search.State.Directory & "/" & Node.Name;
      Directory_Entry.Kind := Node.Kind;
      Directory_Entry.Size := Node.Size;

      --  Attr_Error_Code says that the time isn't known (ADR 0056,
      --  section 3).

      if Node.Modified = 0 then
         Directory_Entry.Attr_Error_Code := 1;
         Directory_Entry.Modification_Time :=
           Ada.Calendar.Time_Of (1970, 1, 1);
      else
         Directory_Entry.Attr_Error_Code := 0;
         Directory_Entry.Modification_Time := To_Time (Node.Modified);
      end if;

      Free (Node);
   end Get_Next_Entry;

   ----------
   -- Kind --
   ----------

   function Kind (Name : String) return File_Kind is
   begin
      return To_Kind (Provider.Kind (Name));
   end Kind;

   function Kind (Directory_Entry : Directory_Entry_Type) return File_Kind is
   begin
      if not Directory_Entry.Valid then
         raise Status_Error with "the directory entry is not valid";
      end if;
      return Directory_Entry.Kind;
   end Kind;

   -----------------------
   -- Modification_Time --
   -----------------------

   function Modification_Time (Name : String) return Ada.Calendar.Time is
      Stamp : constant Named.Time_Stamp := Provider.Modified (Name);
   begin
      if Stamp = 0 then
         raise Use_Error with Name & ": the time is not known";
      end if;
      return To_Time (Stamp);
   end Modification_Time;

   function Modification_Time
     (Directory_Entry : Directory_Entry_Type) return Ada.Calendar.Time
   is
   begin
      if not Directory_Entry.Valid then
         raise Status_Error with "the directory entry is not valid";
      elsif Directory_Entry.Attr_Error_Code /= 0 then
         raise Use_Error
           with To_String (Directory_Entry.Full_Name)
             & ": the time is not known";
      end if;
      return Directory_Entry.Modification_Time;
   end Modification_Time;

   ------------------
   -- More_Entries --
   ------------------

   function More_Entries (Search : Search_Type) return Boolean is
   begin
      return Search.State /= null and then Search.State.First /= null;
   end More_Entries;

   ---------------------------
   -- Name_Case_Equivalence --
   ---------------------------

   function Name_Case_Equivalence (Name : String) return Name_Case_Kind is
   begin
      Check_Name (Name);
      return Case_Sensitive;
   end Name_Case_Equivalence;

   --------------
   -- Provider --
   --------------

   function Provider return not null access Named.Named_File_Provider'Class
   is
   begin
      if not Named.Has_Provider then
         raise Use_Error with "the program has no directories";
      end if;
      return Named.Provider;
   end Provider;

   ------------
   -- Rebase --
   ------------

   function Rebase (Text : String) return String is
      Result : constant String (1 .. Text'Length) := Text;
   begin
      return Result;
   end Rebase;

   ------------
   -- Rename --
   ------------

   procedure Rename (Old_Name, New_Name : String) is
   begin
      Provider.Rename (Old_Name, New_Name);
   end Rename;

   ------------
   -- Search --
   ------------

   procedure Search
     (Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := [others => True];
      Process   : not null access procedure
                                    (Directory_Entry : Directory_Entry_Type))
   is
      Entries : Search_Type;
      Item    : Directory_Entry_Type;
   begin
      Start_Search (Entries, Directory, Pattern, Filter);
      while More_Entries (Entries) loop
         Get_Next_Entry (Entries, Item);
         Process (Item);
      end loop;
      End_Search (Entries);
   end Search;

   -------------------
   -- Set_Directory --
   -------------------

   procedure Set_Directory (Directory : String) is
   begin
      Provider.Set_Directory (Directory);
   end Set_Directory;

   -----------------
   -- Simple_Name --
   -----------------

   function Simple_Name (Name : String) return String is
   begin
      Check_Name (Name);

      declare
         Text      : constant String := Named.Without_Slash (Name);
         Separator : constant Natural := Named.Last_Separator (Text);
      begin
         if Separator = 0 then
            return Rebase (Text);
         else
            return Rebase (Text (Separator + 1 .. Text'Last));
         end if;
      end;
   end Simple_Name;

   function Simple_Name (Directory_Entry : Directory_Entry_Type) return String
   is
   begin
      if not Directory_Entry.Valid then
         raise Status_Error with "the directory entry is not valid";
      end if;
      return To_String (Directory_Entry.Name);
   end Simple_Name;

   ----------
   -- Size --
   ----------

   function Size (Name : String) return File_Size is
   begin
      return File_Size (Provider.Size (Name));
   end Size;

   function Size (Directory_Entry : Directory_Entry_Type) return File_Size is
   begin
      if not Directory_Entry.Valid then
         raise Status_Error with "the directory entry is not valid";
      elsif Directory_Entry.Kind /= Ordinary_File then
         raise Use_Error
           with To_String (Directory_Entry.Full_Name)
             & " is not an ordinary file";
      end if;
      return Directory_Entry.Size;
   end Size;

   ------------------
   -- Start_Search --
   ------------------

   procedure Start_Search
     (Search    : in out Search_Type;
      Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := [others => True])
   is
      Full     : constant String := Provider.Full_Name (Directory);
      Receiver : Receiver_Type;
   begin
      End_Search (Search);

      if Provider.Kind (Full) /= Named.Directory then
         raise Name_Error with Full & " is not a directory";
      end if;

      Receiver.Filter := Filter;

      --  The pattern is a glob, as GNAT's is (ADR 0056, section 4).

      if Pattern /= "" then
         begin
            Receiver.Pattern :=
              System.Regexp.Compile
                (Pattern, Glob => True, Case_Sensitive => True);
            Receiver.Has_Pattern := True;
         exception
            when System.Regexp.Error_In_Regexp =>
               raise Name_Error with "'" & Pattern & "' is not a pattern";
         end;
      end if;

      --  The entries are read once, now (ADR 0056, section 4).

      begin
         Provider.List (Full, Receiver);
      exception
         when others =>
            Free_List (Receiver.First);
            raise;
      end;

      Search.State :=
        new Search_State'(Directory => To_Unbounded_String (Full),
                          First     => Receiver.First);
   end Start_Search;

   -------------
   -- To_Time --
   -------------

   function To_Time (Stamp : Named.Time_Stamp) return Ada.Calendar.Time is
      use type Ada.Calendar.Time;
      Second  : constant := 1_000_000_000;
      Seconds : constant Long_Long_Integer :=
        Long_Long_Integer (Stamp / Second);
      Part    : constant Integer := Integer (Stamp mod Second);
   begin
      return Ada.Calendar.Time_Of (1970, 1, 1)
        + Duration (Seconds) + Duration (Part) / Second;
   exception
      when Constraint_Error | Ada.Calendar.Time_Error =>
         raise Use_Error with "a time out of Ada.Calendar's range";
   end To_Time;

   ----------
   -- Want --
   ----------

   overriding function Want
     (Receiver : in out Receiver_Type;
      Name     : String;
      Kind     : Named.Entry_Kind)
      return Boolean
   is
   begin
      if not Receiver.Filter (To_Kind (Kind)) then
         return False;
      elsif Receiver.Has_Pattern
        and then not System.Regexp.Match (Name, Receiver.Pattern)
      then
         return False;
      elsif Receiver.Names_Only then
         Append (Receiver, Name, To_Kind (Kind), 0, 0);
         return False;
      else
         return True;
      end if;
   end Want;

end Ada.Directories;
