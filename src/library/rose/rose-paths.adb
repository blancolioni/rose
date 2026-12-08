with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Strings.Hash;
with Ada.Unchecked_Deallocation;

with Rose.Interfaces.Files.Directory_Names.Client;
with Rose.Interfaces.Objects;

with Rose.Paths.Directories;
with Rose.Paths.Text_Files;

package body Rose.Paths is

   use Ada.Strings.Unbounded;

   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Directory_Clients renames
     Rose.Interfaces.Files.Directory.Client;
   package Fixed_Clients renames
     Rose.Interfaces.Files.Fixed_Directory.Client;
   package Writable_Clients renames
     Rose.Interfaces.Files.Writable_Directory.Client;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   Current_Directory : aliased Handle;
   --  The current-directory role's directory, if the program has one.

   Names      : Rose.Interfaces.Files.Directory_Names.Client
     .Directory_Names_Client;
   Have_Names : Boolean := False;
   --  The Named_Directories role.

   package Name_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Handle_Access,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   Table : Name_Maps.Map;
   --  The table of names. Each directory is on the heap, so that a
   --  Location can point at it, and is freed when its name is removed.

   Granted_Name : constant String := ".";
   --  The table's name for the current directory (ADR 0056, section 1).

   State_Top   : aliased Handle;
   State_Lower : aliased Handle;
   --  The Package_State and Package_Library roles' directories, the two
   --  layers of //state, if the program has them (ADR 0060).

   State_Name : constant String := "state";
   Cache_Name : constant String := "cache";
   --  The names of the package state over the library, and of the cache
   --  in the package state (ADR 0060, sections 3 and 4).

   package Library_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps
       (Key_Type     => String,
        Element_Type => Handle_Access);

   Libraries : Library_Maps.Map;
   --  The directories of the library roles (ADR 0062), by the package's
   --  directory name, as language-raven. Each is on the heap, as the
   --  table's are, and is read-only. Ordered, so that //library lists
   --  them by name.

   Library_Name : constant String := "library";
   --  The name under which each library role is //library/<package>
   --  (ADR 0062, section 4).

   Default : Unbounded_String := To_Unbounded_String ("//" & Granted_Name);
   --  The default directory's full name (ADR 0056, section 2).

   procedure Free is
     new Ada.Unchecked_Deallocation (Handle, Handle_Access);

   procedure Install_Providers;
   --  Make this package the provider of Rose.File_Streams, for
   --  Ada.Text_IO, and of Rose.Named_Files, for Ada.Directories.

   procedure Enter
     (Where   : in out Location;
      Segment : String;
      Found   : out Boolean);
   --  Move Where into its directory's entry Segment, if that is a
   --  directory, with the same view. Found is False, and Where is
   --  unchanged, if it isn't. Under //state, both layers move.

   procedure Enter_Layers
     (Where   : in out Location;
      Segment : String;
      Found   : out Boolean);
   --  Enter for a path under //state: Segment is a directory if either
   --  layer has one called that, unless the package state has a file
   --  called that, which hides the library's (ADR 0060, section 3).

   procedure Settle (Where : in out Location);
   --  Make Current the layer of a path under //state that has the entry
   --  it ends with: the package state, if it has it, or else the library,
   --  if that has it, or else the package state, if it has the path's
   --  directory. Current is the library otherwise.

   procedure Look
     (Item         : not null Handle_Access;
      Segment      : String;
      Index        : out Natural;
      Is_Directory : out Boolean);
   --  The index of the entry Segment in Item, or 0, and whether it is a
   --  directory. A failed call is no entry.

   procedure Descend
     (Item  : in out Handle_Access;
      Own   : not null Handle_Access;
      Index : Positive;
      Done  : out Boolean);
   --  Move Item into its directory at Index, which is opened in Own with
   --  Item's view. Done is False, and Item is unchanged, if the
   --  directory can't be had.

   function Synced (Where : Location) return Boolean
   is (Where.Top /= null and then Length (Where.Pending) = 0);
   --  The package state has the directory of a path under //state.

   function Same (Left, Right : String) return Boolean;
   --  Left and Right are the same, in any case: role names are not case
   --  sensitive.

   function Object
     (Item : not null Handle_Access)
      return not null access Rose.Interfaces.Files.Directory
                .Directory_Object'Class;
   --  The client of Item's view.

   procedure Open
     (Item : in out Handle;
      Kind : View;
      Cap  : Rose.Capabilities.Capability);
   --  Open a client of the view Kind on Cap.

   procedure Close (Item : in out Handle);
   --  Close Item's client, which deletes its caps.

   procedure Forget (Item : in out Handle);
   --  Stop using Item's client without closing it, because its caps are
   --  someone else's.

   function Child_Cap
     (Item  : not null Handle_Access;
      Index : Positive)
      return Rose.Capabilities.Capability;
   --  The cap of the directory that is entry Index of Item, with Item's
   --  view, or null.

   procedure Check_Name (Name : String);
   --  Raise Name_Error unless Name can be in the table.

   function Package_Directory (Package_Name : String) return String;
   --  The name of a package's directory in the library: Package_Name in
   --  lower case, with "-" for "." (ADR 0040, section 2).

   procedure Find_Library
     (Full      : String;
      Root_Last : Natural;
      Item      : out Handle_Access;
      Last      : out Natural);
   --  For the full name Full, whose //name ends at Root_Last, the library
   --  role's directory that its next segment names, or null. Last is
   --  where that segment ends, or 0 if Full has none.

   --------------
   -- Add_Name --
   --------------

   procedure Add_Name
     (Name      : String;
      Directory : in out Rose.Interfaces.Files.Directory
                    .Directory_Object'Class)
   is
      Position : constant Name_Maps.Cursor := Table.Find (Name);
      Item     : Handle_Access;
      Kind     : View;
      Cap      : Rose.Capabilities.Capability;
   begin
      Check_Name (Name);

      --  The view is the one the object's type has (ADR 0045, section 5).

      if Directory in Rose.Interfaces.Files.Writable_Directory
        .Writable_Directory_Object'Class
      then
         Kind := Writable;
         Cap :=
           Rose.Interfaces.Files.Writable_Directory
             .Writable_Directory_Object'Class (Directory)
             .Writable_Directory_Cap;
      elsif Directory in Rose.Interfaces.Files.Fixed_Directory
        .Fixed_Directory_Object'Class
      then
         Kind := Fixed;
         Cap :=
           Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class
             (Directory).Fixed_Directory_Cap;
      else
         Kind := Read_Only;
         Cap := Directory.Directory_Cap;
      end if;

      if Cap = Rose.Capabilities.Null_Capability then
         raise Use_Error with "//" & Name & ": the directory has no cap";
      end if;

      if Name_Maps.Has_Element (Position) then
         Item := Name_Maps.Element (Position);
         Forget (Item.all);
      else
         Item := new Handle;
         Table.Insert (Name, Item);
      end if;

      Open (Item.all, Kind, Cap);
      Install_Providers;
   end Add_Name;

   ----------------
   -- Check_Name --
   ----------------

   procedure Check_Name (Name : String) is
   begin
      if Name = "" then
         raise Name_Error with "a directory's name is empty";
      elsif Name = Granted_Name or else Name = ".." then
         raise Name_Error
           with "'" & Name & "': the name is the run-time system's";
      end if;

      for Ch of Name loop
         if Ch = '/' or else Ch = ':' then
            raise Name_Error
              with "'" & Name & "': a name has no '/' or ':'";
         end if;
      end loop;
   end Check_Name;

   ---------------
   -- Child_Cap --
   ---------------

   function Child_Cap
     (Item  : not null Handle_Access;
      Index : Positive)
      return Rose.Capabilities.Capability
   is
   begin
      --  The child's client holds only the cap it was made from, which is
      --  returned; a new client is opened on it, so nothing leaks when
      --  this one goes.

      case Item.Kind is
         when Writable =>
            declare
               Child : Rose.Interfaces.Files.Writable_Directory
                 .Writable_Directory_Object'Class :=
                   Item.Writable_Client.Get_Writable_Directory (Index);
            begin
               return Child.Writable_Directory_Cap;
            end;
         when Fixed =>
            declare
               Child : Rose.Interfaces.Files.Fixed_Directory
                 .Fixed_Directory_Object'Class :=
                   Item.Fixed_Client.Get_Fixed_Directory (Index);
            begin
               return Child.Fixed_Directory_Cap;
            end;
         when Read_Only =>
            declare
               Child : Rose.Interfaces.Files.Directory
                 .Directory_Object'Class :=
                   Item.Read_Client.Get_Directory (Index);
            begin
               return Child.Directory_Cap;
            end;
      end case;
   end Child_Cap;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Handle) is
   begin
      if Item.Is_Open then
         Item.Is_Open := False;
         case Item.Kind is
            when Read_Only =>
               Directory_Clients.Close (Item.Read_Client);
            when Fixed =>
               Fixed_Clients.Close (Item.Fixed_Client);
            when Writable =>
               Writable_Clients.Close (Item.Writable_Client);
         end case;
      end if;
   end Close;

   ------------------
   -- Current_View --
   ------------------

   function Current_View return View is
   begin
      return Current_Directory.Kind;
   end Current_View;

   -----------------------
   -- Default_Directory --
   -----------------------

   function Default_Directory return String is
   begin
      return To_String (Default);
   end Default_Directory;

   -------------
   -- Descend --
   -------------

   procedure Descend
     (Item  : in out Handle_Access;
      Own   : not null Handle_Access;
      Index : Positive;
      Done  : out Boolean)
   is
      Kind : constant View := Item.Kind;
      Cap  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
   begin
      begin
         Cap := Child_Cap (Item, Index);
      exception
         when Invocation_Error =>
            Cap := Rose.Capabilities.Null_Capability;
      end;

      Done := Cap /= Rose.Capabilities.Null_Capability;

      if Done then
         if Item = Own then
            Close (Own.all);
         end if;
         Open (Own.all, Kind, Cap);
         Item := Own;
      end if;
   end Descend;

   ---------------
   -- Directory --
   ---------------

   function Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Directory
                .Directory_Object'Class
   is
   begin
      if Where.Library_Root then
         raise Use_Error
           with "//" & Library_Name & " has no directory of its own: it"
           & " can only be listed";
      end if;
      return Object (Where.Current);
   end Directory;

   --------------------
   -- Directory_View --
   --------------------

   function Directory_View (Where : Location) return View is
   begin
      if Where.Library_Root then
         return Read_Only;
      end if;
      return Where.Current.Kind;
   end Directory_View;

   -----------
   -- Enter --
   -----------

   procedure Enter
     (Where   : in out Location;
      Segment : String;
      Found   : out Boolean)
   is
      Index        : Natural;
      Is_Directory : Boolean;
   begin
      Found := False;

      if Where.Overlay then
         Enter_Layers (Where, Segment, Found);
         return;
      end if;

      Look (Where.Current, Segment, Index, Is_Directory);
      if Is_Directory then
         Descend (Where.Current, Where.Own'Unchecked_Access, Index, Found);
      end if;
   end Enter;

   ------------------
   -- Enter_Layers --
   ------------------

   procedure Enter_Layers
     (Where   : in out Location;
      Segment : String;
      Found   : out Boolean)
   is
      Top_Index, Lower_Index               : Natural := 0;
      Top_Is_Directory, Lower_Is_Directory : Boolean := False;

      procedure Drop_Lower;
      --  The library has no directory here: the path goes on in the
      --  package state alone.

      ----------------
      -- Drop_Lower --
      ----------------

      procedure Drop_Lower is
      begin
         if Where.Lower = Where.Lower_Own'Unchecked_Access then
            Close (Where.Lower_Own);
         end if;
         Where.Lower := null;
      end Drop_Lower;

   begin
      Found := False;

      if Synced (Where) then
         Look (Where.Top, Segment, Top_Index, Top_Is_Directory);
      end if;

      if Where.Lower /= null then
         Look (Where.Lower, Segment, Lower_Index, Lower_Is_Directory);
      end if;

      if Top_Is_Directory then
         Descend (Where.Top, Where.Own'Unchecked_Access, Top_Index, Found);
         if Found then
            if Lower_Is_Directory then
               declare
                  Done : Boolean;
               begin
                  Descend (Where.Lower, Where.Lower_Own'Unchecked_Access,
                           Lower_Index, Done);
                  if not Done then
                     Drop_Lower;
                  end if;
               end;
            else
               Drop_Lower;
            end if;
         end if;

      elsif Top_Index = 0 and then Lower_Is_Directory then

         --  Only the library has the directory. It is made in the
         --  package state when something is written below it.

         Descend (Where.Lower, Where.Lower_Own'Unchecked_Access,
                  Lower_Index, Found);
         if Found and then Where.Top /= null then
            Append (Where.Pending, Segment & "/");
         end if;
      end if;

      --  A file in the package state hides a library directory of the
      --  same name, so Found stays False.

   end Enter_Layers;

   ----------------
   -- Entry_Name --
   ----------------

   function Entry_Name (Where : Location) return String is
   begin
      return To_String (Where.Name);
   end Entry_Name;

   ----------
   -- Find --
   ----------

   procedure Find
     (Path  : String;
      Where : in out Location)
   is
      procedure Refuse (Why : String)
        with No_Return;

      ------------
      -- Refuse --
      ------------

      procedure Refuse (Why : String) is
      begin
         raise Name_Error with "'" & Path & "': " & Why;
      end Refuse;

      Start : Handle_Access;

   begin
      Release (Where);

      declare
         Full      : constant String := Full_Name (Path);
         Root_Last : Natural := Full'Last;
      begin
         for I in Full'First + 2 .. Full'Last loop
            if Full (I) = '/' then
               Root_Last := I - 1;
               exit;
            end if;
         end loop;

         --  //. is the current directory (ADR 0056, section 1); another
         --  //name is in the program's table, or the names role's.

         declare
            Name     : constant String := Full (Full'First + 2 .. Root_Last);
            Position : constant Name_Maps.Cursor := Table.Find (Name);
            Library  : Handle_Access;
            Package_Last : Natural := 0;
            --  A library role's directory, and the end of the segment
            --  after //library that names its package.
         begin
            if Name = Library_Name
              and then not Name_Maps.Has_Element (Position)
            then
               Find_Library (Full, Root_Last, Library, Package_Last);
            end if;

            if Name = Granted_Name then
               if not Current_Directory.Is_Open then
                  Refuse ("there is no current directory");
               end if;
               Start := Current_Directory'Access;
            elsif Name_Maps.Has_Element (Position) then
               Start := Name_Maps.Element (Position);
            elsif Library /= null then

               --  //library/<package> is a library role's directory (ADR
               --  0062, section 4), and the walk goes on below it. A path
               --  that ends there names the directory itself.

               Start := Library;
               Root_Last := Package_Last;
            elsif Name = Library_Name
              and then not Libraries.Is_Empty
              and then not Have_Names
            then

               --  Without the names role, //library holds only the library
               --  roles' packages. Alone, it can be listed, but it has no
               --  directory of its own.

               if Package_Last = 0 then
                  Where.Library_Root := True;
               else
                  Refuse ("there is no directory named //" & Library_Name
                          & "/" & Full (Root_Last + 2 .. Package_Last));
               end if;
            elsif Name = State_Name
              and then (State_Top.Is_Open or else State_Lower.Is_Open)
            then

               --  The package state over the library (ADR 0060, section
               --  3). Either layer can be missing.

               Where.Overlay := True;
               if State_Top.Is_Open then
                  Where.Top := State_Top'Access;
               end if;
               if State_Lower.Is_Open then
                  Where.Lower := State_Lower'Access;
               end if;
               Start := (if Where.Top /= null then Where.Top
                         else Where.Lower);
            elsif Name = Cache_Name and then State_Top.Is_Open then

               --  The cache in the package state, made the first time it
               --  is named (ADR 0060, section 4). Create_Directory gives
               --  the directory that is there already. The null
               --  directory refuses it: there is no cache.

               declare
                  Cap : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
               begin
                  declare
                     Cache : Rose.Interfaces.Files.Writable_Directory
                       .Writable_Directory_Object'Class :=
                         State_Top.Writable_Client.Create_Directory
                           (Cache_Name);
                  begin
                     Cap := Cache.Writable_Directory_Cap;
                  end;
                  if Cap /= Rose.Capabilities.Null_Capability then
                     Open (Where.Own, Writable, Cap);
                     Start := Where.Own'Unchecked_Access;
                  end if;
               exception
                  when Invocation_Error =>
                     null;
               end;

               if Start = null then
                  Refuse ("there is no cache");
               end if;
            elsif Have_Names then
               declare
                  Cap : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
               begin
                  declare
                     Named : Rose.Interfaces.Files.Directory
                       .Directory_Object'Class :=
                         Names.Get_Directory (Name);
                  begin
                     Cap := Named.Directory_Cap;
                  end;
                  if Cap /= Rose.Capabilities.Null_Capability then
                     Open (Where.Own, Read_Only, Cap);
                     Start := Where.Own'Unchecked_Access;
                  end if;
               exception
                  when Invocation_Error =>
                     null;
               end;
            end if;

            if Start = null and then not Where.Library_Root then
               Refuse ("there is no directory named //" & Name);
            end if;
         end;

         Where.Current := Start;

         --  Full has no ".", "..", or empty segment. Each segment but the
         --  last is a directory, with the view of the one before it.

         declare
            First : Positive := Root_Last + 2;
         begin
            while First <= Full'Last loop
               declare
                  Last  : Natural := First - 1;
                  Found : Boolean;
               begin
                  while Last < Full'Last and then Full (Last + 1) /= '/' loop
                     Last := Last + 1;
                  end loop;

                  if Last = Full'Last then
                     Where.Name :=
                       To_Unbounded_String (Full (First .. Last));
                     Where.Has_Name := True;
                  else
                     Enter (Where, Full (First .. Last), Found);
                     if not Found then
                        Refuse ("there is no directory "
                                & Full (First .. Last));
                     end if;
                  end if;

                  First := Last + 2;
               end;
            end loop;
         end;
      end;

      Settle (Where);

   exception
      when Name_Error =>
         Release (Where);
         raise;
   end Find;

   --------------------
   -- Find_Directory --
   --------------------

   procedure Find_Directory
     (Path  : String;
      Where : in out Location)
   is
      Found : Boolean := True;
   begin
      Find (Path, Where);
      if Where.Has_Name then
         Enter (Where, To_String (Where.Name), Found);
         Where.Name := Null_Unbounded_String;
         Where.Has_Name := False;
         Settle (Where);
      end if;

      if not Found then
         Release (Where);
         raise Name_Error with "'" & Path & "' is not a directory";
      end if;
   end Find_Directory;

   ------------------
   -- Find_Library --
   ------------------

   procedure Find_Library
     (Full      : String;
      Root_Last : Natural;
      Item      : out Handle_Access;
      Last      : out Natural)
   is
      First    : constant Positive := Root_Last + 2;
      Position : Library_Maps.Cursor;
   begin
      Item := null;
      Last := 0;

      if First > Full'Last then
         return;
      end if;

      --  Full has no empty segment, so the next one has a character.

      Last := First;
      while Last < Full'Last and then Full (Last + 1) /= '/' loop
         Last := Last + 1;
      end loop;

      Position := Libraries.Find (Full (First .. Last));
      if Library_Maps.Has_Element (Position) then
         Item := Library_Maps.Element (Position);
      end if;
   end Find_Library;

   ---------------------
   -- Fixed_Directory --
   ---------------------

   function Fixed_Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Fixed_Directory
                .Fixed_Directory_Object'Class
   is
   begin
      case Where.Current.Kind is
         when Writable =>
            return Where.Current.Writable_Client'Access;
         when Fixed =>
            return Where.Current.Fixed_Client'Access;
         when Read_Only =>
            raise Use_Error with "the directory is read-only";
      end case;
   end Fixed_Directory;

   ------------
   -- Forget --
   ------------

   procedure Forget (Item : in out Handle) is
   begin
      Item.Is_Open := False;
   end Forget;

   ---------------
   -- Full_Name --
   ---------------

   function Full_Name (Path : String) return String is

      Max_Depth : constant := 64;

      type Slice is
         record
            First : Positive;
            Last  : Natural;
         end record;

      procedure Refuse (Why : String)
        with No_Return;

      ------------
      -- Refuse --
      ------------

      procedure Refuse (Why : String) is
      begin
         raise Name_Error with "'" & Path & "': " & Why;
      end Refuse;

   begin
      if Path = "" then
         raise Name_Error with "a name is empty";
      end if;

      --  A ":" before the first "/" would be a scheme (ADR 0044, section
      --  5), and there are none yet.

      for Ch of Path loop
         exit when Ch = '/';
         if Ch = ':' then
            Refuse ("a scheme is not a name");
         end if;
      end loop;

      if Path (Path'First) = '/'
        and then (Path'Length < 2 or else Path (Path'First + 1) /= '/')
      then
         Refuse ("a path from the root is refused (use a relative path,"
                 & " or //name)");
      end if;

      declare

         --  A relative path follows the default directory's full name
         --  (ADR 0056, section 2).

         Text : constant String :=
           (if Path (Path'First) = '/' then Path
            else To_String (Default) & "/" & Path);

         Segments  : array (1 .. Max_Depth) of Slice;
         Count     : Natural := 0;
         Root_Last : Natural := Text'Last;
         First     : Positive;
      begin
         for I in Text'First + 2 .. Text'Last loop
            if Text (I) = '/' then
               Root_Last := I - 1;
               exit;
            end if;
         end loop;

         if Root_Last < Text'First + 2 then
            Refuse ("there is no name after //");
         end if;

         --  The segments, separated by "/". A "/" at the end is allowed,
         --  but an empty segment between two is not (ADR 0044, section
         --  5).

         First := Root_Last + 2;
         while First <= Text'Last loop
            declare
               Last : Natural := First - 1;
            begin
               while Last < Text'Last and then Text (Last + 1) /= '/' loop
                  Last := Last + 1;
               end loop;

               declare
                  Segment : String renames Text (First .. Last);
               begin
                  if Segment = "" then
                     Refuse ("a name is missing");
                  elsif Segment = "." then
                     null;
                  elsif Segment = ".." then
                     if Count = 0 then
                        Refuse ("'..' would climb above "
                                & Text (Text'First .. Root_Last));
                     end if;
                     Count := Count - 1;
                  elsif Count = Max_Depth then
                     Refuse ("too deep");
                  else
                     Count := Count + 1;
                     Segments (Count) := (First, Last);
                  end if;
               end;

               First := Last + 2;
            end;
         end loop;

         declare
            Result : Unbounded_String :=
              To_Unbounded_String (Text (Text'First .. Root_Last));
         begin
            for I in 1 .. Count loop
               Append (Result, "/");
               Append (Result,
                       Text (Segments (I).First .. Segments (I).Last));
            end loop;
            return To_String (Result);
         end;
      end;
   end Full_Name;

   ---------------------------
   -- Has_Current_Directory --
   ---------------------------

   function Has_Current_Directory return Boolean is
   begin
      return Current_Directory.Is_Open;
   end Has_Current_Directory;

   --------------------
   -- Has_Entry_Name --
   --------------------

   function Has_Entry_Name (Where : Location) return Boolean is
   begin
      return Where.Has_Name;
   end Has_Entry_Name;

   -----------------------
   -- Install_Providers --
   -----------------------

   procedure Install_Providers is
   begin
      Rose.Paths.Text_Files.Install;
      Rose.Paths.Directories.Install;
   end Install_Providers;

   -----------------------
   -- Iterate_Libraries --
   -----------------------

   procedure Iterate_Libraries
     (Process : not null access procedure
        (Name      : String;
         Directory : not null access Rose.Interfaces.Files.Directory
                       .Directory_Object'Class))
   is
   begin
      for Position in Libraries.Iterate loop
         Process (Library_Maps.Key (Position),
                  Object (Library_Maps.Element (Position)));
      end loop;
   end Iterate_Libraries;

   ----------
   -- Look --
   ----------

   procedure Look
     (Item         : not null Handle_Access;
      Segment      : String;
      Index        : out Natural;
      Is_Directory : out Boolean)
   is
   begin
      Index := 0;
      Is_Directory := False;
      Index := Object (Item).Find_Entry (Segment);
      if Index /= 0 then
         Is_Directory :=
           Object (Item).Entry_File_Kind (Index)
             = Rose.Interfaces.Files.Directory.Directory;
      end if;
   exception
      when Invocation_Error =>
         Index := 0;
         Is_Directory := False;
   end Look;

   ------------------
   -- Merged_Lower --
   ------------------

   function Merged_Lower
     (Where : in out Location)
      return access Rose.Interfaces.Files.Directory.Directory_Object'Class
   is
   begin
      if Where.Overlay
        and then Where.Lower /= null
        and then Where.Current /= Where.Lower
      then
         return Object (Where.Lower);
      else
         return null;
      end if;
   end Merged_Lower;

   ------------
   -- Object --
   ------------

   function Object
     (Item : not null Handle_Access)
      return not null access Rose.Interfaces.Files.Directory
                .Directory_Object'Class
   is
   begin
      case Item.Kind is
         when Read_Only =>
            return Item.Read_Client'Access;
         when Fixed =>
            return Item.Fixed_Client'Access;
         when Writable =>
            return Item.Writable_Client'Access;
      end case;
   end Object;

   ----------
   -- Open --
   ----------

   procedure Open
     (Item : in out Handle;
      Kind : View;
      Cap  : Rose.Capabilities.Capability)
   is
   begin
      Item.Kind := Kind;
      case Kind is
         when Read_Only =>
            Directory_Clients.Open (Item.Read_Client, Cap);
         when Fixed =>
            Fixed_Clients.Open (Item.Fixed_Client, Cap);
         when Writable =>
            Writable_Clients.Open (Item.Writable_Client, Cap);
      end case;
      Item.Is_Open := True;
   end Open;

   -----------------------
   -- Package_Directory --
   -----------------------

   function Package_Directory (Package_Name : String) return String is
      Result : String (1 .. Package_Name'Length);
   begin
      for I in Package_Name'Range loop
         declare
            Ch : constant Character := Package_Name (I);
         begin
            Result (I - Package_Name'First + 1) :=
              (if Ch = '.' then '-'
               elsif Ch in 'A' .. 'Z'
               then Character'Val (Character'Pos (Ch) + 32)
               else Ch);
         end;
      end loop;
      return Result;
   end Package_Directory;

   -------------------
   -- Prepare_Write --
   -------------------

   procedure Prepare_Write (Where : in out Location) is

      procedure Make (Segment : String);
      --  Make the directory Segment in Top, and move Top into it.

      ----------
      -- Make --
      ----------

      procedure Make (Segment : String) is
         Cap : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      begin
         if Where.Top.Kind = Writable then
            begin
               declare
                  Made : Rose.Interfaces.Files.Writable_Directory
                    .Writable_Directory_Object'Class :=
                      Where.Top.Writable_Client.Create_Directory (Segment);
               begin
                  Cap := Made.Writable_Directory_Cap;
               end;
            exception
               when Invocation_Error =>
                  Cap := Rose.Capabilities.Null_Capability;
            end;
         end if;

         if Cap = Rose.Capabilities.Null_Capability then
            raise Use_Error
              with "//" & State_Name & ": '" & Segment
              & "' can't be made in the package state";
         end if;

         if Where.Top = Where.Own'Unchecked_Access then
            Close (Where.Own);
         end if;
         Open (Where.Own, Writable, Cap);
         Where.Top := Where.Own'Unchecked_Access;
      end Make;

   begin
      if not Where.Overlay
        or else Where.Top = null
        or else Where.Current = Where.Top
      then
         return;
      end if;

      --  A library directory or special file can't be replaced by a file:
      --  the caller refuses it in the library's read-only view.

      if Where.Lower /= null then
         declare
            Index : Natural := 0;
         begin
            begin
               Index :=
                 Object (Where.Lower).Find_Entry (To_String (Where.Name));
               if Index /= 0
                 and then Object (Where.Lower).Entry_File_Kind (Index)
                   /= Rose.Interfaces.Files.Directory.Ordinary_File
               then
                  return;
               end if;
            exception
               when Invocation_Error =>
                  null;
            end;
         end;
      end if;

      --  Make each directory that only the library has, top down.

      declare
         Path  : constant String := To_String (Where.Pending);
         First : Positive := Path'First;
      begin
         for I in Path'Range loop
            if Path (I) = '/' then
               Make (Path (First .. I - 1));
               First := I + 1;
            end if;
         end loop;
      end;

      Where.Pending := Null_Unbounded_String;
      Where.Current := Where.Top;
   end Prepare_Write;

   -------------
   -- Release --
   -------------

   procedure Release (Where : in out Location) is
   begin
      Close (Where.Own);
      Close (Where.Lower_Own);
      Where.Current := null;
      Where.Name := Ada.Strings.Unbounded.Null_Unbounded_String;
      Where.Has_Name := False;
      Where.Overlay := False;
      Where.Top := null;
      Where.Lower := null;
      Where.Pending := Ada.Strings.Unbounded.Null_Unbounded_String;
      Where.Library_Root := False;
   end Release;

   -----------------
   -- Remove_Name --
   -----------------

   procedure Remove_Name (Name : String) is
      Position : Name_Maps.Cursor := Table.Find (Name);
      Item     : Handle_Access;
   begin
      if Name_Maps.Has_Element (Position) then
         Item := Name_Maps.Element (Position);
         Forget (Item.all);
         Free (Item);
         Table.Delete (Position);
      end if;
   end Remove_Name;

   ----------
   -- Same --
   ----------

   function Same (Left, Right : String) return Boolean is
      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);
   begin
      if Left'Length /= Right'Length then
         return False;
      end if;
      for I in Left'Range loop
         if Lower (Left (I))
           /= Lower (Right (Right'First + (I - Left'First)))
         then
            return False;
         end if;
      end loop;
      return True;
   end Same;

   ---------------------------
   -- Set_Default_Directory --
   ---------------------------

   procedure Set_Default_Directory (Path : String) is
      Full  : constant String := Full_Name (Path);
      Where : Location;
   begin
      Find_Directory (Path, Where);
      Release (Where);
      Default := To_Unbounded_String (Full);
   end Set_Default_Directory;

   ------------
   -- Settle --
   ------------

   procedure Settle (Where : in out Location) is
   begin
      if not Where.Overlay then
         return;
      end if;

      if Where.Has_Name then
         declare
            Name         : constant String := To_String (Where.Name);
            Index        : Natural := 0;
            Is_Directory : Boolean;
         begin
            if Synced (Where) then
               Look (Where.Top, Name, Index, Is_Directory);
               if Index /= 0 then
                  Where.Current := Where.Top;
                  return;
               end if;
            end if;

            if Where.Lower /= null then
               Look (Where.Lower, Name, Index, Is_Directory);
               if Index /= 0 then
                  Where.Current := Where.Lower;
                  return;
               end if;
            end if;
         end;
      end if;

      Where.Current := (if Synced (Where) then Where.Top else Where.Lower);
   end Settle;

   -----------------
   -- Use_Library --
   -----------------

   procedure Use_Library
     (Package_Name : String;
      Cap          : Rose.Capabilities.Capability)
   is
      Key      : constant String := Package_Directory (Package_Name);
      Position : constant Library_Maps.Cursor := Libraries.Find (Key);
      Item     : Handle_Access;
   begin
      if Cap = Rose.Capabilities.Null_Capability or else Key = "" then
         return;
      end if;

      --  The cap is the command's, as a role's is: it is never closed
      --  here. The library is read-only (ADR 0050, section 3).

      if Library_Maps.Has_Element (Position) then
         Item := Library_Maps.Element (Position);
         Forget (Item.all);
      else
         Item := new Handle;
         Libraries.Insert (Key, Item);
      end if;

      Open (Item.all, Read_Only, Cap);
      Install_Providers;
   end Use_Library;

   --------------
   -- Use_Role --
   --------------

   procedure Use_Role
     (Name : String;
      Cap  : Rose.Capabilities.Capability)
   is
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  The caps are the command's: its main has a client of each, and
      --  they are never closed here.

      if Same (Name, "Files.Current_Directory") then
         Forget (Current_Directory);
         Open (Current_Directory, Read_Only, Cap);
      elsif Same (Name, "Files.Current_Fixed_Directory") then
         Forget (Current_Directory);
         Open (Current_Directory, Fixed, Cap);
      elsif Same (Name, "Files.Current_Writable_Directory") then
         Forget (Current_Directory);
         Open (Current_Directory, Writable, Cap);
      elsif Same (Name, "Files.Named_Directories") then
         Rose.Interfaces.Files.Directory_Names.Client.Open (Names, Cap);
         Have_Names := True;
      elsif Same (Name, "Files.Package_State") then
         Forget (State_Top);
         Open (State_Top, Writable, Cap);
      elsif Same (Name, "Files.Package_Library") then
         Forget (State_Lower);
         Open (State_Lower, Read_Only, Cap);
      else
         return;
      end if;

      Install_Providers;
   end Use_Role;

   ------------------------
   -- Writable_Directory --
   ------------------------

   function Writable_Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Writable_Directory
                .Writable_Directory_Object'Class
   is
   begin
      return Where.Current.Writable_Client'Access;
   end Writable_Directory;

end Rose.Paths;
