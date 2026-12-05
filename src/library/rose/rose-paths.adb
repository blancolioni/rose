with Ada.Containers.Indefinite_Hashed_Maps;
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
   --  unchanged, if it isn't.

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


   ---------------
   -- Directory --
   ---------------

   function Directory
     (Where : in out Location)
      return not null access Rose.Interfaces.Files.Directory
                .Directory_Object'Class
   is
   begin
      return Object (Where.Current);
   end Directory;

   --------------------
   -- Directory_View --
   --------------------

   function Directory_View (Where : Location) return View is
   begin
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
      Index : Natural;
      Cap   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Kind  : constant View := Where.Current.Kind;
   begin
      begin
         Index := Object (Where.Current).Find_Entry (Segment);
         if Index /= 0
           and then Object (Where.Current).Entry_File_Kind (Index)
             = Rose.Interfaces.Files.Directory.Directory
         then
            Cap := Child_Cap (Where.Current, Index);
         end if;
      exception
         when Invocation_Error =>
            Cap := Rose.Capabilities.Null_Capability;
      end;

      Found := Cap /= Rose.Capabilities.Null_Capability;

      if Found then
         if Where.Current = Where.Own'Unchecked_Access then
            Close (Where.Own);
         end if;
         Open (Where.Own, Kind, Cap);
         Where.Current := Where.Own'Unchecked_Access;
      end if;
   end Enter;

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
         begin
            if Name = Granted_Name then
               if not Current_Directory.Is_Open then
                  Refuse ("there is no current directory");
               end if;
               Start := Current_Directory'Access;
            elsif Name_Maps.Has_Element (Position) then
               Start := Name_Maps.Element (Position);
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

            if Start = null then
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
      end if;

      if not Found then
         Release (Where);
         raise Name_Error with "'" & Path & "' is not a directory";
      end if;
   end Find_Directory;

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

   -------------
   -- Release --
   -------------

   procedure Release (Where : in out Location) is
   begin
      Close (Where.Own);
      Where.Current := null;
      Where.Name := Ada.Strings.Unbounded.Null_Unbounded_String;
      Where.Has_Name := False;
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
