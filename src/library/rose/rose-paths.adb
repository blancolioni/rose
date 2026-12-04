with Rose.Interfaces.Files.Directory_Names.Client;
with Rose.Interfaces.Objects;

with Rose.Paths.Text_Files;

package body Rose.Paths is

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

   type Name_Entry is
      record
         Name      : String (1 .. Max_Name_Length);
         Name_Last : Natural := 0;
         Directory : aliased Handle;
      end record;

   Table : array (1 .. Max_Names) of Name_Entry;
   --  The table of names. An entry is free if its directory isn't open.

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

   function Find_Name (Name : String) return Natural;
   --  The index of Name in the table, or 0.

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
      Index : Natural := Find_Name (Name);
      Kind  : View;
      Cap   : Rose.Capabilities.Capability;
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

      if Index = 0 then
         for I in Table'Range loop
            if not Table (I).Directory.Is_Open then
               Index := I;
               exit;
            end if;
         end loop;
         if Index = 0 then
            raise Use_Error with "//" & Name & ": the table of names is full";
         end if;
      else
         Forget (Table (Index).Directory);
      end if;

      Table (Index).Name (1 .. Name'Length) := Name;
      Table (Index).Name_Last := Name'Length;
      Open (Table (Index).Directory, Kind, Cap);
      Rose.Paths.Text_Files.Install;
   end Add_Name;

   ----------------
   -- Check_Name --
   ----------------

   procedure Check_Name (Name : String) is
   begin
      if Name = "" then
         raise Name_Error with "a directory's name is empty";
      elsif Name'Length > Max_Name_Length then
         raise Name_Error with "'" & Name & "': the name is too long";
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

   ----------------
   -- Entry_Name --
   ----------------

   function Entry_Name (Where : Location) return String is
   begin
      return Where.Name (1 .. Where.Name_Last);
   end Entry_Name;

   ----------
   -- Find --
   ----------

   procedure Find
     (Path  : String;
      Where : in out Location)
   is
      Max_Depth : constant := 64;

      type Slice is
         record
            First : Positive;
            Last  : Natural;
         end record;

      Segments : array (1 .. Max_Depth) of Slice;
      Count    : Natural := 0;
      First    : Positive := Path'First;
      Start    : Handle_Access;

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
      Release (Where);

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

      if Path'Length >= 2
        and then Path (Path'First .. Path'First + 1) = "//"
      then

         --  //name: the program's table, then the names role.

         declare
            Slash : Natural := Path'Last + 1;
         begin
            for I in Path'First + 2 .. Path'Last loop
               if Path (I) = '/' then
                  Slash := I;
                  exit;
               end if;
            end loop;

            declare
               Name  : constant String := Path (Path'First + 2 .. Slash - 1);
               Index : constant Natural :=
                 (if Name = "" then 0 else Find_Name (Name));
            begin
               if Name = "" then
                  Refuse ("there is no name after //");
               elsif Index /= 0 then
                  Start := Table (Index).Directory'Access;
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

            First := Slash + 1;
         end;

      elsif Path (Path'First) = '/' then
         Refuse ("a path from the root is refused (use a relative path,"
                 & " or //name)");

      elsif not Current_Directory.Is_Open then
         Refuse ("there is no current directory");

      else
         Start := Current_Directory'Access;
      end if;

      --  The segments, separated by "/". A "/" at the end is allowed, but
      --  an empty segment between two is not (ADR 0044, section 5).

      while First <= Path'Last loop
         declare
            Last : Natural := First - 1;
         begin
            while Last < Path'Last and then Path (Last + 1) /= '/' loop
               Last := Last + 1;
            end loop;

            declare
               Segment : String renames Path (First .. Last);
            begin
               if Segment = "" then
                  Refuse ("a name is missing");
               elsif Segment = "." then
                  null;
               elsif Segment = ".." then
                  if Count = 0 then
                     Refuse ("'..' would leave the directory that the path"
                             & " starts from");
                  end if;
                  Count := Count - 1;
               elsif Segment'Length > Where.Name'Length then
                  Refuse ("the name " & Segment & " is too long");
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

      Where.Current := Start;

      --  Each segment but the last is a directory, with the view of the
      --  one before it.

      for I in 1 .. Count - 1 loop
         declare
            Segment : constant String :=
              Path (Segments (I).First .. Segments (I).Last);
            Index   : Natural;
            Cap     : Rose.Capabilities.Capability :=
              Rose.Capabilities.Null_Capability;
            Kind    : constant View := Where.Current.Kind;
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

            if Cap = Rose.Capabilities.Null_Capability then
               Refuse ("there is no directory " & Segment);
            end if;

            if Where.Current = Where.Own'Unchecked_Access then
               Close (Where.Own);
            end if;
            Open (Where.Own, Kind, Cap);
            Where.Current := Where.Own'Unchecked_Access;
         end;
      end loop;

      if Count > 0 then
         declare
            Last : Slice renames Segments (Count);
         begin
            Where.Name_Last := Last.Last - Last.First + 1;
            Where.Name (1 .. Where.Name_Last) :=
              Path (Last.First .. Last.Last);
            Where.Has_Name := True;
         end;
      end if;

   exception
      when Name_Error =>
         Release (Where);
         raise;
   end Find;

   ---------------
   -- Find_Name --
   ---------------

   function Find_Name (Name : String) return Natural is
   begin
      for I in Table'Range loop
         if Table (I).Directory.Is_Open
           and then Table (I).Name (1 .. Table (I).Name_Last) = Name
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Name;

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
      Where.Name_Last := 0;
      Where.Has_Name := False;
   end Release;

   -----------------
   -- Remove_Name --
   -----------------

   procedure Remove_Name (Name : String) is
      Index : constant Natural := Find_Name (Name);
   begin
      if Index /= 0 then
         Forget (Table (Index).Directory);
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

      Rose.Paths.Text_Files.Install;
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
