with Ada.Exceptions;
with Ada.Strings.Unbounded;

with Rose.System_Calls;

with Rose.Interfaces.Common.Releasable_Removable;
with Rose.Interfaces.Common.Releasable_Removable.Client;
with Rose.Interfaces.Common.Releasable_Removable.Server;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Writable_Directory;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Objects;

with Petal.Command_Lines;
with Petal.Serving;
with Petal.Session;

package body Petal.Removals is

   use Ada.Strings.Unbounded;

   package Removable_Server renames
     Rose.Interfaces.Common.Releasable_Removable.Server;
   package Removables renames Rose.Interfaces.Common.Releasable_Removable;
   package Removable_Clients renames
     Rose.Interfaces.Common.Releasable_Removable.Client;
   package Directory_Clients renames
     Rose.Interfaces.Files.Writable_Directory.Client;
   package Writable_Directory renames
     Rose.Interfaces.Files.Writable_Directory;

   procedure Open_Removal_Client
     (Client : out Directory_Clients.Writable_Directory_Client;
      Grant  : Rose.Capabilities.Capability);
   --  A client of the directory whose grant is Grant with only the
   --  operations that a removal uses, bound from Grant (ADR 0075), so
   --  that closing it deletes them and nothing else. Grant is petal's
   --  own grant, or one that Petal.Session deletes in Release_Files:
   --  a client opened on it would delete it when it closed.

   --  A removal is a Releasable_Removable, as a URL's is, so that petal
   --  can stop serving it (Detach); the command is given only its
   --  Removable interface, and can't release it.

   type Removal_Object is
     limited new Removable_Server.Releasable_Removable_Interface with
      record
         Directory : Directory_Clients.Writable_Directory_Client;
         Name      : Unbounded_String;
      end record;

   overriding function Removable_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of
         (Petal.Serving.Context, Item, Removables.Removable_Interface));

   overriding function Resource_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of
         (Petal.Serving.Context, Item, Removables.Resource_Interface));

   overriding function Releasable_Removable_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of (Petal.Serving.Context, Item));

   overriding procedure Remove (Item : in out Removal_Object);
   --  Delete the entry with the directory's Delete_File. It fails with the
   --  directory's reason if the directory refuses.

   overriding procedure Release (Item : in out Removal_Object) is null;
   --  No one but petal has the Resource interface's cap, and petal never
   --  calls its own endpoints (Petal.Serving): Discard_All ends it.

   Removals : array (1 .. Max_Removals) of aliased Removal_Object;
   Count    : Natural := 0;

   URL_Removals : array (1 .. Max_Removals)
     of Removable_Clients.Releasable_Removable_Client;
   URL_Count    : Natural := 0;
   --  The removals that schemes have made for URLs, each served by an
   --  http_writer of its own (ADR 0057, section 8). Their caps are
   --  petal's, from the schemes' replies: Discard_All releases each,
   --  which ends its http_writer, and then closes its client.

   procedure Find_Path
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean);
   --  Find for a path: a removal that petal serves.

   procedure Find_URL
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean);
   --  Find for a word with a scheme: the removal that the scheme makes.

   Last_Error : Unbounded_String;

   function Reason_Of
     (Failure : Ada.Exceptions.Exception_Occurrence)
      return String;
   --  The reason that the server gave for the failed call Failure, or ""
   --  if it gave none: the part of the client's message after the call's
   --  name (#2184).

   -----------------
   -- Discard_All --
   -----------------

   procedure Discard_All is
   begin
      for Index in 1 .. Count loop
         Removable_Server.Detach
           (Petal.Serving.Context, Removals (Index)'Access);
         Directory_Clients.Close (Removals (Index).Directory);
         Removals (Index).Name := Null_Unbounded_String;
      end loop;
      Count := 0;

      for Index in 1 .. URL_Count loop
         begin
            URL_Removals (Index).Release;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>

               --  Its http_writer has gone: there is nothing to end.

               null;
         end;
         Removable_Clients.Close (URL_Removals (Index));
      end loop;
      URL_Count := 0;
   end Discard_All;

   -----------
   -- Error --
   -----------

   function Error return String is (To_String (Last_Error));

   ----------
   -- Find --
   ----------

   procedure Find
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean)
   is
   begin
      if Petal.Session.Has_Scheme (Path) then
         Find_URL (Path, Removable, Found);
      else
         Find_Path (Path, Removable, Found);
      end if;
   end Find;

   ---------------
   -- Find_Path --
   ---------------

   procedure Find_Path
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean)
   is
      use type Rose.Interfaces.Files.Directory.File_Kind;

      Name  : constant String := Petal.Command_Lines.Last_Segment (Path);
      Grant : Rose.Capabilities.Capability;

      procedure Refuse (Reason : String);
      --  Path can't be removed, for Reason.

      ------------
      -- Refuse --
      ------------

      procedure Refuse (Reason : String) is
      begin
         Last_Error :=
           To_Unbounded_String ("cannot remove '" & Path & "'" & Reason);
      end Refuse;

   begin
      Removable := Rose.Capabilities.Null_Capability;
      Found := False;

      --  Path names a file only if its last segment is the whole of its
      --  end: not if it ends in "/", is "." or "..", names a table entry,
      --  or names a view (Last_Segment).

      if Name = ""
        or else Path'Length < Name'Length
        or else Path (Path'Last - Name'Length + 1 .. Path'Last) /= Name
      then
         Refuse (": it is not a file");
         return;
      elsif Count = Max_Removals then
         Refuse (": too many files to remove at once");
         return;
      end if;

      --  The directory is granted as an in Writable_Directory argument's
      --  is, so a read-only or fixed one is refused here. A name with no
      --  path before it is in the current directory.

      declare
         Parent : constant String :=
           (if Path'Length = Name'Length then "."
            else Path (Path'First .. Path'Last - Name'Length - 1));
         Granted : Boolean;
      begin
         Petal.Session.Find_Grant
           (Parent, Petal.Session.Writable_View, Grant, Granted);
         if not Granted then
            Last_Error := To_Unbounded_String (Petal.Session.Path_Error);
            return;
         end if;
      end;

      declare
         Item  : Removal_Object renames Removals (Count + 1);
         Index : Natural;
      begin
         Open_Removal_Client (Item.Directory, Grant);
         Index := Item.Directory.Find_Entry (Name);
         if Index = 0 then
            Refuse (": there is no such entry"
                    & Petal.Session.Case_Hint (Path));
         elsif Item.Directory.Entry_File_Kind (Index)
           /= Rose.Interfaces.Files.Directory.Ordinary_File
         then
            Refuse (": it is not a file");
         else
            Item.Name := To_Unbounded_String (Name);
            Removable_Server.Attach (Petal.Serving.Context, Item'Access);
            Count := Count + 1;
            Removable := Item.Removable_Cap;
            Found := True;
         end if;

         if not Found then
            Directory_Clients.Close (Item.Directory);
         end if;
      exception
         when E : Rose.Interfaces.Objects.Invocation_Error =>
            Directory_Clients.Close (Item.Directory);
            Last_Error :=
              To_Unbounded_String
                (Petal.Session.With_Reason
                   ("cannot remove '" & Path & "'", E));
      end;
   end Find_Path;

   --------------
   -- Find_URL --
   --------------

   procedure Find_URL
     (Path      : String;
      Removable : out Rose.Capabilities.Capability;
      Found     : out Boolean)
   is
      Cap      : Rose.Capabilities.Capability;
      Resolved : Boolean;
   begin
      Removable := Rose.Capabilities.Null_Capability;
      Found := False;

      if URL_Count = Max_Removals then
         Last_Error :=
           To_Unbounded_String
             ("cannot remove '" & Path & "': too many URLs to remove at"
              & " once");
         return;
      end if;

      --  The scheme resolves the host, so a host that doesn't resolve
      --  fails here, before the command runs. Nothing is asked of the
      --  far end until the command's Remove, so a URL that names nothing
      --  fails then, with the server's status.

      Petal.Session.Get_Removable (Path, Cap, Resolved);
      if not Resolved then
         Last_Error := To_Unbounded_String (Petal.Session.Path_Error);
         return;
      end if;

      Removable_Clients.Open (URL_Removals (URL_Count + 1), Cap);
      URL_Count := URL_Count + 1;
      Removable := URL_Removals (URL_Count).Removable_Cap;
      Found := True;
   exception
      when E : Rose.Interfaces.Objects.Invocation_Error =>
         Last_Error :=
           To_Unbounded_String
             (Petal.Session.With_Reason ("cannot remove '" & Path & "'", E));
   end Find_URL;

   ----------
   -- Held --
   ----------

   function Held return Boolean is (Count > 0 or else URL_Count > 0);

   -------------------------
   -- Open_Removal_Client --
   -------------------------

   procedure Open_Removal_Client
     (Client : out Directory_Clients.Writable_Directory_Client;
      Grant  : Rose.Capabilities.Capability)
   is
      No_Cap : constant Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Caps   : Rose.Capabilities.Capability_Array (1 .. 3);
   begin
      Rose.System_Calls.Bind_Caps
        (Grant,
         (Writable_Directory.Find_Entry_Endpoint,
          Writable_Directory.Entry_File_Kind_Endpoint,
          Writable_Directory.Delete_File_Endpoint),
         Caps);
      Directory_Clients.Open_Cap_Set
        (Client,
         Entry_Count            => No_Cap,
         Entry_Name             => No_Cap,
         Entry_Kind_Of          => No_Cap,
         Find_Entry             => Caps (1),
         Get_Branch             => No_Cap,
         Get_Leaf               => No_Cap,
         Created                => No_Cap,
         Modified               => No_Cap,
         Entry_File_Kind        => Caps (2),
         Entry_Size             => No_Cap,
         Entry_Created          => No_Cap,
         Entry_Modified         => No_Cap,
         Get_Ordinary_File      => No_Cap,
         Get_Directory          => No_Cap,
         Get_Special_Reader     => No_Cap,
         Get_Writable_File      => No_Cap,
         Get_Fixed_Directory    => No_Cap,
         Get_Special_File       => No_Cap,
         Get_Writable_Directory => No_Cap,
         Create_File            => No_Cap,
         Create_Directory       => No_Cap,
         Rename                 => No_Cap,
         Delete_File            => Caps (3),
         Delete_Directory       => No_Cap,
         Add_Special_File       => No_Cap);
   end Open_Removal_Client;

   ---------------
   -- Reason_Of --
   ---------------

   function Reason_Of
     (Failure : Ada.Exceptions.Exception_Occurrence)
      return String
   is
      Text : constant String := Ada.Exceptions.Exception_Message (Failure);
   begin
      for I in Text'First .. Text'Last - 1 loop
         if Text (I .. I + 1) = ": " then
            return Text (I + 2 .. Text'Last);
         end if;
      end loop;
      return "";
   end Reason_Of;

   ------------
   -- Remove --
   ------------

   overriding procedure Remove (Item : in out Removal_Object) is
   begin
      Item.Directory.Delete_File (To_String (Item.Name));
   exception
      when E : Rose.Interfaces.Objects.Invocation_Error =>
         declare
            Reason : constant String := Reason_Of (E);
         begin
            raise Constraint_Error
              with (if Reason = "" then "the directory refused" else Reason);
         end;
   end Remove;

end Petal.Removals;
