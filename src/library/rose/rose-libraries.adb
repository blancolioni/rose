with Rose.Objects;
with Rose.Packages.Names;
with Rose.System_Calls;

with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.Fixed_Directory.Client;
with Rose.Interfaces.Objects;

package body Rose.Libraries is

   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Directory_Clients renames
     Rose.Interfaces.Files.Directory.Client;
   package Fixed_Clients renames
     Rose.Interfaces.Files.Fixed_Directory.Client;

   Null_Cap : Rose.Capabilities.Capability
     renames Rose.Capabilities.Null_Capability;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   Library_Name : constant String := "library";
   --  The library's entry in system (ADR 0050, section 4).

   Null_Directory_Name : constant String := "null-directory";
   --  The null directory's entry in system (ADR 0041).

   function Package_In_Library
     (Library      : Rose.Capabilities.Capability;
      Package_Name : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of Package_Name's directory
   --  in Library, a Directory, reached one name of its path at a time,
   --  or the null cap if Library has none.

   function Child_In
     (Parent : Rose.Capabilities.Capability;
      Name   : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of the directory Name in
   --  Parent, a Directory, or the null cap if Parent has none. Parent
   --  stays the caller's.

   function System_Entry
     (System : in out Fixed_Clients.Fixed_Directory_Client;
      Name   : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of the directory Name in
   --  System, or the null cap if System has no directory called Name.

   procedure Open_Lookup
     (Client : out Fixed_Clients.Fixed_Directory_Client;
      System : Rose.Capabilities.Capability);
   --  Open Client with only the operations System_Entry calls.  The
   --  client doesn't hold System, so closing it leaves System with the
   --  caller: a client from the generated Open holds System, and its
   --  Close deletes it (#1588).

   function Operation_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;
   --  The cap for the operation Id of the object Interface_Cap names,
   --  bound by its endpoint id; Invocation_Error if it has none.

   --------------
   -- Child_In --
   --------------

   function Child_In
     (Parent : Rose.Capabilities.Capability;
      Name   : String)
      return Rose.Capabilities.Capability
   is
      package Directories renames Rose.Interfaces.Files.Directory;
      Client : Directory_Clients.Directory_Client;
      Index  : Natural;
      Result : Rose.Capabilities.Capability := Null_Cap;
   begin
      if Parent = Null_Cap or else Name = "" then
         return Null_Cap;
      end if;

      --  Only the operations used, so that closing the client leaves
      --  Parent with the caller, as for Open_Lookup.

      begin
         Directory_Clients.Open_Cap_Set
           (Client             => Client,
            Entry_Count        => Null_Cap,
            Entry_Name         => Null_Cap,
            Entry_Kind_Of      => Null_Cap,
            Find_Entry         =>
              Operation_Cap (Parent, Directories.Find_Entry_Endpoint),
            Get_Branch         => Null_Cap,
            Get_Leaf           => Null_Cap,
            Created            => Null_Cap,
            Modified           => Null_Cap,
            Entry_File_Kind    =>
              Operation_Cap (Parent, Directories.Entry_File_Kind_Endpoint),
            Entry_Size         => Null_Cap,
            Entry_Created      => Null_Cap,
            Entry_Modified     => Null_Cap,
            Get_Ordinary_File  => Null_Cap,
            Get_Directory      =>
              Operation_Cap (Parent, Directories.Get_Directory_Endpoint),
            Get_Special_Reader => Null_Cap);
      exception
         when Invocation_Error =>
            return Null_Cap;
      end;

      begin
         Index := Directory_Clients.Find_Entry (Client, Name);
         if Index > 0
           and then Directory_Clients.Entry_File_Kind (Client, Index)
             = Rose.Interfaces.Files.Directory.Directory
         then
            declare
               Child : Rose.Interfaces.Files.Directory
                 .Directory_Object'Class :=
                   Directory_Clients.Get_Directory (Client, Index);
            begin
               Result := Child.Directory_Cap;
            end;
         end if;
      exception
         when Invocation_Error =>
            Result := Null_Cap;
      end;
      Directory_Clients.Close (Client);
      return Result;
   end Child_In;

   -----------------------
   -- Library_Directory --
   -----------------------

   function Library_Directory
     (System       : Rose.Capabilities.Capability;
      Package_Name : String)
      return Rose.Capabilities.Capability
   is
      Client  : Fixed_Clients.Fixed_Directory_Client;
      Library : Rose.Capabilities.Capability;
      Result  : Rose.Capabilities.Capability := Null_Cap;
   begin
      if System = Null_Cap then
         return Null_Cap;
      end if;

      begin
         Open_Lookup (Client, System);
      exception
         when Invocation_Error =>
            return Null_Cap;
      end;

      Library := System_Entry (Client, Library_Name);
      if Library /= Null_Cap then
         Result := Package_In_Library (Library, Package_Name);
         Rose.System_Calls.Delete_Cap (Library);
      end if;

      --  A package with nothing in the library gets the null directory,
      --  never the null cap (ADR 0060, section 1).

      if Result = Null_Cap then
         Result := System_Entry (Client, Null_Directory_Name);
      end if;

      Fixed_Clients.Close (Client);
      return Result;
   end Library_Directory;

   -----------------
   -- Open_Lookup --
   -----------------

   procedure Open_Lookup
     (Client : out Fixed_Clients.Fixed_Directory_Client;
      System : Rose.Capabilities.Capability)
   is
      package Fixed renames Rose.Interfaces.Files.Fixed_Directory;
      Find_Entry      : Rose.Capabilities.Capability := Null_Cap;
      Entry_File_Kind : Rose.Capabilities.Capability := Null_Cap;
      Get_Directory   : Rose.Capabilities.Capability := Null_Cap;
   begin
      Find_Entry := Operation_Cap (System, Fixed.Find_Entry_Endpoint);
      Entry_File_Kind :=
        Operation_Cap (System, Fixed.Entry_File_Kind_Endpoint);
      Get_Directory := Operation_Cap (System, Fixed.Get_Directory_Endpoint);
      Fixed_Clients.Open_Cap_Set
        (Client              => Client,
         Entry_Count         => Null_Cap,
         Entry_Name          => Null_Cap,
         Entry_Kind_Of       => Null_Cap,
         Find_Entry          => Find_Entry,
         Get_Branch          => Null_Cap,
         Get_Leaf            => Null_Cap,
         Created             => Null_Cap,
         Modified            => Null_Cap,
         Entry_File_Kind     => Entry_File_Kind,
         Entry_Size          => Null_Cap,
         Entry_Created       => Null_Cap,
         Entry_Modified      => Null_Cap,
         Get_Ordinary_File   => Null_Cap,
         Get_Directory       => Get_Directory,
         Get_Special_Reader  => Null_Cap,
         Get_Writable_File   => Null_Cap,
         Get_Fixed_Directory => Null_Cap,
         Get_Special_File    => Null_Cap);
   exception
      when Invocation_Error =>
         Rose.System_Calls.Delete_Cap (Find_Entry);
         Rose.System_Calls.Delete_Cap (Entry_File_Kind);
         raise;
   end Open_Lookup;

   -------------------
   -- Operation_Cap --
   -------------------

   function Operation_Cap
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      Cap : constant Rose.Capabilities.Capability :=
        Rose.System_Calls.Bound_Cap (Interface_Cap, Id);
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         raise Invocation_Error with "Rose.Libraries: operation cap";
      end if;
      return Cap;
   end Operation_Cap;

   -----------------------
   -- Package_Directory --
   -----------------------

   function Package_Directory (Package_Name : String) return String
   is (Rose.Packages.Names.Package_Path (Package_Name));

   ------------------------
   -- Package_In_Library --
   ------------------------

   function Package_In_Library
     (Library      : Rose.Capabilities.Capability;
      Package_Name : String)
      return Rose.Capabilities.Capability
   is
      Path    : constant String := Package_Directory (Package_Name);
      First   : Positive := Path'First;
      Current : Rose.Capabilities.Capability := Library;
   begin
      if Path = "" then
         return Null_Cap;
      end if;

      for I in Path'First .. Path'Last + 1 loop
         if I > Path'Last or else Path (I) = '/' then
            declare
               Next : constant Rose.Capabilities.Capability :=
                 Child_In (Current, Path (First .. I - 1));
            begin
               if Current /= Library then
                  Rose.System_Calls.Delete_Cap (Current);
               end if;
               Current := Next;
            end;
            exit when Current = Null_Cap;
            First := I + 1;
         end if;
      end loop;

      return Current;
   end Package_In_Library;

   ------------------
   -- System_Entry --
   ------------------

   function System_Entry
     (System : in out Fixed_Clients.Fixed_Directory_Client;
      Name   : String)
      return Rose.Capabilities.Capability
   is
      Index : Natural;
   begin
      Index := Fixed_Clients.Find_Entry (System, Name);
      if Index = 0
        or else Fixed_Clients.Entry_File_Kind (System, Index)
          /= Rose.Interfaces.Files.Directory.Directory
      then
         return Null_Cap;
      end if;

      declare
         Child : Rose.Interfaces.Files.Directory.Directory_Object'Class :=
                   Fixed_Clients.Get_Directory (System, Index);
      begin
         return Child.Directory_Cap;
      end;
   exception
      when Invocation_Error =>
         return Null_Cap;
   end System_Entry;

end Rose.Libraries;
