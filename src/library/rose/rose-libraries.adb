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
   --  in Library, a Directory, or the null cap if Library has none.

   function System_Entry
     (System : in out Fixed_Clients.Fixed_Directory_Client;
      Name   : String)
      return Rose.Capabilities.Capability;
   --  A new cap on the Directory interface of the directory Name in
   --  System, or the null cap if System has no directory called Name.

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

      Fixed_Clients.Open (Client, System);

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

   ------------------------
   -- Package_In_Library --
   ------------------------

   function Package_In_Library
     (Library      : Rose.Capabilities.Capability;
      Package_Name : String)
      return Rose.Capabilities.Capability
   is
      Client : Directory_Clients.Directory_Client;
      Name   : constant String := Package_Directory (Package_Name);
      Index  : Natural;
      Result : Rose.Capabilities.Capability := Null_Cap;
   begin
      if Name = "" then
         return Null_Cap;
      end if;

      Directory_Clients.Open (Client, Library);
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
