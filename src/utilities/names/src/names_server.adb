with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.Directory_Names.Server;
with Rose.Interfaces.Files.Directory_Names_Admin.Server;

package body Names_Server is

   use type Rose.Capabilities.Capability;

   package Names_Interface renames
     Rose.Interfaces.Files.Directory_Names.Server;

   package Admin_Interface renames
     Rose.Interfaces.Files.Directory_Names_Admin.Server;

   Context : aliased Rose.Server.Server_Context;

   type Name_Entry is
      record
         Name      : String (1 .. Max_Name_Length);
         Name_Last : Natural := 0;
         Directory : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      end record;

   Table : array (1 .. Max_Names) of Name_Entry;
   Count : Natural := 0;
   --  The names that petal has set, in the order it set them. Each
   --  Directory is the read-only Directory cap that petal gave, which
   --  the server keeps until petal names another directory with the same
   --  name.

   function Find (Name : String) return Natural;
   --  The index of Name in Table, or 0 if it isn't there.

   procedure Refuse (Message : String)
     with No_Return;
   --  Fail the call that is being served (idle#60).

   type Names_Object is
     limited new Names_Interface.Directory_Names_Interface with null record;

   overriding function Directory_Names_Cap
     (Item : in out Names_Object)
      return Rose.Capabilities.Capability
   is (Names_Interface.Cap_Of (Context, Item));

   overriding function Get_Directory
     (Item : in out Names_Object;
      Name : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class;
   --  The directory that petal named Name. The server keeps its cap: the
   --  reply sends a copy. Fails if there is no such name.

   type Admin_Object is
     limited new Admin_Interface.Directory_Names_Admin_Interface
   with null record;

   overriding function Directory_Names_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability
   is (Admin_Interface.Cap_Of (Context, Item));

   overriding procedure Set_Directory
     (Item      : in out Admin_Object;
      Name      : String;
      Directory : in out
        Rose.Interfaces.Files.Directory.Directory_Object'Class);
   --  Name Directory, or give a name that is there the new directory,
   --  deleting the old one's cap. The server keeps Directory's cap.

   The_Names : aliased Names_Object;
   The_Admin : aliased Admin_Object;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Admin : out Rose.Capabilities.Capability;
      Names : out Rose.Capabilities.Capability)
   is
   begin
      Admin_Interface.Attach (Context, The_Admin'Access);
      Names_Interface.Attach (Context, The_Names'Access);
      Admin := The_Admin.Directory_Names_Admin_Cap;
      Names := The_Names.Directory_Names_Cap;
   end Create_Server;

   ----------
   -- Find --
   ----------

   function Find (Name : String) return Natural is
   begin
      for Index in 1 .. Count loop
         if Table (Index).Name (1 .. Table (Index).Name_Last) = Name then
            return Index;
         end if;
      end loop;
      return 0;
   end Find;

   -------------------
   -- Get_Directory --
   -------------------

   overriding function Get_Directory
     (Item : in out Names_Object;
      Name : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class
   is
      pragma Unreferenced (Item);
      Index : constant Natural := Find (Name);
   begin
      if Index = 0 then
         Refuse ("no directory named " & Name);
      end if;
      return Rose.Interfaces.Files.Directory.Client.From_Cap
        (Table (Index).Directory);
   end Get_Directory;

   ------------
   -- Refuse --
   ------------

   procedure Refuse (Message : String) is
   begin
      pragma Warnings (Off, "*No_Exception_Propagation*");
      pragma Warnings (Off, "*Last_Chance_Handler*");
      raise Constraint_Error with Message;
      pragma Warnings (On, "*Last_Chance_Handler*");
      pragma Warnings (On, "*No_Exception_Propagation*");
   end Refuse;

   -------------------
   -- Set_Directory --
   -------------------

   overriding procedure Set_Directory
     (Item      : in out Admin_Object;
      Name      : String;
      Directory : in out
        Rose.Interfaces.Files.Directory.Directory_Object'Class)
   is
      pragma Unreferenced (Item);
      Cap   : constant Rose.Capabilities.Capability :=
        Directory.Directory_Cap;
      Index : Natural := Find (Name);
   begin
      if Name'Length = 0 or else Name'Length > Max_Name_Length then
         Refuse ("cannot name a directory " & Name);
      elsif Cap = Rose.Capabilities.Null_Capability then
         Refuse ("no directory to name " & Name);
      elsif Index = 0 and then Count = Max_Names then
         Refuse ("no room to name " & Name);
      end if;

      if Index = 0 then
         Count := Count + 1;
         Index := Count;
         Table (Index).Name_Last := Name'Length;
         Table (Index).Name (1 .. Name'Length) := Name;
      elsif Table (Index).Directory /= Cap then
         Rose.System_Calls.Delete_Cap (Table (Index).Directory);
      end if;
      Table (Index).Directory := Cap;
   end Set_Directory;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Names_Server;
