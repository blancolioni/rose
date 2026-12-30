with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Users.User.Server;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;

package body User_Server is

   use type Rose.Words.Word_32;

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#831):
   --
   --    the User object's identifier
   --    the length of the user's name, then its characters
   --
   --  The caps it holds, Home, Bank, First_Process and Cap_Set_Service,
   --  are its
   --  command's arguments, which Rose.Replacement hands over (#901). An
   --  old version without First_Process (#525) hands over none, and the
   --  new one has the null cap. The one cap that it names is the user's
   --  packages bank, "Packages_Bank", once Packages_Bank has made it
   --  (#2076). An old version without it hands over none, and the new
   --  one makes it when it is first asked for, so the format is the
   --  same.

   --  One object serves User, and Named as its ancestor. Its state is the
   --  package's, so that a checkpoint holds it with the process's memory.

   type User_Object is
     new Rose.Interfaces.Users.User.Server.User_Interface with null record;

   overriding function User_Cap
     (Item : in out User_Object)
      return Rose.Capabilities.Capability;

   overriding function Named_Cap
     (Item : in out User_Object)
      return Rose.Capabilities.Capability;

   overriding function Name (Item : in out User_Object) return String;

   subtype Kinded_Writable_Directory_Class is
     Rose.Interfaces.Files.Kinded_Writable_Directory
       .Kinded_Writable_Directory_Object'Class;

   overriding function Home_Directory
     (Item : in out User_Object)
      return Kinded_Writable_Directory_Class;

   subtype Bank_Class is Rose.Interfaces.Storage.Bank.Bank_Object'Class;

   overriding function New_Session
     (Item : in out User_Object)
      return Bank_Class;

   subtype Launch_Class is
     Rose.Interfaces.Processes.Launch.Launch_Object'Class;

   overriding function First_Process
     (Item : in out User_Object)
      return Launch_Class;

   overriding function Observer_Token
     (Item : in out User_Object)
      return Rose.Words.Word_64;

   overriding function Packages_Bank
     (Item : in out User_Object)
      return Bank_Class;

   Packages_Bank_Name : constant String := "Packages_Bank";
   --  The name the packages bank is handed over under.

   Context    : aliased Rose.Server.Server_Context;
   The_User   : aliased User_Object;
   User_Name  : String (1 .. Max_Name_Length);
   Name_Last  : Natural := 0;
   Home_Cap   : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Bank_Cap   : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   First_Cap  : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Packages_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The user's packages bank, a sub-bank of Bank_Cap, or null until
   --  Packages_Bank first makes it (#2076).
   User_Id    : Rose.Objects.Capability_Identifier := 0;
   --  The identifier that the User object had in the version that this
   --  one took over from, or 0.
   Was_Read   : Boolean := False;
   --  The state was read, from an old version or a saved one.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (User_Name       : String;
      Home            : Rose.Capabilities.Capability;
      Bank            : Rose.Capabilities.Capability;
      First_Process   : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      if not Was_Read then
         Name_Last := User_Name'Length;
         User_Server.User_Name (1 .. Name_Last) := User_Name;
      end if;

      Home_Cap := Home;
      Bank_Cap := Bank;
      First_Cap := First_Process;
      Rose.Interfaces.Users.User.Server.Attach
        (Context, The_User'Access, User_Id);
      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -------------------
   -- First_Process --
   -------------------

   overriding function First_Process
     (Item : in out User_Object)
      return Launch_Class
   is
      pragma Unreferenced (Item);
      use type Rose.Capabilities.Capability;
   begin
      if First_Cap = Rose.Capabilities.Null_Capability then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "no first process";
      end if;
      return Rose.Interfaces.Processes.Launch.Client.From_Cap (First_Cap);
   end First_Process;

   --------------------
   -- Home_Directory --
   --------------------

   overriding function Home_Directory
     (Item : in out User_Object)
      return Kinded_Writable_Directory_Class
   is
      pragma Unreferenced (Item);
   begin
      return Rose.Interfaces.Files.Kinded_Writable_Directory.Client
        .From_Cap (Home_Cap);
   end Home_Directory;

   -------------------
   -- Interface_Cap --
   -------------------

   function Interface_Cap return Rose.Capabilities.Capability is
   begin
      return Rose.Interfaces.Users.User.Server.Cap_Of (Context, The_User);
   end Interface_Cap;

   ----------
   -- Name --
   ----------

   overriding function Name (Item : in out User_Object) return String is
      pragma Unreferenced (Item);
   begin
      return User_Name (1 .. Name_Last);
   end Name;

   ---------------
   -- Named_Cap --
   ---------------

   overriding function Named_Cap
     (Item : in out User_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Users.User.Server.Cap_Of
         (Context, Item, Rose.Interfaces.Users.User.Named_Interface));

   -----------------
   -- New_Session --
   -----------------

   overriding function New_Session
     (Item : in out User_Object)
      return Bank_Class
   is
      pragma Unreferenced (Item);
      User_Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                    Rose.Interfaces.Storage.Bank.Client.From_Cap (Bank_Cap);
   begin
      return User_Bank.Create_Sub_Bank (0, 0);
   end New_Session;

   --------------------
   -- Observer_Token --
   --------------------

   overriding function Observer_Token
     (Item : in out User_Object)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Item);
      User_Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                    Rose.Interfaces.Storage.Bank.Client.From_Cap (Bank_Cap);
   begin

      --  The store's, asked each time: a restore gives the bank a new
      --  one (ADR 0054, section 1).

      return User_Bank.Observer_Token;
   end Observer_Token;

   -------------------
   -- Packages_Bank --
   -------------------

   --  The bank goes only with the user's bank, which also ends the
   --  user's sessions (ADR 0077, section 3), so it is made once and kept.

   overriding function Packages_Bank
     (Item : in out User_Object)
      return Bank_Class
   is
      pragma Unreferenced (Item);
      use type Rose.Capabilities.Capability;
   begin
      if Packages_Cap = Rose.Capabilities.Null_Capability then
         declare
            User_Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                          Rose.Interfaces.Storage.Bank.Client.From_Cap
                            (Bank_Cap);
            Sub_Bank  : constant Bank_Class :=
                          User_Bank.Create_Sub_Bank (0, 0);
         begin
            Packages_Cap := Sub_Bank.Bank_Cap;
         end;
         if Packages_Cap = Rose.Capabilities.Null_Capability then
            raise Rose.Interfaces.Objects.Invocation_Error
              with "no packages bank";
         end if;
      end if;
      return Rose.Interfaces.Storage.Bank.Client.From_Cap (Packages_Cap);
   end Packages_Bank;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
      Length  : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "user: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, User_Id);
      Natural'Read (Stream, Length);
      if Length = 0 or else Length > Max_Name_Length then
         raise Rose.Replacement.Bad_State with "user: bad name";
      end if;

      for I in 1 .. Length loop
         Character'Read (Stream, User_Name (I));
      end loop;
      Name_Last := Length;
      Packages_Cap := Named.Cap (Packages_Bank_Name);
      Was_Read := True;
   end Read_State;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------
   -- Taken_Over --
   ----------------

   function Taken_Over return Boolean is (Was_Read);

   --------------
   -- User_Cap --
   --------------

   overriding function User_Cap
     (Item : in out User_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Users.User.Server.Cap_Of (Context, Item));

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Rose.Interfaces.Users.User.Server
          .Identifier_Of (Context, The_User'Access));
      Natural'Write (Stream, Name_Last);
      for I in 1 .. Name_Last loop
         Character'Write (Stream, User_Name (I));
      end loop;
      if Packages_Cap /= Rose.Capabilities.Null_Capability then
         Named.Add (Packages_Bank_Name, Packages_Cap);
      end if;
   end Write_State;

end User_Server;
