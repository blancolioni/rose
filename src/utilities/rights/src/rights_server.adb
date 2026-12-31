with Ada.Text_IO;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Network.Local_Port.Client;
with Rose.Interfaces.Network.Local_Port;
with Rose.Interfaces.Network.Local_Ports.Client;
with Rose.Interfaces.Network.Local_Ports.Server;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Packages.Maintenance.Client;
with Rose.Interfaces.Packages.Maintenance.Server;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Observer.Client;
with Rose.Interfaces.Processes.Observer.Server;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Processes.Tracer.Client;
with Rose.Interfaces.Processes.Tracer.Server;
with Rose.Interfaces.Time.Clock_Admin.Client;
with Rose.Interfaces.Time.Clock_Admin.Server;
with Rose.Interfaces.Time.Time_Servers_Admin.Client;
with Rose.Interfaces.Time.Time_Servers_Admin.Server;
with Rose.Interfaces.Time.Zones_Admin.Client;
with Rose.Interfaces.Time.Zones_Admin.Server;
with Rose.Interfaces.Users.Rights.Server;
with Rose.Interfaces.Users.Rights_Admin.Server;
with Rose.Interfaces.Users.User;

with Rose.System_Calls;

with Rights_Policy;

package body Rights_Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   package Clock_Admin_Server renames Rose.Interfaces.Time.Clock_Admin.Server;
   package Observer_Server renames Rose.Interfaces.Processes.Observer.Server;
   package Tracer_Server renames Rose.Interfaces.Processes.Tracer.Server;
   package Ports_Server renames Rose.Interfaces.Network.Local_Ports.Server;
   package Maintenance renames Rose.Interfaces.Packages.Maintenance;
   package Packages_Server renames Maintenance.Server;
   package Servers_Admin renames Rose.Interfaces.Time.Time_Servers_Admin;
   package Servers_Admin_Server renames Servers_Admin.Server;
   package Zones_Admin renames Rose.Interfaces.Time.Zones_Admin;
   package Zones_Admin_Server renames Zones_Admin.Server;

   --  The roles that the broker holds are the ones that it declares
   --  (rose-core-rights.idl), each with the proxy that a grant of it is,
   --  and a category (ADR 0021, section 1). The category is in the
   --  role's declaration (interfaces/time-clock_admin_service.idl,
   --  interfaces/processes-system_observer_service.idl,
   --  interfaces/processes-system_tracer_service.idl,
   --  interfaces/network-local_ports_service.idl and
   --  interfaces/packages-system_packages_service.idl and
   --  interfaces/time-zones_admin_service.idl), where petal
   --  reads it from the command's metadata. That metadata is a section of
   --  the executable that isn't loaded into the process, so the broker
   --  has its own copy, here. The broker's copy is the one that decides.

   type Role_Kind is
     (No_Role, Clock_Role, Observer_Role, Tracer_Role, Ports_Role,
      Packages_Role, Zones_Role, Ntp_Role);

   function Role_Of (Name : String) return Role_Kind
   is (if Name = "Clock_Admin_Service" then Clock_Role
       elsif Name = "System_Observer_Service" then Observer_Role
       elsif Name = "System_Tracer_Service" then Tracer_Role
       elsif Name = "Local_Ports_Service" then Ports_Role
       elsif Name = "System_Packages_Service" then Packages_Role
       elsif Name = "Zones_Admin_Service" then Zones_Role
       elsif Name = "Time_Servers_Admin_Service" then Ntp_Role
       else No_Role);

   function Category_Of (Role : Role_Kind) return String
   is (case Role is
          when No_Role       => "",
          when Clock_Role    => "time",
          when Observer_Role => "observe",
          when Tracer_Role   => "debug",
          when Ports_Role    => "network",
          when Packages_Role => "packages",
          when Zones_Role    => "time",
          when Ntp_Role      => "time");

   --  The broker serves Rights, and takes the restore notice, through one
   --  object, and Rights_Admin through another.

   type Broker_Object is
     new Rose.Interfaces.Users.Rights.Server.Rights_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Rights_Cap
     (Item : in out Broker_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Broker_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Request
     (Item      : in out Broker_Object;
      User      : in out Rose.Interfaces.Users.User.User_Object'Class;
      Role_Name : String;
      Elevate   : Rose.Words.Word;
      Grant     : out Rose.Words.Word;
      Granted   : out Rose.Capabilities.Capability);

   overriding procedure Finish
     (Item  : in out Broker_Object;
      User  : in out Rose.Interfaces.Users.User.User_Object'Class;
      Grant : Rose.Words.Word);

   overriding procedure Restored (Item : in out Broker_Object);

   type Admin_Object is
     new Rose.Interfaces.Users.Rights_Admin.Server.Rights_Admin_Interface
     with null record;

   overriding function Rights_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability;

   overriding function Allow
     (Item     : in out Admin_Object;
      User     : String;
      Category : String;
      Mode     : Rose.Words.Word)
      return Rose.Words.Word;

   --  A grant is a proxy for the role's interface, which the broker
   --  serves and forwards to the cap that it holds. A server can't take
   --  back the caps of one object yet (#769), so the broker revokes a
   --  grant by failing its calls. Each grant is a new object, which is
   --  never attached again, so a copy of a revoked grant stays dead. The
   --  table keeps who each grant was made to, and the proxy its number,
   --  and a proxy works only while the grant of its number is live.

   type Grant_Record is
      record
         Live      : Boolean := False;
         Number    : Rose.Words.Word := 0;
         User      : String (1 .. Rights_Policy.Max_User_Length);
         User_Last : Natural := 0;
      end record;

   Max_Grants : constant := 64;
   --  The most grants that are live at once.

   Grants      : array (1 .. Max_Grants) of Grant_Record;
   Next_Number : Rose.Words.Word := 1;
   --  The number of the next grant, which the requester is given, to
   --  finish it with.

   procedure Check (Number : Rose.Words.Word);
   --  Fail the call if the grant Number has been revoked.

   --  A grant of Clock_Admin_Service.

   type Clock_Grant is
     new Clock_Admin_Server.Clock_Admin_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Clock_Cap
     (Item : in out Clock_Grant)
      return Rose.Capabilities.Capability;

   overriding function Clock_Admin_Cap
     (Item : in out Clock_Grant)
      return Rose.Capabilities.Capability;

   overriding function Monotonic
     (Item : in out Clock_Grant)
      return Rose.Words.Word_64;

   overriding function Realtime
     (Item : in out Clock_Grant)
      return Rose.Words.Word_64;

   overriding function Realtime_Is_Trusted
     (Item : in out Clock_Grant)
      return Boolean;

   overriding function Cycles_To_Nanoseconds
     (Item   : in out Clock_Grant;
      Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64;

   overriding procedure Set_Realtime
     (Item        : in out Clock_Grant;
      Nanoseconds : Rose.Words.Word_64);

   type Clock_Grant_Access is access all Clock_Grant;

   --  A grant of System_Observer_Service (ADR 0054, section 2). Release
   --  ends the grant, as Finish does, and not the observer that the
   --  broker holds.

   type Observer_Grant is
     new Observer_Server.Observer_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Resource_Cap
     (Item : in out Observer_Grant)
      return Rose.Capabilities.Capability;

   overriding function Observer_Cap
     (Item : in out Observer_Grant)
      return Rose.Capabilities.Capability;

   overriding procedure Release (Item : in out Observer_Grant);

   overriding function Next_Process
     (Item  : in out Observer_Grant;
      After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id;

   overriding function Process_Name
     (Item    : in out Observer_Grant;
      Process : Rose.Objects.Object_Id)
      return String;

   overriding procedure Get_State
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      State    : out Rose.Words.Word;
      Priority : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Faults   : out Rose.Words.Word);

   overriding procedure Get_Times
     (Item      : in out Observer_Grant;
      Process   : Rose.Objects.Object_Id;
      CPU_Ticks : out Rose.Words.Word_64;
      Age_Ticks : out Rose.Words.Word_64);

   overriding procedure Get_Messages
     (Item        : in out Observer_Grant;
      Process     : Rose.Objects.Object_Id;
      Invocations : out Rose.Words.Word_64;
      Received    : out Rose.Words.Word_64);

   overriding procedure Get_Pages
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      Resident : out Rose.Words.Word_64;
      Reserved : out Rose.Words.Word_64);

   overriding procedure Get_Banks
     (Item        : in out Observer_Grant;
      Process     : Rose.Objects.Object_Id;
      Bank        : out Rose.Words.Word;
      Parent_Bank : out Rose.Words.Word);

   overriding function Next_Cap
     (Item    : in out Observer_Grant;
      Process : Rose.Objects.Object_Id;
      After   : Rose.Words.Word)
      return Rose.Words.Word;

   overriding procedure Get_Cap
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      Slot     : Rose.Words.Word;
      Kind     : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Index    : out Rose.Words.Word;
      Endpoint : out Rose.Words.Word_64);

   overriding procedure Get_Cap_Server
     (Item       : in out Observer_Grant;
      Process    : Rose.Objects.Object_Id;
      Slot       : Rose.Words.Word;
      Server     : out Rose.Objects.Object_Id;
      Identifier : out Rose.Words.Word);

   type Observer_Grant_Access is access all Observer_Grant;

   --  A grant of System_Tracer_Service (ADR 0083, section 2), under
   --  sudo debug. Release ends the grant, as Finish does, and not the
   --  tracer that the broker holds. Flags that it set stay set.

   type Tracer_Grant is
     new Tracer_Server.Tracer_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Resource_Cap
     (Item : in out Tracer_Grant)
      return Rose.Capabilities.Capability;

   overriding function Tracer_Cap
     (Item : in out Tracer_Grant)
      return Rose.Capabilities.Capability;

   overriding procedure Release (Item : in out Tracer_Grant);

   overriding procedure Set_Trace
     (Item    : in out Tracer_Grant;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word);

   overriding function Get_Trace
     (Item    : in out Tracer_Grant;
      Process : Rose.Objects.Object_Id)
      return Rose.Words.Word;

   type Tracer_Grant_Access is access all Tracer_Grant;

   --  A grant of Local_Ports_Service (ADR 0007, section 3; #1441). The
   --  Local_Port that Get_Local_Port returns is net's own, so a port
   --  that a grant gave goes on working after the grant ends: revoking
   --  the grant stops it giving more. A command that listens, such as
   --  serve, keeps its listener across a restore, which ends every grant
   --  (Restored, below), as ADR 0007, section 6, says a listener lasts.

   type Ports_Grant is
     new Ports_Server.Local_Ports_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Local_Ports_Cap
     (Item : in out Ports_Grant)
      return Rose.Capabilities.Capability;

   overriding function Get_Local_Port
     (Item : in out Ports_Grant;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class;

   type Ports_Grant_Access is access all Ports_Grant;

   --  A grant of System_Packages_Service (ADR 0077, section 2; #2192):
   --  the packages installed for everyone, under sudo packages. What it
   --  installs outlives the grant, as a port does.

   type Packages_Grant is
     new Packages_Server.Maintenance_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Lookup_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability;

   overriding function Installed_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability;

   overriding function Maintenance_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability;

   overriding function Find
     (Item : in out Packages_Grant;
      Name : String)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class;

   overriding function First_Position
     (Item : in out Packages_Grant;
      From : String)
      return Natural;

   overriding function Name_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String;

   overriding function Installed_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String;

   overriding function Need_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String;

   overriding function Library
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class;

   overriding procedure Check_Index
     (Item      : in out Packages_Grant;
      Index     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Signature : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Install
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Remove
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String);

   overriding function Archive_Deleted
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Boolean;

   overriding procedure Update
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class);

   overriding procedure Hold
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String);

   overriding procedure Unhold
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String);

   overriding function Is_Held
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Boolean;

   overriding function Offer
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
      return Maintenance.Offer_Result;

   type Packages_Grant_Access is access all Packages_Grant;

   --  A grant of Zones_Admin_Service (ADR 0079, section 8; #2161): the
   --  system's zone, under sudo time, as the clock is.

   type Zones_Grant is
     new Zones_Admin_Server.Zones_Admin_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Zones_Admin_Cap
     (Item : in out Zones_Grant)
      return Rose.Capabilities.Capability;

   overriding procedure Set_System_Zone
     (Item : in out Zones_Grant;
      Name : String);

   type Zones_Grant_Access is access all Zones_Grant;

   --  A grant of Time_Servers_Admin_Service (ADR 0072, section 5; #1885): the
   --  servers that ntp asks, under sudo time, as the clock is.

   type Ntp_Grant is
     new Servers_Admin_Server.Time_Servers_Admin_Interface with
      record
         Number : Rose.Words.Word := 0;
      end record;

   overriding function Time_Servers_Admin_Cap
     (Item : in out Ntp_Grant)
      return Rose.Capabilities.Capability;

   overriding procedure Set_Servers
     (Item : in out Ntp_Grant;
      List : String);

   overriding function Servers
     (Item : in out Ntp_Grant)
      return String;

   type Ntp_Grant_Access is access all Ntp_Grant;

   Context       : Rose.Server.Server_Context;
   The_Broker    : aliased Broker_Object;
   The_Admin     : aliased Admin_Object;
   Real_Clock    : Rose.Interfaces.Time.Clock_Admin.Client.Clock_Admin_Client;
   Real_Observer : Rose.Interfaces.Processes.Observer.Client.Observer_Client;
   Have_Observer : Boolean := False;
   --  The observer of the root bank, which init gives the broker, or none
   --  if observe isn't running.
   Real_Tracer   : Rose.Interfaces.Processes.Tracer.Client.Tracer_Client;
   Have_Tracer   : Boolean := False;
   --  The tracer of the root bank, which init gives the broker, or none
   --  if observe isn't running.
   Real_Ports    : Rose.Interfaces.Network.Local_Ports.Client
     .Local_Ports_Client;
   Have_Ports    : Boolean := False;
   --  Net's Local_Ports, which init gives the broker, or none if net isn't
   --  running.
   Last_Port     : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The Local_Port that the last Get_Local_Port returned. The reply
   --  took a copy, and the next Get_Local_Port deletes this one, so that
   --  the broker keeps one port's cap at most, and not one for each.
   Real_Packages : Maintenance.Client.Maintenance_Client;
   Have_Packages : Boolean := False;
   --  The system's packages, which init gives the broker, or none if
   --  packages isn't running.
   Real_Zones    : Zones_Admin.Client.Zones_Admin_Client;
   Have_Zones    : Boolean := False;
   --  zones's Zones_Admin, which init gives the broker, or none if zones
   --  isn't running.
   Real_Ntp      : Servers_Admin.Client.Time_Servers_Admin_Client;
   Have_Ntp      : Boolean := False;
   --  ntp's Time_Servers_Admin, which init gives the broker, or none if
   --  ntp isn't running.
   Last_Found    : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Last_Library  : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The Launch that the last Find returned, and the directory that the
   --  last Library returned, kept and deleted as Last_Port is.

   procedure Replace_Last
     (Last : in out Rose.Capabilities.Capability;
      Cap  : Rose.Capabilities.Capability);
   --  Delete Last, if it is a cap, and make it Cap.

   function Find_Grant (Number : Rose.Words.Word) return Natural;
   --  The index in Grants of the live grant Number, or 0.

   procedure Get_User_Name
     (User : in out Rose.Interfaces.Users.User.User_Object'Class;
      Name : out String;
      Last : out Natural);
   --  The name of User, or Last = 0 if it can't be asked.

   procedure Revoke (Index : Positive);

   ---------------
   -- Admin_Cap --
   ---------------

   function Admin_Cap return Rose.Capabilities.Capability is
   begin
      return Rose.Interfaces.Users.Rights_Admin.Server.Cap_Of
        (Context, The_Admin);
   end Admin_Cap;

   -----------
   -- Allow --
   -----------

   overriding function Allow
     (Item     : in out Admin_Object;
      User     : String;
      Category : String;
      Mode     : Rose.Words.Word)
      return Rose.Words.Word
   is
      pragma Unreferenced (Item);

      --  User and Category are the request's buffer, so copy them before
      --  this process makes an invocation of its own, which writing the
      --  audit line does.

      Who           : constant String (1 .. User'Length) := User;
      Category_Name : constant String (1 .. Category'Length) := Category;
      Success       : Boolean := False;
   begin
      if Mode <= Rights_Policy.Mode'Pos (Rights_Policy.Mode'Last) then
         Rights_Policy.Allow
           (Who, Category_Name, Rights_Policy.Mode'Val (Mode), Success);
      end if;

      --  A change of policy is audited as a request is (ADR 0021,
      --  section 6).

      Ada.Text_IO.Put ("rights: allow " & Who & " " & Category_Name & ": ");
      if not Success then
         Ada.Text_IO.Put_Line ("refused");
      else
         Ada.Text_IO.Put_Line
           (case Rights_Policy.Mode'Val (Mode) is
               when Rights_Policy.None    => "none",
               when Rights_Policy.Elevate => "elevate",
               when Rights_Policy.Granted => "granted");
      end if;
      Ada.Text_IO.Flush;

      return (if Success then 1 else 0);
   end Allow;

   ---------------------
   -- Archive_Deleted --
   ---------------------

   overriding function Archive_Deleted
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Boolean
   is
   begin
      Check (Item.Number);
      return Real_Packages.Archive_Deleted (Name, Major);
   end Archive_Deleted;

   -----------
   -- Check --
   -----------

   procedure Check (Number : Rose.Words.Word) is
   begin
      if Find_Grant (Number) = 0 then
         raise Constraint_Error with "rights: the grant was revoked";
      end if;
   end Check;

   -----------------
   -- Check_Index --
   -----------------

   overriding procedure Check_Index
     (Item      : in out Packages_Grant;
      Index     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Signature : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
   begin
      Check (Item.Number);
      Real_Packages.Check_Index (Index, Signature);
   end Check_Index;

   ---------------------
   -- Clock_Admin_Cap --
   ---------------------

   overriding function Clock_Admin_Cap
     (Item : in out Clock_Grant)
      return Rose.Capabilities.Capability
   is (Clock_Admin_Server.Cap_Of (Context, Item));

   ---------------
   -- Clock_Cap --
   ---------------

   overriding function Clock_Cap
     (Item : in out Clock_Grant)
      return Rose.Capabilities.Capability
   is (Clock_Admin_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Time.Clock_Admin.Clock_Interface));

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Clock_Admin : Rose.Capabilities.Capability;
      Observer    : Rose.Capabilities.Capability;
      Tracer      : Rose.Capabilities.Capability;
      Local_Ports : Rose.Capabilities.Capability;
      Packages    : Rose.Capabilities.Capability;
      Zones       : Rose.Capabilities.Capability;
      Ntp         : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Time.Clock_Admin.Client.Open (Real_Clock, Clock_Admin);
      if Observer /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Processes.Observer.Client.Open
           (Real_Observer, Observer);
         Have_Observer := True;
      end if;
      if Tracer /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Processes.Tracer.Client.Open (Real_Tracer, Tracer);
         Have_Tracer := True;
      end if;
      if Local_Ports /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Network.Local_Ports.Client.Open
           (Real_Ports, Local_Ports);
         Have_Ports := True;
      end if;
      if Packages /= Rose.Capabilities.Null_Capability then
         Maintenance.Client.Open (Real_Packages, Packages);
         Have_Packages := True;
      end if;
      if Zones /= Rose.Capabilities.Null_Capability then
         Zones_Admin.Client.Open (Real_Zones, Zones);
         Have_Zones := True;
      end if;
      if Ntp /= Rose.Capabilities.Null_Capability then
         Servers_Admin.Client.Open (Real_Ntp, Ntp);
         Have_Ntp := True;
      end if;
      Rose.Interfaces.Users.Rights.Server.Publish (Context, The_Broker'Access);
      Rose.Interfaces.Users.Rights_Admin.Server
        .Attach (Context, The_Admin'Access);
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Broker'Access);
   end Create_Server;

   ---------------------------
   -- Cycles_To_Nanoseconds --
   ---------------------------

   overriding function Cycles_To_Nanoseconds
     (Item   : in out Clock_Grant;
      Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64
   is
   begin
      Check (Item.Number);
      return Real_Clock.Cycles_To_Nanoseconds (Cycles);
   end Cycles_To_Nanoseconds;

   ----------
   -- Find --
   ----------

   overriding function Find
     (Item : in out Packages_Grant;
      Name : String)
      return Rose.Interfaces.Processes.Launch.Launch_Object'Class
   is
   begin
      Check (Item.Number);
      declare
         Found : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Real_Packages.Find (Name);
      begin
         Replace_Last (Last_Found, Found.Launch_Cap);
      end;
      return Rose.Interfaces.Processes.Launch.Client.From_Cap (Last_Found);
   end Find;

   ----------------
   -- Find_Grant --
   ----------------

   function Find_Grant (Number : Rose.Words.Word) return Natural is
   begin
      for Index in Grants'Range loop
         if Grants (Index).Live
           and then Grants (Index).Number = Number
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Find_Grant;

   ------------
   -- Finish --
   ------------

   overriding procedure Finish
     (Item  : in out Broker_Object;
      User  : in out Rose.Interfaces.Users.User.User_Object'Class;
      Grant : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
      Name  : String (1 .. Rights_Policy.Max_User_Length);
      Last  : Natural;
      Index : constant Natural := Find_Grant (Grant);
   begin
      if Index = 0 then
         return;
      end if;

      Get_User_Name (User, Name, Last);

      --  Only the user that a grant was made to can end it.

      if Last > 0
        and then Name (1 .. Last)
                   = Grants (Index).User (1 .. Grants (Index).User_Last)
      then
         Revoke (Index);
      end if;
   end Finish;

   --------------------
   -- First_Position --
   --------------------

   overriding function First_Position
     (Item : in out Packages_Grant;
      From : String)
      return Natural
   is
   begin
      Check (Item.Number);
      return Real_Packages.First_Position (From);
   end First_Position;

   ---------------
   -- Get_Banks --
   ---------------

   overriding procedure Get_Banks
     (Item        : in out Observer_Grant;
      Process     : Rose.Objects.Object_Id;
      Bank        : out Rose.Words.Word;
      Parent_Bank : out Rose.Words.Word)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Banks (Process, Bank, Parent_Bank);
   end Get_Banks;

   -------------
   -- Get_Cap --
   -------------

   overriding procedure Get_Cap
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      Slot     : Rose.Words.Word;
      Kind     : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Index    : out Rose.Words.Word;
      Endpoint : out Rose.Words.Word_64)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Cap (Process, Slot, Kind, Flags, Index, Endpoint);
   end Get_Cap;

   --------------------
   -- Get_Cap_Server --
   --------------------

   overriding procedure Get_Cap_Server
     (Item       : in out Observer_Grant;
      Process    : Rose.Objects.Object_Id;
      Slot       : Rose.Words.Word;
      Server     : out Rose.Objects.Object_Id;
      Identifier : out Rose.Words.Word)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Cap_Server (Process, Slot, Server, Identifier);
   end Get_Cap_Server;

   --------------------
   -- Get_Local_Port --
   --------------------

   overriding function Get_Local_Port
     (Item : in out Ports_Grant;
      Port : Natural)
      return Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class
   is
   begin
      Check (Item.Number);

      if Last_Port /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Last_Port);
         Last_Port := Rose.Capabilities.Null_Capability;
      end if;

      declare
         Granted : Rose.Interfaces.Network.Local_Port.Local_Port_Object'Class
           := Real_Ports.Get_Local_Port (Port);
      begin
         Last_Port := Granted.Local_Port_Cap;
      end;

      return Rose.Interfaces.Network.Local_Port.Client.From_Cap (Last_Port);
   end Get_Local_Port;

   ------------------
   -- Get_Messages --
   ------------------

   overriding procedure Get_Messages
     (Item        : in out Observer_Grant;
      Process     : Rose.Objects.Object_Id;
      Invocations : out Rose.Words.Word_64;
      Received    : out Rose.Words.Word_64)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Messages (Process, Invocations, Received);
   end Get_Messages;

   ---------------
   -- Get_Pages --
   ---------------

   overriding procedure Get_Pages
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      Resident : out Rose.Words.Word_64;
      Reserved : out Rose.Words.Word_64)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Pages (Process, Resident, Reserved);
   end Get_Pages;

   ---------------
   -- Get_State --
   ---------------

   overriding procedure Get_State
     (Item     : in out Observer_Grant;
      Process  : Rose.Objects.Object_Id;
      State    : out Rose.Words.Word;
      Priority : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Faults   : out Rose.Words.Word)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_State (Process, State, Priority, Flags, Faults);
   end Get_State;

   ---------------
   -- Get_Times --
   ---------------

   overriding procedure Get_Times
     (Item      : in out Observer_Grant;
      Process   : Rose.Objects.Object_Id;
      CPU_Ticks : out Rose.Words.Word_64;
      Age_Ticks : out Rose.Words.Word_64)
   is
   begin
      Check (Item.Number);
      Real_Observer.Get_Times (Process, CPU_Ticks, Age_Ticks);
   end Get_Times;

   ---------------
   -- Get_Trace --
   ---------------

   overriding function Get_Trace
     (Item    : in out Tracer_Grant;
      Process : Rose.Objects.Object_Id)
      return Rose.Words.Word
   is
   begin
      Check (Item.Number);
      return Real_Tracer.Get_Trace (Process);
   end Get_Trace;

   -------------------
   -- Get_User_Name --
   -------------------

   procedure Get_User_Name
     (User : in out Rose.Interfaces.Users.User.User_Object'Class;
      Name : out String;
      Last : out Natural)
   is
   begin
      Last := 0;
      declare
         User_Name : constant String := User.Name;
         Length    : constant Natural :=
                       Natural'Min (User_Name'Length, Name'Length);
      begin
         Name (Name'First .. Name'First + Length - 1) :=
           User_Name (User_Name'First .. User_Name'First + Length - 1);
         Last := Name'First + Length - 1;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>

         --  Not a User: a null cap, or one that fails.

         Last := 0;
   end Get_User_Name;

   ----------
   -- Hold --
   ----------

   overriding procedure Hold
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
   is
   begin
      Check (Item.Number);
      Real_Packages.Hold (Name, Major);
   end Hold;

   -------------
   -- Install --
   -------------

   overriding procedure Install
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
   begin
      Check (Item.Number);
      Real_Packages.Install (Archive);
   end Install;

   ------------------
   -- Installed_At --
   ------------------

   overriding function Installed_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String
   is
   begin
      Check (Item.Number);
      return Real_Packages.Installed_At (Position);
   end Installed_At;

   -------------------
   -- Installed_Cap --
   -------------------

   overriding function Installed_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability
   is (Packages_Server.Cap_Of
         (Context, Item, Maintenance.Installed_Interface));

   -------------
   -- Is_Held --
   -------------

   overriding function Is_Held
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Boolean
   is
   begin
      Check (Item.Number);
      return Real_Packages.Is_Held (Name, Major);
   end Is_Held;

   -------------
   -- Library --
   -------------

   overriding function Library
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
      return Rose.Interfaces.Files.Directory.Directory_Object'Class
   is
   begin
      Check (Item.Number);
      declare
         Found : Rose.Interfaces.Files.Directory.Directory_Object'Class :=
           Real_Packages.Library (Name, Major);
      begin
         Replace_Last (Last_Library, Found.Directory_Cap);
      end;
      return Rose.Interfaces.Files.Directory.Client.From_Cap (Last_Library);
   end Library;

   ---------------------
   -- Local_Ports_Cap --
   ---------------------

   overriding function Local_Ports_Cap
     (Item : in out Ports_Grant)
      return Rose.Capabilities.Capability
   is (Ports_Server.Cap_Of (Context, Item));

   ----------------
   -- Lookup_Cap --
   ----------------

   overriding function Lookup_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability
   is (Packages_Server.Cap_Of (Context, Item, Maintenance.Lookup_Interface));

   ---------------------
   -- Maintenance_Cap --
   ---------------------

   overriding function Maintenance_Cap
     (Item : in out Packages_Grant)
      return Rose.Capabilities.Capability
   is (Packages_Server.Cap_Of (Context, Item));

   ---------------
   -- Monotonic --
   ---------------

   overriding function Monotonic
     (Item : in out Clock_Grant)
      return Rose.Words.Word_64
   is
   begin
      Check (Item.Number);
      return Real_Clock.Monotonic;
   end Monotonic;

   -------------
   -- Name_At --
   -------------

   overriding function Name_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String
   is
   begin
      Check (Item.Number);
      return Real_Packages.Name_At (Position);
   end Name_At;

   -------------
   -- Need_At --
   -------------

   overriding function Need_At
     (Item     : in out Packages_Grant;
      Position : Positive)
      return String
   is
   begin
      Check (Item.Number);
      return Real_Packages.Need_At (Position);
   end Need_At;

   --------------
   -- Next_Cap --
   --------------

   overriding function Next_Cap
     (Item    : in out Observer_Grant;
      Process : Rose.Objects.Object_Id;
      After   : Rose.Words.Word)
      return Rose.Words.Word
   is
   begin
      Check (Item.Number);
      return Real_Observer.Next_Cap (Process, After);
   end Next_Cap;

   ------------------
   -- Next_Process --
   ------------------

   overriding function Next_Process
     (Item  : in out Observer_Grant;
      After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id
   is
   begin
      Check (Item.Number);
      return Real_Observer.Next_Process (After);
   end Next_Process;

   ------------------
   -- Observer_Cap --
   ------------------

   overriding function Observer_Cap
     (Item : in out Observer_Grant)
      return Rose.Capabilities.Capability
   is (Observer_Server.Cap_Of (Context, Item));

   -----------
   -- Offer --
   -----------

   overriding function Offer
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
      return Maintenance.Offer_Result
   is
   begin
      Check (Item.Number);
      return Real_Packages.Offer (Archive);
   end Offer;

   ------------------
   -- Process_Name --
   ------------------

   overriding function Process_Name
     (Item    : in out Observer_Grant;
      Process : Rose.Objects.Object_Id)
      return String
   is
   begin
      Check (Item.Number);
      return Real_Observer.Process_Name (Process);
   end Process_Name;

   --------------
   -- Realtime --
   --------------

   overriding function Realtime
     (Item : in out Clock_Grant)
      return Rose.Words.Word_64
   is
   begin
      Check (Item.Number);
      return Real_Clock.Realtime;
   end Realtime;

   -------------------------
   -- Realtime_Is_Trusted --
   -------------------------

   overriding function Realtime_Is_Trusted
     (Item : in out Clock_Grant)
      return Boolean
   is
   begin
      Check (Item.Number);
      return Real_Clock.Realtime_Is_Trusted;
   end Realtime_Is_Trusted;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Observer_Grant) is
      Index : constant Natural := Find_Grant (Item.Number);
   begin
      Check (Item.Number);
      Revoke (Index);
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Tracer_Grant) is
      Index : constant Natural := Find_Grant (Item.Number);
   begin
      Check (Item.Number);
      Revoke (Index);
   end Release;

   ------------
   -- Remove --
   ------------

   overriding procedure Remove
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
   is
   begin
      Check (Item.Number);
      Real_Packages.Remove (Name, Major);
   end Remove;

   ------------------
   -- Replace_Last --
   ------------------

   procedure Replace_Last
     (Last : in out Rose.Capabilities.Capability;
      Cap  : Rose.Capabilities.Capability)
   is
   begin
      if Last /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Last);
      end if;
      Last := Cap;
   end Replace_Last;

   -------------
   -- Request --
   -------------

   overriding procedure Request
     (Item      : in out Broker_Object;
      User      : in out Rose.Interfaces.Users.User.User_Object'Class;
      Role_Name : String;
      Elevate   : Rose.Words.Word;
      Grant     : out Rose.Words.Word;
      Granted   : out Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);

      --  Role_Name is the request's buffer, so copy it before this
      --  process makes an invocation of its own.

      Role     : constant String (1 .. Role_Name'Length) := Role_Name;
      Kind     : constant Role_Kind := Role_Of (Role);
      Category : constant String := Category_Of (Kind);
      Name     : String (1 .. Rights_Policy.Max_User_Length);
      Last     : Natural;
      Asked    : constant Boolean := Elevate /= 0;
      Held     : constant Boolean :=
                   Kind = Clock_Role
                   or else (Kind = Observer_Role and then Have_Observer)
                   or else (Kind = Tracer_Role and then Have_Tracer)
                   or else (Kind = Ports_Role and then Have_Ports)
                   or else (Kind = Packages_Role and then Have_Packages)
                   or else (Kind = Zones_Role and then Have_Zones)
                   or else (Kind = Ntp_Role and then Have_Ntp);
      --  The broker holds the role's cap: the observer and the tracer
      --  only if observe is running, the ports only if net is, the
      --  system's packages only if packages is, the system's zone only if
      --  zones is, and the time servers only if ntp is.
      Allowed  : Boolean := False;
      Slot     : Natural := 0;

      procedure Report (Outcome : String);
      --  Write a line for the request on standard output (ADR 0021,
      --  section 6).

      ------------
      -- Report --
      ------------

      procedure Report (Outcome : String) is
      begin
         Ada.Text_IO.Put ("rights: ");
         if Last > 0 then
            Ada.Text_IO.Put (Name (1 .. Last));
         else
            Ada.Text_IO.Put ("(unknown user)");
         end if;
         Ada.Text_IO.Put (" asked for " & Role);
         if Kind /= No_Role then
            Ada.Text_IO.Put (" (" & Category & ")");
         end if;
         if Asked then
            Ada.Text_IO.Put (" with sudo");
         end if;
         Ada.Text_IO.Put_Line (": " & Outcome);
         Ada.Text_IO.Flush;
      end Report;

   begin
      Grant := 0;
      Granted := Rose.Capabilities.Null_Capability;

      Get_User_Name (User, Name, Last);

      if Held and then Last > 0 then
         case Rights_Policy.Lookup (Name (1 .. Last), Category) is
            when Rights_Policy.None     => Allowed := False;
            when Rights_Policy.Elevate  => Allowed := Asked;
            when Rights_Policy.Granted  => Allowed := True;
         end case;
      end if;

      if not Allowed then
         Report ("refused");
         return;
      end if;

      for Index in Grants'Range loop
         if not Grants (Index).Live then
            Slot := Index;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Report ("refused, too many grants");
         return;
      end if;

      Grants (Slot) :=
        (Live      => True,
         Number    => Next_Number,
         User      => (others => ' '),
         User_Last => Last);
      Grants (Slot).User (1 .. Last) := Name (1 .. Last);

      --  A new proxy for every grant: a revoked one stays attached, and
      --  keeps failing its calls.

      case Kind is
         when Clock_Role =>
            declare
               Proxy : constant Clock_Grant_Access :=
                         new Clock_Grant'(Number => Next_Number);
            begin
               Clock_Admin_Server.Attach (Context, Proxy);
               Granted := Clock_Admin_Server.Cap_Of (Context, Proxy.all);
            end;
         when Observer_Role =>
            declare
               Proxy : constant Observer_Grant_Access :=
                         new Observer_Grant'(Number => Next_Number);
            begin
               Observer_Server.Attach (Context, Proxy);
               Granted := Observer_Server.Cap_Of (Context, Proxy.all);
            end;
         when Tracer_Role =>
            declare
               Proxy : constant Tracer_Grant_Access :=
                         new Tracer_Grant'(Number => Next_Number);
            begin
               Tracer_Server.Attach (Context, Proxy);
               Granted := Tracer_Server.Cap_Of (Context, Proxy.all);
            end;
         when Ports_Role =>
            declare
               Proxy : constant Ports_Grant_Access :=
                         new Ports_Grant'(Number => Next_Number);
            begin
               Ports_Server.Attach (Context, Proxy);
               Granted := Ports_Server.Cap_Of (Context, Proxy.all);
            end;
         when Packages_Role =>
            declare
               Proxy : constant Packages_Grant_Access :=
                         new Packages_Grant'(Number => Next_Number);
            begin
               Packages_Server.Attach (Context, Proxy);
               Granted := Packages_Server.Cap_Of (Context, Proxy.all);
            end;
         when Zones_Role =>
            declare
               Proxy : constant Zones_Grant_Access :=
                         new Zones_Grant'(Number => Next_Number);
            begin
               Zones_Admin_Server.Attach (Context, Proxy);
               Granted := Zones_Admin_Server.Cap_Of (Context, Proxy.all);
            end;
         when Ntp_Role =>
            declare
               Proxy : constant Ntp_Grant_Access :=
                         new Ntp_Grant'(Number => Next_Number);
            begin
               Servers_Admin_Server.Attach (Context, Proxy);
               Granted := Servers_Admin_Server.Cap_Of (Context, Proxy.all);
            end;
         when No_Role =>
            null;
      end case;

      Grant := Next_Number;
      Next_Number := Next_Number + 1;

      Report ("granted");
   end Request;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Observer_Grant)
      return Rose.Capabilities.Capability
   is (Observer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Observer.Resource_Interface));

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Tracer_Grant)
      return Rose.Capabilities.Capability
   is (Tracer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Tracer.Resource_Interface));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Broker_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Broker_Object) is
      pragma Unreferenced (Item);
   begin

      --  Elevation comes from an authentication, and a restore ends
      --  authentication (ADR 0018), so it ends every grant.

      for Index in Grants'Range loop
         if Grants (Index).Live then
            Revoke (Index);
         end if;
      end loop;
   end Restored;

   ------------
   -- Revoke --
   ------------

   procedure Revoke (Index : Positive) is
   begin
      Grants (Index).Live := False;
   end Revoke;

   ----------------------
   -- Rights_Admin_Cap --
   ----------------------

   overriding function Rights_Admin_Cap
     (Item : in out Admin_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Users.Rights_Admin.Server.Cap_Of (Context, Item));

   ----------------
   -- Rights_Cap --
   ----------------

   function Rights_Cap return Rose.Capabilities.Capability is
   begin
      return Rose.Interfaces.Users.Rights.Server.Cap_Of (Context, The_Broker);
   end Rights_Cap;

   ----------------
   -- Rights_Cap --
   ----------------

   overriding function Rights_Cap
     (Item : in out Broker_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Users.Rights.Server.Cap_Of (Context, Item));

   -------------
   -- Servers --
   -------------

   overriding function Servers
     (Item : in out Ntp_Grant)
      return String
   is
   begin
      Check (Item.Number);
      return Real_Ntp.Servers;
   end Servers;

   ------------------
   -- Set_Realtime --
   ------------------

   overriding procedure Set_Realtime
     (Item        : in out Clock_Grant;
      Nanoseconds : Rose.Words.Word_64)
   is
   begin
      Check (Item.Number);
      Real_Clock.Set_Realtime (Nanoseconds);
   end Set_Realtime;

   -----------------
   -- Set_Servers --
   -----------------

   overriding procedure Set_Servers
     (Item : in out Ntp_Grant;
      List : String)
   is
      --  List is the request's buffer, so copy it before the call to ntp.

      Copy : constant String (1 .. List'Length) := List;
   begin
      Check (Item.Number);
      Real_Ntp.Set_Servers (Copy);
   end Set_Servers;

   ---------------------
   -- Set_System_Zone --
   ---------------------

   overriding procedure Set_System_Zone
     (Item : in out Zones_Grant;
      Name : String)
   is
      --  Name is the request's buffer, so copy it before the call to
      --  zones.

      Zone : constant String (1 .. Name'Length) := Name;
   begin
      Check (Item.Number);
      Real_Zones.Set_System_Zone (Zone);
   end Set_System_Zone;

   ---------------
   -- Set_Trace --
   ---------------

   overriding procedure Set_Trace
     (Item    : in out Tracer_Grant;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word)
   is
   begin
      Check (Item.Number);
      Real_Tracer.Set_Trace (Process, Flags);
   end Set_Trace;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------------------
   -- Time_Servers_Admin_Cap --
   ----------------------------

   overriding function Time_Servers_Admin_Cap
     (Item : in out Ntp_Grant)
      return Rose.Capabilities.Capability
   is (Servers_Admin_Server.Cap_Of (Context, Item));

   ----------------
   -- Tracer_Cap --
   ----------------

   overriding function Tracer_Cap
     (Item : in out Tracer_Grant)
      return Rose.Capabilities.Capability
   is (Tracer_Server.Cap_Of (Context, Item));

   ------------
   -- Unhold --
   ------------

   overriding procedure Unhold
     (Item  : in out Packages_Grant;
      Name  : String;
      Major : String)
   is
   begin
      Check (Item.Number);
      Real_Packages.Unhold (Name, Major);
   end Unhold;

   ------------
   -- Update --
   ------------

   overriding procedure Update
     (Item    : in out Packages_Grant;
      Archive : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
   begin
      Check (Item.Number);
      Real_Packages.Update (Archive);
   end Update;

   ---------------------
   -- Zones_Admin_Cap --
   ---------------------

   overriding function Zones_Admin_Cap
     (Item : in out Zones_Grant)
      return Rose.Capabilities.Capability
   is (Zones_Admin_Server.Cap_Of (Context, Item));

end Rights_Server;
