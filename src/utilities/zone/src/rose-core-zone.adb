with Ada.Directories;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Objects;

procedure Rose.Core.Zone
  (Clock_Service       : in out
     Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Zone_Service        : in out
     Rose.Interfaces.Time.Zone.Zone_Object'Class;
   Zones_Service       : in out
     Rose.Interfaces.Time.Zones.Zones_Object'Class;
   Package_State       : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Package_Library     : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Zones_Admin_Service : in out
     Rose.Interfaces.Time.Zones_Admin.Zones_Admin_Object'Class;
   Name                : String := "";
   System              : Boolean := False;
   List                : Boolean := False)
is

   --  The run-time system reaches the package state itself, as //state
   --  (ADR 0060). The command declares it, and the library under it, so
   --  that petal gives them.

   pragma Unreferenced (Package_State, Package_Library);

   use type Rose.Capabilities.Capability;

   Settings_Path : constant String := "//state/settings";
   Setting_Path  : constant String := Settings_Path & "/time-zone";
   --  The user's setting, which petal reads from the package state of
   --  rose-core (ADR 0079, section 5).

   Now : constant Rose.Interfaces.Core.Units.Time :=
           Rose.Interfaces.Core.Units.Time (Clock_Service.Realtime);

   procedure Fail (Message : String)
     with No_Return;
   --  Report Message and fail the command.

   function Is_Zone (Zone_Name : String) return Boolean;
   --  Whether Zone_Name is the name of a zone, exactly.

   function Offset_Image (Seconds : Integer) return String;
   --  Seconds east of UTC, as +01:00, -03:30 or +00:00.

   procedure Put_Zone
     (Zone : in out Rose.Interfaces.Time.Zone.Zone_Object'Class);
   --  Write Zone's name, and its abbreviation and offset now.

   procedure Put_Zones (Area : String);
   --  Write the name of each zone in Area, or of every zone if Area is
   --  empty.

   procedure Set_User_Zone (Zone_Name : String);
   --  Write Zone_Name as the user's setting.

   procedure Set_System_Zone (Zone_Name : String);
   --  Set the system's zone to Zone_Name, through the admin role.

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   -------------
   -- Is_Zone --
   -------------

   function Is_Zone (Zone_Name : String) return Boolean is
   begin
      declare
         Zone : constant Rose.Interfaces.Time.Zone.Zone_Object'Class :=
                  Zones_Service.Get_Zone (Zone_Name);
         pragma Unreferenced (Zone);
      begin
         return True;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Is_Zone;

   ------------------
   -- Offset_Image --
   ------------------

   function Offset_Image (Seconds : Integer) return String is
      Minutes : constant Natural := abs Seconds / 60;
      Hours   : constant Natural := Minutes / 60;
      Rest    : constant Natural := Minutes mod 60;

      function Two (Value : Natural) return String
      is ((1 => Character'Val (Character'Pos ('0') + Value / 10 mod 10),
           2 => Character'Val (Character'Pos ('0') + Value mod 10)));

   begin
      return (if Seconds < 0 then "-" else "+")
        & Two (Hours) & ":" & Two (Rest);
   end Offset_Image;

   --------------
   -- Put_Zone --
   --------------

   procedure Put_Zone
     (Zone : in out Rose.Interfaces.Time.Zone.Zone_Object'Class)
   is
   begin
      Ada.Text_IO.Put_Line
        (Zone.Name & " " & Zone.Abbreviation (Now) & " "
         & Offset_Image (Integer (Zone.Utc_Offset (Now))));
   end Put_Zone;

   ---------------
   -- Put_Zones --
   ---------------

   procedure Put_Zones (Area : String) is
      Prefix : constant String := Area & "/";
      Count  : constant Natural := Zones_Service.Zone_Count;
      Found  : Boolean := False;
   begin
      for Index in 1 .. Count loop
         declare
            Zone_Name : constant String := Zones_Service.Zone_Name (Index);
         begin
            if Area = ""
              or else (Zone_Name'Length > Prefix'Length
                       and then Zone_Name
                         (Zone_Name'First
                          .. Zone_Name'First + Prefix'Length - 1)
                       = Prefix)
            then
               Ada.Text_IO.Put_Line (Zone_Name);
               Found := True;
            end if;
         end;
      end loop;

      if not Found then
         Fail ((if Area = "" then "there are no zones"
                else "no zones in " & Area));
      end if;
   end Put_Zones;

   ---------------------
   -- Set_System_Zone --
   ---------------------

   procedure Set_System_Zone (Zone_Name : String) is
   begin
      if Zones_Admin_Service.Zones_Admin_Cap
        = Rose.Capabilities.Null_Capability
      then
         Fail ("setting the system's zone needs sudo time");
      end if;

      begin
         Zones_Admin_Service.Set_System_Zone (Zone_Name);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Fail ("unable to set the system's zone");
      end;
   end Set_System_Zone;

   -------------------
   -- Set_User_Zone --
   -------------------

   procedure Set_User_Zone (Zone_Name : String) is
      File : Ada.Text_IO.File_Type;
   begin
      if not Ada.Directories.Exists (Settings_Path) then
         Ada.Directories.Create_Path (Settings_Path);
      end if;
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Setting_Path);
      Ada.Text_IO.Put_Line (File, Zone_Name);
      Ada.Text_IO.Close (File);
   end Set_User_Zone;

begin
   if List then
      Put_Zones (Name);

   elsif Name = "" then
      if System then
         declare
            Zone : Rose.Interfaces.Time.Zone.Zone_Object'Class :=
                     Zones_Service.System_Zone;
         begin
            Put_Zone (Zone);
         end;
      elsif Zone_Service.Zone_Cap = Rose.Capabilities.Null_Capability then
         Fail ("the session has no zone");
      else
         Put_Zone (Zone_Service);
      end if;

   elsif not Is_Zone (Name) then
      Fail ("there is no zone called " & Name
            & ": zone --list writes their names");

   elsif System then
      Set_System_Zone (Name);

   else
      Set_User_Zone (Name);
   end if;
end Rose.Core.Zone;
