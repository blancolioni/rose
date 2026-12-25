with Ada.Text_IO;

with Rose.Configuration;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Time.Zone;
with Rose.Interfaces.Time.Zones.Client;
with Rose.System_Calls;

with Petal.Session;

package body Petal.Zones is

   use type Rose.Capabilities.Capability;

   Null_Cap : constant Rose.Capabilities.Capability :=
                Rose.Capabilities.Null_Capability;

   Setting_Path : constant String :=
                    "package-state/rose-core/settings/time-zone";
   --  The user's setting, from home.

   Max_Name : constant := 64;
   --  The longest name that Get_Zone is asked for. Zone names are
   --  shorter: a longer setting names no zone. Petal keeps the first
   --  Max_Name characters of a setting, and its length.

   Zones_Cap : Rose.Capabilities.Capability := Null_Cap;
   Client    : Rose.Interfaces.Time.Zones.Client.Zones_Client;

   type Kept_Setting is
      record
         Text   : String (1 .. Max_Name);
         Length : Natural := 0;
      end record;
   --  A setting, as petal keeps it: its first Max_Name characters in
   --  Text, and its length.

   function Same (Kept : Kept_Setting; Name : String) return Boolean;
   function To_Kept (Name : String) return Kept_Setting;

   Kept_Zone : Rose.Capabilities.Capability := Null_Cap;
   Kept_Name : Kept_Setting;
   Kept_User : Boolean := False;
   --  The zone that Session_Zone gave last, if it isn't null, the setting
   --  that it was for, which is empty for the system's zone, and whether
   --  the setting named it. Only a zone that the setting named is given
   --  again: the system's zone is asked for each time, since zone
   --  --system can change it (#2161).

   Told_Name : Kept_Setting;
   Told      : Boolean := False;
   --  The last setting that petal said names no zone, if it said so.

   function Setting return String;
   --  The user's setting, or "" if it is missing or can't be read.

   procedure Tell (Name : String);
   --  Say that the setting Name names no zone, unless it was said last.

   ----------
   -- Same --
   ----------

   function Same (Kept : Kept_Setting; Name : String) return Boolean is
      Count : constant Natural := Natural'Min (Kept.Length, Max_Name);
   begin
      return Kept.Length = Name'Length
        and then Kept.Text (1 .. Count)
                   = Name (Name'First .. Name'First + Count - 1);
   end Same;

   ------------------
   -- Session_Zone --
   ------------------

   function Session_Zone return Rose.Capabilities.Capability is
      Name      : constant String := Setting;
      Zone      : Rose.Capabilities.Capability := Null_Cap;
      User_Zone : Boolean := False;
   begin
      if Zones_Cap = Null_Cap then
         return Null_Cap;
      end if;

      if Kept_Zone /= Null_Cap
        and then Kept_User
        and then Same (Kept_Name, Name)
      then
         return Kept_Zone;
      end if;

      if Name /= "" then
         if Name'Length <= Max_Name then
            begin
               declare
                  Found : Rose.Interfaces.Time.Zone.Zone_Object'Class :=
                            Client.Get_Zone (Name);
               begin
                  Zone := Found.Zone_Cap;
               end;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Zone := Null_Cap;
            end;
         end if;
         if Zone = Null_Cap then
            Tell (Name);
         else
            User_Zone := True;
         end if;
      end if;

      if Zone = Null_Cap then
         begin
            declare
               System : Rose.Interfaces.Time.Zone.Zone_Object'Class :=
                          Client.System_Zone;
            begin
               Zone := System.Zone_Cap;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               return Null_Cap;
         end;
      end if;

      if Kept_Zone /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Kept_Zone);
      end if;

      Kept_Zone := Zone;
      Kept_Name := To_Kept (Name);
      Kept_User := User_Zone;
      return Zone;
   end Session_Zone;

   ---------------
   -- Set_Zones --
   ---------------

   procedure Set_Zones (Zones : Rose.Capabilities.Capability) is
   begin
      Zones_Cap := Zones;
      if Zones_Cap /= Null_Cap then
         Rose.Interfaces.Time.Zones.Client.Open (Client, Zones_Cap);
      end if;
   end Set_Zones;

   -------------
   -- Setting --
   -------------

   function Setting return String is
      Home : constant Rose.Capabilities.Capability :=
               Petal.Session.Home_Tree;
   begin
      if Home = Null_Cap then
         return "";
      end if;

      declare
         Settings : Rose.Configuration.Settings :=
                      Rose.Configuration.Open (Home);
      begin
         declare
            Value : constant String :=
                      Rose.Configuration.Get_String
                        (Settings, Setting_Path, "");
         begin
            Rose.Configuration.Close (Settings);
            return Value;
         end;
      exception
         when others =>
            Rose.Configuration.Close (Settings);
            return "";
      end;
   end Setting;

   ----------
   -- Tell --
   ----------

   procedure Tell (Name : String) is
      Shown : constant String :=
                (if Name'Length <= Max_Name then Name
                 else Name (Name'First .. Name'First + Max_Name - 1)
                      & "...");
   begin
      if Told and then Same (Told_Name, Name) then
         return;
      end if;

      Ada.Text_IO.Put_Line
        ("petal: the time zone setting " & Shown
         & " names no zone, so commands get the system's");
      Told := True;
      Told_Name := To_Kept (Name);
   end Tell;

   -------------
   -- To_Kept --
   -------------

   function To_Kept (Name : String) return Kept_Setting is
      Count  : constant Natural := Natural'Min (Name'Length, Max_Name);
      Result : Kept_Setting;
   begin
      Result.Length := Name'Length;
      Result.Text (1 .. Count) := Name (Name'First .. Name'First + Count - 1);
      return Result;
   end To_Kept;

   -----------
   -- Zones --
   -----------

   function Zones return Rose.Capabilities.Capability is
   begin
      return Zones_Cap;
   end Zones;

end Petal.Zones;
