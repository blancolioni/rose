with Ada.Text_IO;

with Rose.Interfaces.Objects;

procedure Rose.Core.Time_Servers
  (Time_Servers_Admin_Service : in out
     Rose.Interfaces.Time.Time_Servers_Admin.Time_Servers_Admin_Object'Class;
   Servers           : Rose.Command_Line.String_List;
   Default           : Boolean := False)
is
   Count : constant Natural := Rose.Command_Line.Length (Servers);

   procedure Fail (Message : String)
     with No_Return;
   --  Report Message and fail the command.

   function List (First : Positive) return String;
   --  The servers from the First, a line each, as ntp's list holds them.

   procedure Set (Text : String);
   --  Make Text ntp's list, or remove the list if Text is empty.

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   ----------
   -- List --
   ----------

   function List (First : Positive) return String is
   begin
      if First > Count then
         return "";
      end if;
      return Rose.Command_Line.Element (Servers, First) & ASCII.LF
        & List (First + 1);
   end List;

   ---------
   -- Set --
   ---------

   procedure Set (Text : String) is
   begin
      Time_Servers_Admin_Service.Set_Servers (Text);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Fail ("ntp refused the list: a server is a name or address,"
               & " and a colon and a port after it if it isn't 123");
   end Set;

begin
   if Default and then Count > 0 then
      Fail ("give servers, or --default, but not both");

   elsif Default then
      Set ("");

   elsif Count > 0 then
      for Index in 1 .. Count loop
         declare
            Item : constant String :=
                     Rose.Command_Line.Element (Servers, Index);
         begin
            if Item'Length = 0
              or else (for some Ch of Item =>
                         Ch in ' ' | ASCII.HT | ASCII.LF | ASCII.CR | '#')
            then
               Fail ("'" & Item & "' isn't a server");
            end if;
         end;
      end loop;
      Set (List (1));

   else
      declare
         Text : constant String := Time_Servers_Admin_Service.Servers;
      begin
         if Text'Length = 0 then
            Ada.Text_IO.Put_Line ("ntp has no servers to ask");
         else
            Ada.Text_IO.Put (Text);
         end if;
      end;
   end if;
end Rose.Core.Time_Servers;
