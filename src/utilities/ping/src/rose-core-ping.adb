with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Interfaces.Objects;
with Rose.System_Calls;
with Rose.Timer_Waits;

procedure Rose.Core.Ping
  (Create_Signal : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Timer_Service : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Host          : in out Rose.Interfaces.Network.Host.Host_Object'Class;
   Count         : Natural := 4;
   Timeout       : Natural := 2000)
is
   use type Rose.Capabilities.Capability;

   Pause : constant := 1000;
   --  Milliseconds between one echo's end and the next one's start.

   Address  : constant String := Host.Address;
   Received : Natural := 0;

   function Image (Value : Natural) return String;
   --  Value, with no leading blank.

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

begin
   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);

   for I in 1 .. Count loop
      if I > 1
        and then Timer_Service.Timer_Cap /= Rose.Capabilities.Null_Capability
      then
         Rose.Timer_Waits.Wait (Timer_Service, Pause);
      end if;

      begin
         declare
            Round_Trip : constant Natural := Host.Echo (Timeout);
         begin
            Ada.Text_IO.Put_Line
              ("reply from " & Address & ": " & Image (Round_Trip) & " ms");
            Received := Received + 1;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>

            --  net doesn't say why (ADR 0007, section 3): no reply in
            --  time, or the host is unreachable.

            Ada.Text_IO.Put_Line ("no reply from " & Address);
      end;
   end loop;

   Ada.Text_IO.Put_Line
     (Image (Count) & " sent, " & Image (Received) & " received");

   if Count > 0 and then Received = 0 then
      raise Rose.Command_Line.Command_Failed
        with "no reply from " & Address;
   end if;
end Rose.Core.Ping;
