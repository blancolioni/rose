with Ada.Text_IO;

with Rose.Command_Line;
with Rose.Interfaces.Objects;

procedure Rose.Core.Ping
  (Host    : in out Rose.Interfaces.Network.Host.Host_Object'Class;
   Count   : Natural := 4;
   Timeout : Natural := 2000)
is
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
   for I in 1 .. Count loop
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
