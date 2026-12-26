with Ada.Command_Line;
with Ada.Text_IO;

with Checks;
with Framing_Tests;
with RFC8448_Tests;
with Schedule_Tests;

--  Check Rose.TLS (#1863): RFC 8448's handshake, the key schedule of
--  every suite from schedule.txt, and the framing of records, messages
--  and alerts, from rfc8448.txt and schedule.txt in the directory that
--  the argument names, vectors by default. It runs on the host.

procedure TLS_Test is

   Directory : constant String :=
                 (if Ada.Command_Line.Argument_Count = 0
                  then "vectors"
                  else Ada.Command_Line.Argument (1));

begin
   RFC8448_Tests (Directory & "/rfc8448.txt");
   Schedule_Tests (Directory & "/schedule.txt");
   Framing_Tests;

   if Checks.Failures > 0 then
      Ada.Text_IO.Put_Line
        ("FAIL" & Natural'Image (Checks.Failures) & " checks");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end TLS_Test;
