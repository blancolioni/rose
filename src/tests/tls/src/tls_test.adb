with Ada.Command_Line;
with Ada.Text_IO;

with Checks;
with Client_Tests;
with Framing_Tests;
with Hello_Tests;
with RFC8448_Records_Tests;
with RFC8448_Tests;
with Records_Tests;
with Schedule_Tests;
with Session_Tests;

--  Check Rose.TLS (#1863, #1864): RFC 8448's handshake, the key schedule
--  of every suite from schedule.txt, the framing of records, messages and
--  alerts, the protection of records, with RFC 8448's protected records
--  of sections 3, 5 and 7, the ClientHello and ServerHello, and the
--  client, against RFC 8448's section 3 and the sessions with openssl
--  s_server in session-*.txt, all in the directory that the argument
--  names, vectors by default. It runs on the host.

procedure TLS_Test is

   Directory : constant String :=
                 (if Ada.Command_Line.Argument_Count = 0
                  then "vectors"
                  else Ada.Command_Line.Argument (1));

begin
   RFC8448_Tests (Directory & "/rfc8448.txt");
   Schedule_Tests (Directory & "/schedule.txt");
   Framing_Tests;
   RFC8448_Records_Tests (Directory & "/rfc8448.txt");
   RFC8448_Records_Tests (Directory & "/rfc8448-5.txt");
   RFC8448_Records_Tests (Directory & "/rfc8448-7.txt");
   Records_Tests;
   Hello_Tests (Directory);
   Client_Tests (Directory);
   Session_Tests (Directory);

   if Checks.Failures > 0 then
      Ada.Text_IO.Put_Line
        ("FAIL" & Natural'Image (Checks.Failures) & " checks");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end TLS_Test;
