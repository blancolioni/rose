with Ada.Command_Line;
with Ada.Text_IO;

with Bundle_Tests;
with Certificate_Tests;
with Checks;
with DER_Tests;
with Names_Tests;
with Path_Tests;
with PEM_Tests;

--  Check Rose.DER and Rose.X509 (#1861, #1862): DER by hand, the
--  certificates of x509.txt and bundle.pem in the directory that the
--  first argument names, vectors by default, the root bundle that the
--  second names, or the system's own, host names by hand, and the paths
--  of paths.txt. It runs on the host.

procedure X509_Test is

   Directory : constant String :=
                 (if Ada.Command_Line.Argument_Count = 0
                  then "vectors"
                  else Ada.Command_Line.Argument (1));

   Bundle    : constant String :=
                 (if Ada.Command_Line.Argument_Count < 2
                  then ""
                  else Ada.Command_Line.Argument (2));

begin
   DER_Tests;
   Certificate_Tests (Directory & "/x509.txt");
   PEM_Tests (Directory & "/bundle.pem", Directory & "/x509.txt");
   Bundle_Tests (Bundle);
   Names_Tests;
   Path_Tests (Directory);

   if Checks.Failures > 0 then
      Ada.Text_IO.Put_Line
        ("FAIL" & Natural'Image (Checks.Failures) & " checks");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end X509_Test;
