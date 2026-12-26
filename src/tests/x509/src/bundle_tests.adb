with Ada.Directories;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.X509.PEM;

with Checks;
with Files;

procedure Bundle_Tests (Path : String) is

   use System.Storage_Elements;
   use Rose.X509;
   use type Rose.X509.PEM.Status;

   Fedora : constant String :=
              "/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem";
   Debian : constant String := "/etc/ssl/certs/ca-certificates.crt";

   function Chosen return String
   is (if Path /= "" then Path
       elsif Ada.Directories.Exists (Fedora) then Fedora
       elsif Ada.Directories.Exists (Debian) then Debian
       else "");

   Name : constant String := Chosen;

begin
   if Name = "" then
      Ada.Text_IO.Put_Line ("SKIP root bundle: none found");
      return;
   end if;

   declare
      Before  : constant Natural := Checks.Failures;
      Text    : constant Storage_Array := Files.Read (Name);
      Begins  : constant Storage_Array :=
                  Files.Text ("-----BEGIN CERTIFICATE-----");
      Next    : Storage_Offset := Text'First;
      Into    : Storage_Array (1 .. 16_384);
      Last    : Storage_Offset;
      Result  : PEM.Status;
      Cert    : Certificate;
      Decoded : Status;
      Found   : Natural := 0;
      Blocks  : Natural := 0;
      Kinds   : array (Key_Kind) of Natural := (others => 0);
   begin
      for I in Text'First .. Text'Last - Begins'Length + 1 loop
         if Text (I .. I + Begins'Length - 1) = Begins then
            Blocks := Blocks + 1;
         end if;
      end loop;

      loop
         PEM.Next_Certificate (Text, Next, Into, Last, Result);
         exit when Result = PEM.End_Of_Text;
         Found := Found + 1;
         Checks.Check (Name & ": block" & Found'Image & ": "
                       & Result'Image,
                       Result = PEM.Found);
         if Result = PEM.Found then
            Decode (Into (1 .. Last), Cert, Decoded);
            Checks.Check (Name & ": certificate" & Found'Image & ": "
                          & Decoded'Image,
                          Decoded = Valid);
            if Decoded = Valid then
               Kinds (Cert.Public_Key) := Kinds (Cert.Public_Key) + 1;
            end if;
         end if;
      end loop;

      Checks.Check (Name & ": every block read", Found = Blocks);
      Checks.Report
        ("root bundle " & Name, Before, Found,
         "certificates:" & Kinds (RSA)'Image & " RSA,"
         & Kinds (EC_P256)'Image & " P-256," & Kinds (EC_P384)'Image
         & " P-384," & Kinds (Unknown)'Image & " other");
   end;
end Bundle_Tests;
