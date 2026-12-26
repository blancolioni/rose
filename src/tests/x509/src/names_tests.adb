with Rose.X509.Names;

with Checks;
with Files;

procedure Names_Tests is

   use Rose.X509.Names;

   Before : constant Natural := Checks.Failures;
   Start  : constant Natural := Checks.Checks_Made;

   procedure Host_Check (Host : String; Valid : Boolean);

   procedure Name_Check (Name : String; Host : String; Matches : Boolean);

   ----------------
   -- Host_Check --
   ----------------

   procedure Host_Check (Host : String; Valid : Boolean) is
   begin
      Checks.Check ("host """ & Host & """ valid: " & Valid'Image,
                    Is_Valid_Host (Host) = Valid);
   end Host_Check;

   ----------------
   -- Name_Check --
   ----------------

   procedure Name_Check (Name : String; Host : String; Matches : Boolean) is
   begin
      Checks.Check ("name " & Name & " for """ & Host & """: "
                    & Matches'Image,
                    Matches_Name (Files.Text (Name), Host) = Matches);
   end Name_Check;

   Long_Label : constant String (1 .. 63) := (others => 'a');
   Long_Host  : constant String :=
                  Long_Label & "." & Long_Label & "." & Long_Label & "."
                  & Long_Label (1 .. 61);

begin
   Host_Check ("example.org", True);
   Host_Check ("example.org.", True);
   Host_Check ("a-b.c9.example", True);
   Host_Check ("localhost", True);
   Host_Check ("", False);
   Host_Check (".", False);
   Host_Check ("example..org", False);
   Host_Check (".example.org", False);
   Host_Check ("example.org..", False);
   Host_Check ("exa_mple.org", False);
   Host_Check ("*.example.org", False);
   Host_Check ("192.0.2.1", False);
   Host_Check ("example.123", False);
   Host_Check ("2001:db8::1", False);
   Host_Check (Long_Label & ".org", True);
   Host_Check (Long_Label & "a.org", False);
   Host_Check (Long_Host, True);
   Host_Check (Long_Host & "a", False);

   Name_Check ("example.org", "example.org", True);
   Name_Check ("example.org", "EXAMPLE.org.", True);
   Name_Check ("Example.ORG", "example.org", True);
   Name_Check ("example.org", "www.example.org", False);
   Name_Check ("www.example.org", "example.org", False);
   Name_Check ("example.org.", "example.org", False);
   Name_Check ("", "example.org", False);
   Name_Check ("*.example.org", "www.example.org", True);
   Name_Check ("*.example.org", "WWW.EXAMPLE.ORG.", True);
   Name_Check ("*.example.org", "example.org", False);
   Name_Check ("*.example.org", "a.b.example.org", False);
   Name_Check ("*.example.org", ".example.org", False);
   Name_Check ("*.org", "example.org", False);
   Name_Check ("*", "example", False);
   Name_Check ("*.", "example.", False);
   Name_Check ("f*.example.org", "foo.example.org", False);
   Name_Check ("*o.example.org", "foo.example.org", False);
   Name_Check ("*.*.example.org", "a.b.example.org", False);
   Name_Check ("www.*.org", "www.example.org", False);
   Name_Check ("192.0.2.1", "192.0.2.1", False);

   Checks.Report ("host names", Before, Checks.Checks_Made - Start,
                  "checks");
end Names_Tests;
