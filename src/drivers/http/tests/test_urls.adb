with Ada.Command_Line;
with Ada.Text_IO;

with Http.URLs;                  use Http.URLs;

procedure Test_URLs is

   --  The tests of http's URL parsing (#1382), run on the host. Each
   --  check is reported, and the exit status is 1 if any failed.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   procedure Good
     (Reference  : String;
      Host_Text  : String;
      Field_Text : String;
      Port       : Natural;
      Target     : String);
   --  Check that Reference parses, with these parts.

   procedure Bad (Reference : String; Failure : Failure_Kind);
   --  Check that Reference is refused, for Failure.

   ---------
   -- Bad --
   ---------

   procedure Bad (Reference : String; Failure : Failure_Kind) is
      Item : constant URL := Parse (Reference);
   begin
      Check ("'" & Reference & "' is refused: " & Image (Failure),
             Item.Failure = Failure);
   end Bad;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if Ok then
         Ada.Text_IO.Put_Line ("PASS: " & Name);
      else
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   ----------
   -- Good --
   ----------

   procedure Good
     (Reference  : String;
      Host_Text  : String;
      Field_Text : String;
      Port       : Natural;
      Target     : String)
   is
      Item : constant URL := Parse (Reference);
   begin
      if Item.Failure /= None then
         Check ("'" & Reference & "' parses (" & Image (Item.Failure) & ")",
                False);
         return;
      end if;

      Check ("'" & Reference & "' has host '" & Host_Text & "'",
             Host (Reference, Item) = Host_Text);
      Check ("'" & Reference & "' has Host field '" & Field_Text & "'",
             Host_Field (Reference, Item) = Field_Text);
      Check ("'" & Reference & "' has port" & Natural'Image (Port),
             Item.Port = Port);
      Check ("'" & Reference & "' has target '" & Target & "'",
             Http.URLs.Target (Reference, Item) = Target);
   end Good;

begin
   Good ("http://example.org/notes", "example.org", "example.org", 80,
         "/notes");
   Good ("http://example.org", "example.org", "example.org", 80, "/");
   Good ("HTTP://Example.ORG/A", "Example.ORG", "Example.ORG", 80, "/A");
   Good ("http://10.0.2.100:8080/a/b?c=d", "10.0.2.100",
         "10.0.2.100:8080", 8080, "/a/b?c=d");
   Good ("http://10.0.2.100:80/x", "10.0.2.100", "10.0.2.100", 80, "/x");
   Good ("http://host:/x", "host", "host", 80, "/x");
   Good ("http://host?q", "host", "host", 80, "/?q");
   Good ("http://host/page#part", "host", "host", 80, "/page");
   Good ("http://host#part", "host", "host", 80, "/");
   Good ("http://my-host.example/", "my-host.example", "my-host.example",
         80, "/");

   --  A reference that doesn't start at 1, as a slice of a command line
   --  would.

   declare
      Line : constant String := "copy http://host:81/f .";
   begin
      Good (Line (6 .. 21), "host", "host:81", 81, "/f");
   end;

   Bad ("https://example.org/", Not_Http);
   Bad ("ftp://example.org/", Not_Http);
   Bad ("http:/example.org/", Not_Http);
   Bad ("http:", Not_Http);
   Bad ("http://user@example.org/", Has_User_Info);
   Bad ("http://user:password@example.org/", Has_User_Info);
   Bad ("http:///notes", Bad_Host);
   Bad ("http://", Bad_Host);
   Bad ("http://:80/", Bad_Host);
   Bad ("http://[::1]/", Bad_Host);
   Bad ("http://exa_mple.org/", Bad_Host);
   Bad ("http://host:0/", Bad_Port);
   Bad ("http://host:65536/", Bad_Port);
   Bad ("http://host:123456/", Bad_Port);
   Bad ("http://host:8o/", Bad_Port);
   Bad ("http://host/a b", Bad_Path);
   Bad ("http://host/a" & Character'Val (9), Bad_Path);
   Check ("'http://host:65535/' parses",
          Parse ("http://host:65535/").Port = 65_535);

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_URLs;
