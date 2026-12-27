with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.DER;
with Rose.TLS.Client;

with Http.Secure;
with Vector_Files;

procedure Test_Https is

   --  The tests of http_reader's TLS (#1865), run on the host: the
   --  sessions with openssl s_server that src/tests/tls/record.py
   --  recorded (#1864), in the directory that the argument names, given
   --  to Http.Secure through a channel that plays the server's side, and
   --  the messages it fails with. Each check is reported, and the exit
   --  status is 1 if any failed. A second argument names the root bundle
   --  that the install puts in the library, src/drivers/http/library/
   --  roots.pem by default.

   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use System.Storage_Elements;
   use type Rose.DER.Seconds;

   Directory : constant String :=
                 (if Ada.Command_Line.Argument_Count = 0
                  then "../../../tests/tls/vectors"
                  else Ada.Command_Line.Argument (1));

   Roots_Path : constant String :=
                  (if Ada.Command_Line.Argument_Count < 2
                   then "../../../drivers/http/library/roots.pem"
                   else Ada.Command_Line.Argument (2));

   Year         : constant Rose.DER.Seconds := 366 * 86_400;
   Max_Bytes    : constant := 65_536;

   Small_Stack  : constant := 128 * 1_024;
   --  Half of a Rose process's stack, which is 256 KiB (Stack_Size in
   --  src/servers/elf/src/elf-loader.adb): the rest is for the frames
   --  above Http.Secure.Start in http_reader (#2339).

   Failures : Natural := 0;
   Checks   : Natural := 0;

   type Byte_Buffer is
      record
         Data : Stream_Element_Array (1 .. Max_Bytes) := (others => 0);
         Last : Stream_Element_Offset := 0;
      end record;

   type Recording is
      record
         Host    : Unbounded_String;
         Now     : Rose.DER.Seconds := 0;
         Random  : Rose.TLS.Client.Randomness;
         Request : Byte_Buffer;
         Server  : aliased Byte_Buffer;
         Client  : Byte_Buffer;
         --  What the client sent before the program closed it.
         Closing : Byte_Buffer;
         --  What it sent when the program closed it.
         Plain   : Byte_Buffer;
         Closed  : Boolean := False;
         --  The server sent close_notify.
      end record;

   type Replay_Channel is new Http.Secure.Channel with
      record
         Input   : access constant Byte_Buffer;
         Next    : Stream_Element_Offset := 1;
         Chunk   : Stream_Element_Count := Max_Bytes;
         Written : Byte_Buffer;
      end record;
   --  A channel that gives Input, Chunk bytes at most at a time, and
   --  keeps what is written to it.

   overriding procedure Read
     (Item   : in out Replay_Channel;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Write
     (Item : in out Replay_Channel;
      Data : Stream_Element_Array);

   procedure Add
     (To   : in out Byte_Buffer;
      Data : Stream_Element_Array);

   procedure Check (Name : String; Ok : Boolean);

   function Load (Session : String) return Recording;
   --  The session file of Session.

   function Read_File (Path : String) return Storage_Array;

   function Same (Left, Right : Byte_Buffer) return Boolean
   is (Left.Data (1 .. Left.Last) = Right.Data (1 .. Right.Last));

   procedure Replay
     (Name    : String;
      Session : String;
      Chunk   : Stream_Element_Count := Max_Bytes);
   --  Start a session as recorded, send its request and read to the end:
   --  what it sends, and the data, must be what was recorded.

   procedure Refused
     (Name    : String;
      Session : String;
      Message : String;
      Anchors : String := "test-ca.pem";
      Shift   : Rose.DER.Seconds := 0;
      Trusted : Boolean := True;
      Host    : String := "";
      Cut     : Stream_Element_Count := 0;
      Flip    : Stream_Element_Offset := 0;
      Alert   : Boolean := True);
   --  Start a session with Anchors, its time moved by Shift, Host instead
   --  of its own if not empty, the server's bytes cut to Cut if not zero,
   --  and the byte Flip changed if not zero: the start must fail with
   --  Message, and the last thing sent must be an alert, protected, if
   --  Alert.

   procedure Test_Bundle_On_Small_Stack;
   --  Replay rsa-pss256, whose path has an intermediate, with the root
   --  bundle and then the test anchor as the anchors, in a task with a
   --  stack of Small_Stack bytes. The bundle is bigger than that stack,
   --  so neither it nor anything that grows with it, or with the path,
   --  may be on the stack (#2339). As in http_reader, the session, the
   --  channel and the anchors are on the heap.

   procedure Test_Names;
   procedure Test_Server_Alert;

   function Word
     (Line  : String;
      Index : Positive)
      return String;

   ---------
   -- Add --
   ---------

   procedure Add
     (To   : in out Byte_Buffer;
      Data : Stream_Element_Array)
   is
   begin
      To.Data (To.Last + 1 .. To.Last + Data'Length) := Data;
      To.Last := To.Last + Data'Length;
   end Add;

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
   -- Load --
   ----------

   function Load (Session : String) return Recording is
      File    : Ada.Text_IO.File_Type;
      Result  : Recording;
      Closing : Boolean := False;

      function Bytes (Hex : String) return Stream_Element_Array;

      -----------
      -- Bytes --
      -----------

      function Bytes (Hex : String) return Stream_Element_Array is
         Value  : constant Storage_Array := Vector_Files.From_Hex (Hex);
         Result : Stream_Element_Array (1 .. Value'Length);
      begin
         for I in Result'Range loop
            Result (I) :=
              Stream_Element (Value (Value'First + Storage_Offset (I) - 1));
         end loop;
         return Result;
      end Bytes;

   begin
      Ada.Text_IO.Open
        (File, Ada.Text_IO.In_File,
         Directory & "/session-" & Session & ".txt");
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (File);
            Kind : constant String := Word (Line, 1);
            Text : constant String := Word (Line, 2);
         begin
            if Kind = "host" then
               Result.Host := To_Unbounded_String (Text);
            elsif Kind = "now" then
               Result.Now := Rose.DER.Seconds'Value (Text);
            elsif Kind = "random" then
               Result.Random.Client_Random := Vector_Files.From_Hex (Text);
            elsif Kind = "private" then
               Result.Random.Private_Key := Vector_Files.From_Hex (Text);
            elsif Kind = "send" then
               Add (Result.Request, Bytes (Text));
            elsif Kind = "server" then
               Add (Result.Server, Bytes (Text));
            elsif Kind = "plain" then
               Add (Result.Plain, Bytes (Text));
            elsif Kind = "close" then
               Closing := True;
            elsif Kind = "client" then
               if Closing then
                  Add (Result.Closing, Bytes (Text));
               else
                  Add (Result.Client, Bytes (Text));
               end if;
            elsif Kind = "end" then
               Result.Closed := Text = "CLOSED";
            end if;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      return Result;
   end Load;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Replay_Channel;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Count : constant Stream_Element_Count :=
                Stream_Element_Count'Min
                  (Stream_Element_Count'Min (Buffer'Length, Item.Chunk),
                   Item.Input.Last - Item.Next + 1);
   begin
      Buffer := (others => 0);
      Buffer (Buffer'First .. Buffer'First + Count - 1) :=
        Item.Input.Data (Item.Next .. Item.Next + Count - 1);
      Item.Next := Item.Next + Count;
      Last := Buffer'First + Count - 1;
   end Read;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return Storage_Array is
      use Ada.Streams.Stream_IO;
      Size   : constant Storage_Count :=
                 Storage_Count (Ada.Directories.Size (Path));
      File   : File_Type;
      Result : Storage_Array (1 .. Size);
   begin
      Open (File, In_File, Path);
      Storage_Array'Read (Stream (File), Result);
      Close (File);
      return Result;
   end Read_File;

   -------------
   -- Refused --
   -------------

   procedure Refused
     (Name    : String;
      Session : String;
      Message : String;
      Anchors : String := "test-ca.pem";
      Shift   : Rose.DER.Seconds := 0;
      Trusted : Boolean := True;
      Host    : String := "";
      Cut     : Stream_Element_Count := 0;
      Flip    : Stream_Element_Offset := 0;
      Alert   : Boolean := True)
   is
      Sealed  : constant := 24;
      --  A protected alert: its header, two bytes, its type and a tag.
      Item    : Recording := Load (Session);
      Channel : aliased Replay_Channel;
      Secure  : Http.Secure.Session;
   begin
      if Cut > 0 then
         Item.Server.Last := Cut;
      end if;
      if Flip > 0 then
         Item.Server.Data (Flip) := Item.Server.Data (Flip) xor 1;
      end if;
      Channel.Input := Item.Server'Unchecked_Access;

      Secure.Start
        (Over    => Channel'Access,
         Host    => (if Host = "" then To_String (Item.Host) else Host),
         Anchors => Read_File (Directory & "/" & Anchors),
         Random  => Item.Random,
         Now     => Item.Now + Shift,
         Trusted => Trusted);
      Check (Name & ": refused", False);
   exception
      when E : Http.Secure.TLS_Error =>
         Check (Name & ": " & Ada.Exceptions.Exception_Message (E),
                Ada.Exceptions.Exception_Message (E) = Message);
         if Alert then
            Check (Name & ": alert sent",
                   Channel.Written.Last > Sealed
                   and then Channel.Written.Data
                              (Channel.Written.Last - Sealed + 1 ..
                               Channel.Written.Last - Sealed + 5)
                            = (23, 3, 3, 0, 19));
         end if;
   end Refused;

   ------------
   -- Replay --
   ------------

   procedure Replay
     (Name    : String;
      Session : String;
      Chunk   : Stream_Element_Count := Max_Bytes)
   is
      Item    : constant Recording := Load (Session);
      Channel : aliased Replay_Channel;
      Secure  : Http.Secure.Session;
      Plain   : Byte_Buffer;
      Buffer  : Stream_Element_Array (1 .. 1_000);
      Last    : Stream_Element_Offset;
      Cut     : Unbounded_String;
   begin
      Channel.Input := Item.Server'Unchecked_Access;
      Channel.Chunk := Chunk;
      Secure.Start
        (Over    => Channel'Access,
         Host    => To_String (Item.Host),
         Anchors => Read_File (Directory & "/test-ca.pem"),
         Random  => Item.Random,
         Now     => Item.Now,
         Trusted => True);
      Secure.Write (Item.Request.Data (1 .. Item.Request.Last));

      begin
         loop
            Secure.Read (Buffer, Last);
            exit when Last < Buffer'First;
            Add (Plain, Buffer (1 .. Last));
         end loop;
      exception
         when E : Http.Secure.TLS_Error =>
            Cut := To_Unbounded_String (Ada.Exceptions.Exception_Message (E));
      end;

      Check (Name & ": data", Same (Plain, Item.Plain));

      if Item.Closed then
         Check (Name & ": ends with close_notify", Cut = "");
         Secure.Close;
         declare
            Expected : Byte_Buffer := Item.Client;
         begin
            Add (Expected, Item.Closing.Data (1 .. Item.Closing.Last));
            Check (Name & ": sent", Same (Channel.Written, Expected));
         end;
      else
         Check (Name & ": cut short, " & To_String (Cut),
                Cut = "the connection ended without TLS's close_notify");
         Check (Name & ": sent", Same (Channel.Written, Item.Client));
      end if;
   exception
      when E : others =>
         Check (Name & ": " & Ada.Exceptions.Exception_Information (E),
                False);
   end Replay;

   --------------------------------
   -- Test_Bundle_On_Small_Stack --
   --------------------------------

   procedure Test_Bundle_On_Small_Stack is
      type Recording_Access is access Recording;
      type Channel_Access is access Replay_Channel;
      type Session_Access is access Http.Secure.Session;
      type Bytes_Access is access Storage_Array;
      type Buffer_Access is access Byte_Buffer;

      Item    : constant Recording_Access :=
                  new Recording'(Load ("rsa-pss256"));
      Roots   : constant Storage_Array := Read_File (Roots_Path);
      Bundle  : constant Bytes_Access :=
                  new Storage_Array'
                    (Roots & Read_File (Directory & "/test-ca.pem"));
      Channel : constant Channel_Access := new Replay_Channel;
      Secure  : constant Session_Access := new Http.Secure.Session;
      Plain   : constant Buffer_Access := new Byte_Buffer;
      Failure : Unbounded_String;
   begin
      Check ("small stack: the bundle is bigger than the stack",
             Roots'Length > Small_Stack);
      Channel.Input := Item.Server'Unchecked_Access;

      declare
         task Runner with Storage_Size => Small_Stack;

         task body Runner is
            Buffer : Stream_Element_Array (1 .. 1_000);
            Last   : Stream_Element_Offset;
         begin
            Secure.Start
              (Over    => Channel,
               Host    => To_String (Item.Host),
               Anchors => Bundle.all,
               Random  => Item.Random,
               Now     => Item.Now,
               Trusted => True);
            Secure.Write (Item.Request.Data (1 .. Item.Request.Last));
            loop
               Secure.Read (Buffer, Last);
               exit when Last < Buffer'First;
               Add (Plain.all, Buffer (1 .. Last));
            end loop;
            Secure.Close;
         exception
            when E : others =>
               Failure :=
                 To_Unbounded_String
                   (Ada.Exceptions.Exception_Name (E) & ": "
                    & Ada.Exceptions.Exception_Message (E));
         end Runner;
      begin
         null;
      end;

      Check ("small stack: " & (if Failure = "" then "no error"
                                else To_String (Failure)),
             Failure = "");
      Check ("small stack: data", Same (Plain.all, Item.Plain));
   end Test_Bundle_On_Small_Stack;

   ----------------
   -- Test_Names --
   ----------------

   procedure Test_Names is
      use Http.Secure;
   begin
      Check ("server name: port",
             Server_Name ("server.test:8443") = "server.test");
      Check ("server name: no port",
             Server_Name ("server.test") = "server.test");
      Check ("is name", Is_Name ("server.test"));
      Check ("is name: digits in labels", Is_Name ("1.2.3.example"));
      Check ("is name: not an address", not Is_Name ("10.0.2.100"));
      Check ("is name: not empty", not Is_Name (""));
   end Test_Names;

   -----------------------
   -- Test_Server_Alert --
   -----------------------

   procedure Test_Server_Alert is
      Refusal : aliased Byte_Buffer;
      Channel : aliased Replay_Channel;
      Secure  : Http.Secure.Session;
      Random  : constant Rose.TLS.Client.Randomness :=
                  (Client_Random => (others => 1),
                   Private_Key   => (others => 2));
   begin
      Add (Refusal, (21, 3, 3, 0, 2, 2, 40));
      Channel.Input := Refusal'Unchecked_Access;
      Secure.Start
        (Over    => Channel'Access,
         Host    => "server.test",
         Anchors => Read_File (Directory & "/test-ca.pem"),
         Random  => Random,
         Now     => 0,
         Trusted => True);
      Check ("server alert: refused", False);
   exception
      when E : Http.Secure.TLS_Error =>
         Check ("server alert: " & Ada.Exceptions.Exception_Message (E),
                Ada.Exceptions.Exception_Message (E)
                = "the server ended TLS with alert 40");
   end Test_Server_Alert;

   ----------
   -- Word --
   ----------

   function Word
     (Line  : String;
      Index : Positive)
      return String
   is
      First : Positive := Line'First;
   begin
      for I in 1 .. Index loop
         declare
            Space : constant Natural :=
                      Ada.Strings.Fixed.Index (Line (First .. Line'Last), " ");
            Last  : constant Natural :=
                      (if Space = 0 then Line'Last else Space - 1);
         begin
            if I = Index then
               return Line (First .. Last);
            elsif Space = 0 then
               return "";
            end if;
            First := Space + 1;
         end;
      end loop;
      return "";
   end Word;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item : in out Replay_Channel;
      Data : Stream_Element_Array)
   is
   begin
      Add (Item.Written, Data);
   end Write;

begin
   Test_Names;
   Replay ("p256 chacha20", "p256-chacha");
   Replay ("p256 aes-128 in pieces", "p256-aes128", Chunk => 7);
   Replay ("rsa-pss, intermediate", "rsa-pss256");
   Replay ("retry", "retry");
   Replay ("certificate request", "request");
   Replay ("key update, no close_notify", "key-update");

   Refused ("expired", "p256-aes128", "the certificate has expired",
            Shift => 11 * Year);
   Refused ("not yet valid", "p256-aes128",
            "the certificate isn't valid yet", Shift => -86_400);
   Refused ("unknown issuer", "rsa-pss256",
            "the certificate's issuer isn't trusted",
            Anchors => "rfc8448-anchor.pem");
   Refused ("untrusted clock", "p256-aes128",
            "the clock isn't trusted, so certificates can't be checked",
            Trusted => False);
   Refused ("address", "p256-aes128",
            "https needs a host name, not 10.0.2.100", Host => "10.0.2.100",
            Alert => False);
   Refused ("cut short", "p256-aes128",
            "the connection closed during the TLS handshake", Cut => 300,
            Alert => False);
   Refused ("changed record", "p256-aes128",
            "the server's TLS was wrong (alert 20 sent)", Flip => 200);
   Test_Server_Alert;
   Test_Bundle_On_Small_Stack;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 or else Checks = 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Https;
