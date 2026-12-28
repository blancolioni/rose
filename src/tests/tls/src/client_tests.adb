with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.DER;
with Rose.TLS.Alerts;
with Rose.TLS.Client;
with Rose.TLS.Records;
with Rose.X509.Paths;

with Checks;
with Vector_Files;

procedure Client_Tests (Directory : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Rose.TLS.Client;
   use Checks;
   use Vector_Files;
   use all type Rose.X509.Paths.Failure;

   Before : constant Natural := Failures;
   Start  : constant Natural := Checks_Made;

   RFC_Path   : constant String := Directory & "/rfc8448.txt";
   RFC_Anchor : constant String := Directory & "/rfc8448-anchor.pem";

   Year_2020 : constant Rose.DER.Seconds := 1_577_836_800;
   Year_2027 : constant Rose.DER.Seconds := 1_798_761_600;

   Capacity : constant := 65_536;

   RFC_Private_Key : constant String :=
                       "49af42ba7f7994852d713ef2784bcbca"
                       & "a7911de26adc5642cb634540e7ea5005";
   --  The client's X25519 private key in section 3.

   procedure Big_Plain_Record;
   --  A plain handshake record of more than 2^14 bytes fails the
   --  connection with record_overflow (#2344).

   procedure Close_In_Handshake;
   --  Closing after the ServerHello ends the handshake: close_notify
   --  under the handshake keys, and nothing more (#2344).

   procedure Long_Host;
   --  A host of 253 characters and a dot is started as the same name
   --  without the dot (#2344).

   function Bytes (Hex : String) return Storage_Array
     renames From_Hex;

   function Read_File (Path : String) return Storage_Array;
   --  The bytes of the file Path, indexed from 1.

   function Vector
     (Path      : String;
      Key_1     : String;
      Key_2     : String;
      Key_3     : String;
      Field_No  : Positive;
      Index     : Positive := 1)
      return Storage_Array;
   --  Field Field_No of the Index'th line of the vectors file Path whose
   --  first fields are Key_1, Key_2 and Key_3, or only the first two if
   --  Key_3 is empty: indexed from 1.

   procedure RFC_Replay
     (Name     : String;
      Now      : Rose.DER.Seconds;
      Trusted  : Boolean;
      Alert    : Alert_Description;
      Reason   : Rose.X509.Paths.Failure;
      Chunk    : Storage_Count := Max_Record_Length;
      With_CCS : Boolean := False);
   --  Replay RFC 8448's section 3 against a connection to "server", feeding
   --  the server's records Chunk bytes at a time, with a ChangeCipherSpec
   --  between them if With_CCS. Its certificate is refused for Reason,
   --  with the alert Alert, which must be sealed with RFC 8448's client
   --  handshake traffic secret.

   procedure Server_Alert;
   --  A plain alert from the server before its ServerHello fails the
   --  connection, with nothing to send.

   procedure More_After_Hello;
   --  A message after the ServerHello in its record fails the connection
   --  with unexpected_message, plain, as the keys change after it.

   procedure Plain_After_Keys;
   --  A plain handshake record after the ServerHello, even one with the
   --  right message, fails the connection with unexpected_message, sealed.

   procedure Zero_Share;
   --  A server key share whose shared secret is zero fails the connection
   --  with illegal_parameter, plain.

   ----------------------
   -- Big_Plain_Record --
   ----------------------

   procedure Big_Plain_Record is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Big        : constant Storage_Array :=
                     Storage_Array'(22, 3, 3, 16#40#, 1)
                     & Storage_Array'(1 .. 2 ** 14 + 1 => 0);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Big, Used, Output, Last, Plain, Plain_Last);
      Check ("big plain record: taken", Used = Big'Length);
      Check ("big plain record: failed",
             Current_Phase (Item) = Failed
             and then Error (Item) = Record_Overflow
             and then Error_Was_Sent (Item));
      Check ("big plain record: plain alert", Output (1 .. Last),
             (21, 3, 3, 0, 2, 2, 22));
   end Big_Plain_Record;

   ------------------------
   -- Close_In_Handshake --
   ------------------------

   procedure Close_In_Handshake is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Hello_Rec  : constant Storage_Array :=
                     Vector (RFC_Path, "record", "server", "handshake", 5);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Hello_Rec, Used, Output, Last, Plain, Plain_Last);
      Close (Item, Output, Last);
      Check ("close in handshake: close_notify sealed",
             Last = Records.Sealed_Length (Alerts.Alert_Length, 0)
             and then Output (1) = Storage_Element (Application_Data_Content));
      Check ("close in handshake: ended",
             Current_Phase (Item) = Failed
             and then Error (Item) = Close_Notify
             and then Error_Was_Sent (Item)
             and then not Can_Send (Item)
             and then not Can_Receive (Item));
   end Close_In_Handshake;

   ---------------
   -- Long_Host --
   ---------------

   procedure Long_Host is
      Name    : constant String :=
                  (1 .. 63 => 'a') & "." & (1 .. 63 => 'b') & "."
                  & (1 .. 63 => 'c') & "." & (1 .. 61 => 'd');
      Anchors : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Dotted  : Connection (Anchors'Access, Capacity);
      Undotted : Connection (Anchors'Access, Capacity);
      Random  : constant Randomness :=
                  (Client_Random => (others => 7),
                   Private_Key   => Bytes (RFC_Private_Key));
      Output  : Storage_Array (1 .. Max_Output_Length);
      Last    : Storage_Offset;
      Expect  : Storage_Array (1 .. Max_Output_Length);
      Expect_Last : Storage_Offset;
   begin
      Check ("long host: 253 characters", Name'Length = 253);
      Rose.TLS.Client.Start
        (Undotted, Name, Random, Year_2020, True, Expect, Expect_Last);
      Rose.TLS.Client.Start
        (Dotted, Name & ".", Random, Year_2020, True, Output, Last);
      Check ("long host: started", Current_Phase (Dotted) = Handshaking);
      Check ("long host: same ClientHello", Output (1 .. Last),
             Expect (1 .. Expect_Last));
   end Long_Host;

   ----------------------
   -- More_After_Hello --
   ----------------------

   procedure More_After_Hello is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Server     : constant Storage_Array :=
                     Vector (RFC_Path, "message", "server", "ServerHello", 4);
      Both       : constant Storage_Array :=
                     Storage_Array'(22, 3, 3, 0, Server'Length + 4)
                     & Server & Storage_Array'(4, 0, 0, 0);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Both, Used, Output, Last, Plain, Plain_Last);
      Check ("more after hello: failed",
             Current_Phase (Item) = Failed
             and then Error (Item) = Unexpected_Message
             and then Error_Was_Sent (Item));
      Check ("more after hello: plain alert", Output (1 .. Last),
             (21, 3, 3, 0, 2, 2, 10));
   end More_After_Hello;

   ----------------------
   -- Plain_After_Keys --
   ----------------------

   procedure Plain_After_Keys is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Hello_Rec  : constant Storage_Array :=
                     Vector (RFC_Path, "record", "server", "handshake", 5);
      Extensions : constant Storage_Array :=
                     Vector (RFC_Path, "message", "server",
                             "EncryptedExtensions", 4);
      Plain_Rec  : constant Storage_Array :=
                     Storage_Array'(22, 3, 3, 0, Extensions'Length)
                     & Extensions;
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Hello_Rec, Used, Output, Last, Plain, Plain_Last);
      Check ("plain after keys: ServerHello taken",
             Current_Phase (Item) = Handshaking and then Last = 0);
      Receive (Item, Plain_Rec, Used, Output, Last, Plain, Plain_Last);
      Check ("plain after keys: failed",
             Current_Phase (Item) = Failed
             and then Error (Item) = Unexpected_Message
             and then Error_Was_Sent (Item));
      Check ("plain after keys: alert sealed",
             Last = Records.Sealed_Length (Alerts.Alert_Length, 0)
             and then Output (1) = Storage_Element (Application_Data_Content));
   end Plain_After_Keys;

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

   ----------------
   -- RFC_Replay --
   ----------------

   procedure RFC_Replay
     (Name     : String;
      Now      : Rose.DER.Seconds;
      Trusted  : Boolean;
      Alert    : Alert_Description;
      Reason   : Rose.X509.Paths.Failure;
      Chunk    : Storage_Count := Max_Record_Length;
      With_CCS : Boolean := False)
   is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      CCS        : constant Storage_Array (1 .. 6) :=
                     (20, 3, 3, 0, 1, 1);
      Flight     : constant Storage_Array :=
                     Vector (RFC_Path, "record", "server", "handshake", 5, 1)
                     & (if With_CCS then CCS else (1 .. 0 => 0))
                     & Vector (RFC_Path, "record", "server", "handshake", 5,
                               2);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
      Next       : Storage_Offset := Flight'First;
      Sent       : Storage_Array (1 .. Max_Output_Length);
      Sent_Last  : Storage_Offset := 0;
      Plain_Seen : Boolean := False;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Now, Trusted, Hello, Output, Last);
      Check (Name & ": ClientHello record", Output (1 .. Last),
             Vector (RFC_Path, "record", "client", "handshake", 5));

      while Next <= Flight'Last
        and then Current_Phase (Item) = Handshaking
      loop
         Receive
           (Item,
            Flight (Next .. Storage_Offset'Min (Next + Chunk - 1,
                                                 Flight'Last)),
            Used, Output, Last, Plain, Plain_Last);
         Next := Next + Used;
         if Last >= Output'First then
            Sent (Sent_Last + 1 .. Sent_Last + Last) := Output (1 .. Last);
            Sent_Last := Sent_Last + Last;
         end if;
         Plain_Seen := Plain_Seen or else Plain_Last >= Plain'First;
      end loop;

      Check (Name & ": all taken", Next = Flight'Last + 1);
      Check (Name & ": no data", not Plain_Seen);
      Check (Name & ": failed", Current_Phase (Item) = Failed);
      if Current_Phase (Item) = Failed then
         Check (Name & ": alert", Error (Item) = Alert);
         Check (Name & ": alert sent", Error_Was_Sent (Item));
      end if;
      Check (Name & ": reason",
             Certificate_Result (Item).Reason = Reason
             and then Certificate_Result (Item).Position
                        = (if Reason = Untrusted_Clock then 0 else 1));

      --  The alert, under the client's handshake keys.

      if Sent_Last /= Records.Sealed_Length (Alerts.Alert_Length, 0) then
         Fail (Name & ": alert record length");
         return;
      end if;

      declare
         Keys     : Records.Protection;
         Fragment : Storage_Array := Sent (6 .. Sent_Last);
         Kind     : Content_Type;
         Length   : Storage_Count;
         Result   : Outcome;
      begin
         Records.Start
           (Keys, AES_128_GCM_SHA256,
            Vector (RFC_Path, "derive", "c_hs_traffic", "", 6));
         Records.Open
           (Keys, Sent (1 .. 5), Fragment, Kind, Length, Result);
         Check (Name & ": alert opens", Result, Success);
         if not Result.Failed then
            Check (Name & ": alert record",
                   Kind = Alert_Content
                   and then Length = Alerts.Alert_Length);
            Check (Name & ": alert bytes",
                   Fragment (Fragment'First
                             .. Fragment'First + Alerts.Alert_Length - 1),
                   Alerts.Encode (Alert));
         end if;
      end;
   end RFC_Replay;

   ------------------
   -- Server_Alert --
   ------------------

   procedure Server_Alert is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Refusal    : constant Storage_Array (1 .. 7) :=
                     (21, 3, 3, 0, 2, 2, 40);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Refusal, Used, Output, Last, Plain, Plain_Last);
      Check ("server alert: taken", Used = Refusal'Length);
      Check ("server alert: failed",
             Current_Phase (Item) = Failed
             and then Error (Item) = Handshake_Failure
             and then not Error_Was_Sent (Item)
             and then not Can_Send (Item)
             and then not Can_Receive (Item));
      Check ("server alert: nothing to send", Last = 0);
   end Server_Alert;

   ------------
   -- Vector --
   ------------

   function Vector
     (Path      : String;
      Key_1     : String;
      Key_2     : String;
      Key_3     : String;
      Field_No  : Positive;
      Index     : Positive := 1)
      return Storage_Array
   is
      File  : Ada.Text_IO.File_Type;
      Found : Natural := 0;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line   : constant String := Ada.Text_IO.Get_Line (File);
            Fields : Field_Array;
            Count  : Natural;

            function Text (I : Positive) return String
            is (Line (Fields (I).First .. Fields (I).Last));

         begin
            if Line'Length > 0 and then Line (Line'First) /= '#' then
               Split (Line, Fields, Count);
               if Count >= Field_No
                 and then Text (1) = Key_1
                 and then Text (2) = Key_2
                 and then (Key_3 = "" or else Text (3) = Key_3)
               then
                  Found := Found + 1;
                  if Found = Index then
                     Ada.Text_IO.Close (File);
                     declare
                        Value  : constant Storage_Array :=
                                   Bytes (Text (Field_No));
                        Result : constant Storage_Array
                                   (1 .. Value'Length) := Value;
                     begin
                        return Result;
                     end;
                  end if;
               end if;
            end if;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      raise Program_Error with Path & ": no " & Key_1 & " " & Key_2;
   end Vector;

   ----------------
   -- Zero_Share --
   ----------------

   procedure Zero_Share is
      Anchors    : aliased constant Storage_Array := Read_File (RFC_Anchor);
      Item       : Connection (Anchors'Access, Capacity);
      Hello      : constant Storage_Array :=
                     Vector (RFC_Path, "message", "client", "ClientHello", 4);
      Server     : Storage_Array :=
                     Vector (RFC_Path, "record", "server", "handshake", 5);
      Output     : Storage_Array (1 .. Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
   begin

      --  The share is the 32 bytes before supported_versions.

      Server (Server'Last - 6 - 31 .. Server'Last - 6) := (others => 0);
      Start_From_Hello
        (Item, "server",
         (Client_Random => Hello (7 .. 38),
          Private_Key   => Bytes (RFC_Private_Key)),
         Year_2020, True, Hello, Output, Last);
      Receive (Item, Server, Used, Output, Last, Plain, Plain_Last);
      Check ("zero share: failed",
             Current_Phase (Item) = Failed
             and then Error (Item) = Illegal_Parameter
             and then Error_Was_Sent (Item));
      Check ("zero share: plain alert", Output (1 .. Last),
             (21, 3, 3, 0, 2, 2, 47));
   end Zero_Share;

begin
   RFC_Replay ("rfc8448", Year_2020, True, Bad_Certificate, Name_Mismatch);
   RFC_Replay ("rfc8448 in pieces", Year_2020, True,
               Bad_Certificate, Name_Mismatch, Chunk => 7);
   RFC_Replay ("rfc8448 with ccs", Year_2020, True,
               Bad_Certificate, Name_Mismatch, With_CCS => True);
   RFC_Replay ("rfc8448 expired", Year_2027, True,
               Certificate_Expired, Expired);
   RFC_Replay ("rfc8448 guessed clock", Year_2020, False,
               Certificate_Unknown, Untrusted_Clock);
   Server_Alert;
   More_After_Hello;
   Plain_After_Keys;
   Zero_Share;
   Big_Plain_Record;
   Close_In_Handshake;
   Long_Host;

   Report ("client", Before, Checks_Made - Start, "checks");
end Client_Tests;
