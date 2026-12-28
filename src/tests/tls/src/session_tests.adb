with Ada.Containers.Indefinite_Vectors;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.X25519;
with Rose.DER;
with Rose.TLS.Client;
with Rose.TLS.Hello;
with Rose.TLS.Key_Schedule;
with Rose.TLS.Records;
with Rose.TLS.Transcripts;
with Rose.X509.Paths;

with Checks;
with Vector_Files;

procedure Session_Tests (Directory : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;
   use all type Rose.X509.Paths.Failure;
   use type Rose.DER.Seconds;
   use type Rose.TLS.Client.Phase;

   package Client renames Rose.TLS.Client;

   package Line_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   Before   : constant Natural := Failures;
   Start    : constant Natural := Checks_Made;
   Sessions : Natural := 0;

   Capacity : constant := 65_536;

   Test_CA    : constant String := "test-ca.pem";
   Other_CA   : constant String := "rfc8448-anchor.pem";

   Day        : constant Rose.DER.Seconds := 86_400;
   Eleven_Years : constant Rose.DER.Seconds := 11 * 366 * Day;

   type Change is
     (None,
      ALPN_Changed,
      Extension_Not_Offered,
      Key_Share_In_Extensions,
      Duplicate_Extension,
      Server_Name_Data,
      No_Extensions,
      Certificate_Context,
      Empty_Certificate_List,
      Request_Context,
      Request_No_Algorithms,
      Request_Bad_Extensions,
      Entry_Extension,
      Entry_Bad_Extensions,
      Signature_Changed,
      Scheme_Changed,
      Finished_Changed,
      Message_After_Finished,
      Data_In_Handshake,
      CCS_After_Handshake,
      Key_Update_Value,
      Key_Update_Not_Alone);
   --  What Rewrite does to the server's flight: changes to its messages
   --  under its handshake keys, with its Finished made again to match, or
   --  a record after it under its application keys.

   function Bytes (Hex : String) return Storage_Array;
   --  The bytes Hex spells, indexed from 1.

   function Read_File (Path : String) return Storage_Array;

   function Load (Session : String) return Line_Vectors.Vector;
   --  The lines of the session file of Session, without comments.

   function Word
     (Line : String;
      Index : Positive)
      return String;
   --  The Index'th word of Line, or "" if it has fewer.

   function Header
     (Lines : Line_Vectors.Vector;
      Key   : String)
      return String;
   --  The second word of the first line whose first is Key.

   function Randomness_Of
     (Lines : Line_Vectors.Vector)
      return Client.Randomness;

   function Server_Bytes
     (Lines : Line_Vectors.Vector)
      return Storage_Array;
   --  All that the server sent.

   function Rewrite
     (Lines : Line_Vectors.Vector;
      What  : Change)
      return Storage_Array;
   --  The server's ServerHello and flight, with the change What, and a
   --  Finished that matches it: so that the client must find the change
   --  itself, and not only from a Finished that is wrong.

   procedure Replay
     (Name    : String;
      Session : String;
      Chunk   : Storage_Count := Max_Record_Length);
   --  Replay Session exactly, giving the client the server's bytes Chunk
   --  at a time: each record that the client gives to send, and the data
   --  it gives, must be the one recorded, and it must end as it did.

   procedure Close_Then_Bad (Session : String);
   --  Establish Session, close, and then give the client a record that
   --  doesn't open: it fails with bad_record_mac, which it can't send
   --  after its close_notify, and says so (#2344).

   procedure Control (Session : String);
   --  Rewrite Session's flight with no change: the client must take it,
   --  and answer with the Finished it recorded, so that what Refuse finds
   --  is the change's doing, not Rewrite's.

   procedure Refuse
     (Name    : String;
      Session : String;
      Alert   : Alert_Description;
      Reason  : Rose.X509.Paths.Failure := None;
      Anchors : String := Test_CA;
      Shift   : Rose.DER.Seconds := 0;
      What    : Change := None);
   --  Start Session with Anchors and its time moved by Shift, and give
   --  the client the server's bytes with the change What: it must fail,
   --  sending Alert, with its certificate refused for Reason.

   -----------
   -- Bytes --
   -----------

   function Bytes (Hex : String) return Storage_Array is
      Value  : constant Storage_Array := Vector_Files.From_Hex (Hex);
      Result : constant Storage_Array (1 .. Value'Length) := Value;
   begin
      return Result;
   end Bytes;

   --------------------
   -- Close_Then_Bad --
   --------------------

   procedure Close_Then_Bad (Session : String) is
      Lines      : constant Line_Vectors.Vector := Load (Session);
      Trusted    : aliased constant Storage_Array :=
                     Read_File (Directory & "/" & Test_CA);
      Item       : Client.Connection (Trusted'Access, Capacity);
      From       : constant Storage_Array := Rewrite (Lines, None);
      Bad        : constant Storage_Array :=
                     Storage_Array'(23, 3, 3, 0, 17)
                     & Storage_Array'(1 .. 17 => 0);
      Output     : Storage_Array (1 .. Client.Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
      Next       : Storage_Offset := From'First;
   begin
      Client.Start
        (Item, Header (Lines, "host"), Randomness_Of (Lines),
         Rose.DER.Seconds'Value (Header (Lines, "now")), True,
         Output, Last);
      while Next <= From'Last
        and then Client.Current_Phase (Item) = Client.Handshaking
      loop
         Client.Receive
           (Item, From (Next .. From'Last), Used, Output, Last,
            Plain, Plain_Last);
         Next := Next + Used;
      end loop;
      Check ("close then bad " & Session & ": established",
             Client.Current_Phase (Item) = Client.Established);
      if Client.Current_Phase (Item) /= Client.Established then
         return;
      end if;

      Client.Close (Item, Output, Last);
      Check ("close then bad " & Session & ": closed",
             Last > 0
             and then not Client.Can_Send (Item)
             and then Client.Can_Receive (Item));
      Client.Receive (Item, Bad, Used, Output, Last, Plain, Plain_Last);
      Check ("close then bad " & Session & ": failed",
             Client.Current_Phase (Item) = Client.Failed
             and then Client.Error (Item) = Bad_Record_MAC
             and then not Client.Error_Was_Sent (Item));
      Check ("close then bad " & Session & ": nothing sent", Last = 0);
      Sessions := Sessions + 1;
   end Close_Then_Bad;

   -------------
   -- Control --
   -------------

   procedure Control (Session : String) is
      Lines      : constant Line_Vectors.Vector := Load (Session);
      Trusted    : aliased constant Storage_Array :=
                     Read_File (Directory & "/" & Test_CA);
      Item       : Client.Connection (Trusted'Access, Capacity);
      From       : constant Storage_Array := Rewrite (Lines, None);
      Output     : Storage_Array (1 .. Client.Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
      Next       : Storage_Offset := From'First;
      Sent       : Storage_Array (1 .. Client.Max_Output_Length);
      Sent_Last  : Storage_Offset := 0;
      Finished   : Storage_Array (1 .. Client.Max_Output_Length);
      Found      : Natural := 0;
      Finished_Last : Storage_Offset := 0;
   begin
      Client.Start
        (Item, Header (Lines, "host"), Randomness_Of (Lines),
         Rose.DER.Seconds'Value (Header (Lines, "now")), True,
         Output, Last);
      while Next <= From'Last
        and then Client.Current_Phase (Item) = Client.Handshaking
      loop
         Client.Receive
           (Item, From (Next .. From'Last), Used, Output, Last,
            Plain, Plain_Last);
         Next := Next + Used;
         Sent (Sent_Last + 1 .. Sent_Last + Last) := Output (1 .. Last);
         Sent_Last := Sent_Last + Last;
      end loop;

      for Line of Lines loop
         if Word (Line, 1) = "client" then
            Found := Found + 1;
            if Found = 2 then
               declare
                  Data : constant Storage_Array := Bytes (Word (Line, 2));
               begin
                  Finished (1 .. Data'Length) := Data;
                  Finished_Last := Data'Length;
               end;
            end if;
         end if;
      end loop;

      Check ("control " & Session & ": established",
             Client.Current_Phase (Item) = Client.Established
             and then Next = From'Last + 1);
      Check ("control " & Session & ": finished",
             Sent (1 .. Sent_Last), Finished (1 .. Finished_Last));
      Sessions := Sessions + 1;
   end Control;

   ------------
   -- Header --
   ------------

   function Header
     (Lines : Line_Vectors.Vector;
      Key   : String)
      return String
   is
   begin
      for Line of Lines loop
         if Word (Line, 1) = Key then
            return Word (Line, 2);
         end if;
      end loop;
      raise Program_Error with "no " & Key;
   end Header;

   ----------
   -- Load --
   ----------

   function Load (Session : String) return Line_Vectors.Vector is
      File   : Ada.Text_IO.File_Type;
      Result : Line_Vectors.Vector;
   begin
      Ada.Text_IO.Open
        (File, Ada.Text_IO.In_File,
         Directory & "/session-" & Session & ".txt");
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (File);
         begin
            if Line'Length > 0 and then Line (Line'First) /= '#' then
               Result.Append (Line);
            end if;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      return Result;
   end Load;

   -------------------
   -- Randomness_Of --
   -------------------

   function Randomness_Of
     (Lines : Line_Vectors.Vector)
      return Client.Randomness
   is
   begin
      return (Client_Random => Bytes (Header (Lines, "random")),
              Private_Key   => Bytes (Header (Lines, "private")));
   end Randomness_Of;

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

   ------------
   -- Refuse --
   ------------

   procedure Refuse
     (Name    : String;
      Session : String;
      Alert   : Alert_Description;
      Reason  : Rose.X509.Paths.Failure := None;
      Anchors : String := Test_CA;
      Shift   : Rose.DER.Seconds := 0;
      What    : Change := None)
   is
      Lines      : constant Line_Vectors.Vector := Load (Session);
      Trusted    : aliased constant Storage_Array :=
                     Read_File (Directory & "/" & Anchors);
      Item       : Client.Connection (Trusted'Access, Capacity);
      From       : constant Storage_Array :=
                     (if What = None then Server_Bytes (Lines)
                      else Rewrite (Lines, What));
      Output     : Storage_Array (1 .. Client.Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Used       : Storage_Count;
      Next       : Storage_Offset := From'First;
      Sent_Last  : Storage_Offset := 0;
      Sent_Kind  : Storage_Element := 0;
   begin
      Client.Start
        (Item, Header (Lines, "host"), Randomness_Of (Lines),
         Rose.DER.Seconds'Value (Header (Lines, "now")) + Shift, True,
         Output, Last);

      while Next <= From'Last
        and then Client.Current_Phase (Item) in
          Client.Handshaking | Client.Established
      loop
         Client.Receive
           (Item, From (Next .. From'Last), Used, Output, Last,
            Plain, Plain_Last);
         Next := Next + Used;
         if Last >= Output'First then
            Sent_Last := Last;
            Sent_Kind := Output (1);
         end if;
      end loop;

      if Client.Current_Phase (Item) /= Client.Failed then
         Fail (Name & ": not failed");
         return;
      end if;

      Check (Name & ": alert"
             & Alert_Description'Image (Client.Error (Item)),
             Client.Error (Item) = Alert
             and then Client.Error_Was_Sent (Item));
      Check (Name & ": reason "
             & Rose.X509.Paths.Failure'Image
                 (Client.Certificate_Result (Item).Reason),
             Client.Certificate_Result (Item).Reason = Reason);
      Check (Name & ": alert sealed",
             Sent_Last = Records.Sealed_Length (2, 0)
             and then Sent_Kind
                        = Storage_Element (Application_Data_Content));
      Sessions := Sessions + 1;
   end Refuse;

   ------------
   -- Replay --
   ------------

   procedure Replay
     (Name    : String;
      Session : String;
      Chunk   : Storage_Count := Max_Record_Length)
   is
      Lines      : constant Line_Vectors.Vector := Load (Session);
      Trusted    : aliased constant Storage_Array :=
                     Read_File (Directory & "/" & Test_CA);
      Item       : Client.Connection (Trusted'Access, Capacity);
      Output     : Storage_Array (1 .. Client.Max_Output_Length);
      Plain      : Storage_Array (1 .. Max_Plaintext_Length);
      Last       : Storage_Offset;
      Plain_Last : Storage_Offset;
      Cursor     : Positive := Lines.First_Index;
      Good       : Boolean := True;

      procedure Expect
        (Kind : String;
         Data : Storage_Array);
      --  The next line must be Kind, with Data.

      procedure Feed (Data : Storage_Array);
      --  Give the client Data, as the server sent it.

      ------------
      -- Expect --
      ------------

      procedure Expect
        (Kind : String;
         Data : Storage_Array)
      is
         Where : constant String :=
                   Name & ": " & Kind & " at line" & Cursor'Image;
      begin
         if not Good then
            return;
         elsif Cursor > Lines.Last_Index
           or else Word (Lines (Cursor), 1) /= Kind
         then
            Fail (Where & ", not expected");
            Good := False;
         else
            Check (Where, Data, Bytes (Word (Lines (Cursor), 2)));
            Cursor := Cursor + 1;
         end if;
      end Expect;

      ----------
      -- Feed --
      ----------

      procedure Feed (Data : Storage_Array) is
         Next : Storage_Offset := Data'First;
         Used : Storage_Count;
      begin
         while Good
           and then Next <= Data'Last
           and then Client.Current_Phase (Item) in
             Client.Handshaking | Client.Established
           and then Client.Can_Receive (Item)
         loop
            Client.Receive
              (Item,
               Data (Next .. Storage_Offset'Min (Next + Chunk - 1,
                                                  Data'Last)),
               Used, Output, Last, Plain, Plain_Last);
            Next := Next + Used;
            if Last >= Output'First then
               Expect ("client", Output (1 .. Last));
            end if;
            if Plain_Last >= Plain'First then
               Expect ("plain", Plain (1 .. Plain_Last));
            end if;
         end loop;
      end Feed;

   begin
      while Good and then Cursor <= Lines.Last_Index loop
         declare
            Line : constant String := Lines (Cursor);
            Kind : constant String := Word (Line, 1);
         begin
            Cursor := Cursor + 1;
            if Kind = "host" or else Kind = "now"
              or else Kind = "random" or else Kind = "private"
            then
               null;
            elsif Kind = "start" then
               Client.Start
                 (Item, Header (Lines, "host"), Randomness_Of (Lines),
                  Rose.DER.Seconds'Value (Header (Lines, "now")), True,
                  Output, Last);
               Expect ("client", Output (1 .. Last));
            elsif Kind = "server" then
               Feed (Bytes (Word (Line, 2)));
            elsif Kind = "send" then
               declare
                  Data : constant Storage_Array := Bytes (Word (Line, 2));
                  Sent : Storage_Array (1 .. Client.Send_Length (Data'Length));
               begin
                  Client.Send (Item, Data, Sent, Last);
                  Expect ("client", Sent (1 .. Last));
               end;
            elsif Kind = "close" then
               Client.Close (Item, Output, Last);
               if Last >= Output'First then
                  Expect ("client", Output (1 .. Last));
               end if;
            elsif Kind = "end" then
               Check (Name & ": ends " & Word (Line, 2),
                      Client.Phase'Image (Client.Current_Phase (Item))
                      = Word (Line, 2));
            else
               Fail (Name & ": " & Kind & " at line"
                     & Natural'Image (Cursor - 1) & ", not expected");
               Good := False;
            end if;
         end;
      end loop;

      Check (Name & ": replayed", Good);
      Sessions := Sessions + 1;
   end Replay;

   -------------
   -- Rewrite --
   -------------

   function Rewrite
     (Lines : Line_Vectors.Vector;
      What  : Change)
      return Storage_Array
   is
      function U16 (Value : Storage_Count) return Storage_Array
      is ((Storage_Element (Value / 256), Storage_Element (Value mod 256)));

      function Extension (Kind : Storage_Count; Data : Storage_Array)
                          return Storage_Array
      is (U16 (Kind) & U16 (Data'Length) & Data);

      function Extensions_With (List : Storage_Array) return Storage_Array
      is (Storage_Array'(8, 0) & U16 (List'Length + 2) & U16 (List'Length)
          & List);
      --  An EncryptedExtensions with List.

      ALPN : constant Storage_Array :=
               Extension (16, Storage_Array'(0, 9, 8)
                              & Storage_Array'(104, 116, 116, 112, 47,
                                               49, 46, 49));
      --  http/1.1

      Hello_Record : constant Storage_Array :=
                       Bytes (Header (Lines, "client"));
      Hello        : constant Storage_Array :=
                       Hello_Record (6 .. Hello_Record'Last);
      Stream       : constant Storage_Array := Server_Bytes (Lines);
      Hello_Length : constant Storage_Count :=
                       Storage_Count (Stream (4)) * 256
                       + Storage_Count (Stream (5));
      Server_Hello : constant Storage_Array :=
                       Stream (6 .. 5 + Hello_Length);
      Reply        : Rose.TLS.Hello.Reply;
      Result       : Outcome;
      Shared       : Rose.Crypto.X25519.Point;
      Valid        : Boolean;
      Transcript   : Transcripts.Transcript;
      Again        : Transcripts.Transcript;
      Schedule     : Key_Schedule.Schedule;
      Opener       : Records.Protection;
      Sealer       : Records.Protection;
      Plain        : Storage_Array (1 .. Capacity);
      Plain_Last   : Storage_Offset := 0;
      Changed      : Storage_Array (1 .. Capacity);
      Changed_Last : Storage_Offset := 0;
      Into         : Storage_Array (1 .. 4 * Capacity);
      Into_Last    : Storage_Offset := 0;
      Next         : Storage_Offset := 6 + Hello_Length;
      Parsed       : Storage_Offset := 1;
      Done         : Boolean := False;

      procedure Seal (Kind : Content_Type; Content : Storage_Array);
      --  Add a record of Content under Sealer.

      procedure Add (Data : Storage_Array);
      --  Add Data to the changed flight, and its transcript Again.

      ---------
      -- Add --
      ---------

      procedure Add (Data : Storage_Array) is
      begin
         Changed (Changed_Last + 1 .. Changed_Last + Data'Length) := Data;
         Changed_Last := Changed_Last + Data'Length;
         Transcripts.Add (Again, Data);
      end Add;

      ----------
      -- Seal --
      ----------

      procedure Seal (Kind : Content_Type; Content : Storage_Array) is
         Length : constant Storage_Count :=
                    Records.Sealed_Length (Content'Length, 0);
      begin
         Records.Seal
           (Sealer, Kind, Content, 0,
            Into (Into_Last + 1 .. Into_Last + Length));
         Into_Last := Into_Last + Length;
      end Seal;

   begin
      Rose.TLS.Hello.Read_Server_Hello
        (Server_Hello, False, AES_128_GCM_SHA256, Reply, Result);
      if Result.Failed or else Reply.Is_Retry then
         raise Program_Error with "not a ServerHello";
      end if;

      declare
         Suite  : constant Cipher_Suite := Reply.Suite;
         Length : constant Storage_Count := Hash_Length (Suite);
         Hash   : Storage_Array (1 .. Length);
         Client_Secret, Server_Secret : Storage_Array (1 .. Length);
      begin
         Rose.Crypto.X25519.Shared_Secret
           (Randomness_Of (Lines).Private_Key, Reply.Key_Share,
            Shared, Valid);
         Transcripts.Start (Transcript);
         Transcripts.Add (Transcript, Hello);
         Transcripts.Choose (Transcript, Hash_Of (Suite));
         Transcripts.Add (Transcript, Server_Hello);
         Again := Transcript;
         Transcripts.Current (Transcript, Hash);
         Key_Schedule.Start (Schedule, Suite);
         Key_Schedule.Add_Shared_Secret (Schedule, Shared);
         Key_Schedule.Handshake_Traffic_Secrets
           (Schedule, Hash, Client_Secret, Server_Secret);
         Records.Start (Opener, Suite, Server_Secret);

         --  Open the flight, to its Finished.

         while not Done loop
            declare
               Size     : constant Storage_Count :=
                            Storage_Count (Stream (Next + 3)) * 256
                            + Storage_Count (Stream (Next + 4));
               Fragment : Storage_Array :=
                            Stream (Next + 5 .. Next + 4 + Size);
               Kind     : Content_Type;
               Inner    : Storage_Count;
            begin

               --  openssl sends a ChangeCipherSpec, which is left out.

               if Stream (Next)
                 /= Storage_Element (Change_Cipher_Spec_Content)
               then
                  Records.Open
                    (Opener, Stream (Next .. Next + 4), Fragment, Kind,
                     Inner, Result);
                  if Result.Failed or else Kind /= Handshake_Content then
                     raise Program_Error with "flight doesn't open";
                  end if;
                  Plain (Plain_Last + 1 .. Plain_Last + Inner) :=
                    Fragment (Fragment'First .. Fragment'First + Inner - 1);
                  Plain_Last := Plain_Last + Inner;
               end if;
               Next := Next + 5 + Size;
            end;

            --  Change each whole message.

            while not Done and then Plain_Last - Parsed + 1 >= 4 loop
               declare
                  Size    : constant Storage_Count :=
                              Storage_Count (Plain (Parsed + 2)) * 256
                              + Storage_Count (Plain (Parsed + 3));
                  Message : Storage_Array :=
                              Plain (Parsed .. Parsed + 3 + Size);
                  Kind    : constant Handshake_Type :=
                              Handshake_Type (Message (Message'First));
               begin
                  exit when Parsed + 3 + Size > Plain_Last;
                  Transcripts.Add (Transcript, Message);
                  Parsed := Parsed + 4 + Size;
                  Done := Kind = Finished;

                  if Kind = Encrypted_Extensions then
                     case What is
                        when ALPN_Changed =>

                           --  http/1.1 becomes http/1.0.

                           for I in Message'First .. Message'Last - 7 loop
                              if Message (I .. I + 7)
                                = ALPN (ALPN'Last - 7 .. ALPN'Last)
                              then
                                 Message (I + 7) := 48;
                              end if;
                           end loop;
                           Add (Message);
                        when Extension_Not_Offered =>
                           Add (Extensions_With
                                  (Extension (16#15#, (1 .. 0 => 0))));
                        when Key_Share_In_Extensions =>
                           Add (Extensions_With
                                  (Extension (51, (0, 29, 0, 0))));
                        when Duplicate_Extension =>
                           Add (Extensions_With (ALPN & ALPN));
                        when Server_Name_Data =>
                           Add (Extensions_With (Extension (0, (1 => 0))));
                        when No_Extensions =>
                           null;
                        when others =>
                           Add (Message);
                     end case;
                  elsif Kind = Certificate then
                     case What is
                        when Certificate_Context =>
                           Message (Message'First + 4) := 1;
                           Add (Message);
                        when Empty_Certificate_List =>
                           Add ((11, 0, 0, 4, 0, 0, 0, 0));
                        when Entry_Extension | Entry_Bad_Extensions =>

                           --  An extension first in the first entry's
                           --  list: padding (21), which Rose doesn't
                           --  offer, or one whose length runs past the
                           --  list (#2344). The message's, the list's and
                           --  the entry's lengths grow by four.

                           declare
                              F       : constant Storage_Offset :=
                                          Message'First;
                              Cert    : constant Storage_Count :=
                                          Storage_Count (Message (F + 8))
                                          * 65_536
                                          + Storage_Count (Message (F + 9))
                                          * 256
                                          + Storage_Count (Message (F + 10));
                              At_List : constant Storage_Offset :=
                                          F + 11 + Cert;
                              Added   : constant Storage_Array (1 .. 4) :=
                                          (0, 21, 0,
                                           (if What = Entry_Extension
                                            then 0 else 5));
                              Changed : Storage_Array :=
                                          Message (F .. At_List + 1) & Added
                                          & Message (At_List + 2
                                                       .. Message'Last);

                              procedure Grow
                                (First : Storage_Offset;
                                 Width : Storage_Count);
                              --  Add four to the Width-byte length at
                              --  First.

                              procedure Grow
                                (First : Storage_Offset;
                                 Width : Storage_Count)
                              is
                                 Value : Storage_Count := 0;
                              begin
                                 for I in 0 .. Width - 1 loop
                                    Value := Value * 256
                                      + Storage_Count (Changed (First + I));
                                 end loop;
                                 Value := Value + 4;
                                 for I in reverse 0 .. Width - 1 loop
                                    Changed (First + I) :=
                                      Storage_Element (Value mod 256);
                                    Value := Value / 256;
                                 end loop;
                              end Grow;

                           begin
                              Grow (F + 1, 3);
                              Grow (F + 5, 3);
                              Grow (At_List, 2);
                              Add (Changed);
                           end;
                        when others =>
                           Add (Message);
                     end case;
                  elsif Kind = Certificate_Request
                    and then What = Request_No_Algorithms
                  then

                     --  No extensions at all, so no signature_algorithms.

                     Add ((13, 0, 0, 3, 0, 0, 0));
                  elsif Kind = Certificate_Request
                    and then What = Request_Bad_Extensions
                  then

                     --  signature_algorithms, whose length runs past the
                     --  list.

                     Add ((13, 0, 0, 7, 0, 0, 4, 0, 13, 0, 9));
                  elsif Kind = Certificate_Request
                    and then What = Request_Context
                  then
                     Add (Storage_Array'(13, 0, 0, Storage_Element (Size + 1))
                          & Storage_Array'(1, 0)
                          & Message (Message'First + 5 .. Message'Last));
                  elsif Kind = Certificate_Verify then
                     case What is
                        when Signature_Changed =>
                           Message (Message'Last) :=
                             Message (Message'Last) xor 1;
                        when Scheme_Changed =>
                           Message (Message'First + 4 .. Message'First + 5)
                             := (if Message (Message'First + 4) = 8
                                 then (4, 3) else (8, 4));
                        when others =>
                           null;
                     end case;
                     Add (Message);
                  elsif Kind = Finished then
                     declare
                        Key : Storage_Array (1 .. Length);
                     begin
                        Transcripts.Current (Again, Hash);
                        Key_Schedule.Finished_Key
                          (Hash_Of (Suite), Server_Secret, Key);
                        Key_Schedule.Verify_Data
                          (Hash_Of (Suite), Key, Hash,
                           Message (Message'First + 4 .. Message'Last));
                     end;
                     if What = Finished_Changed then
                        Message (Message'Last) :=
                          Message (Message'Last) xor 1;
                     end if;
                     Add (Message);
                     if What = Message_After_Finished then
                        Add ((4, 0, 0, 0));
                     end if;
                  else
                     Add (Message);
                  end if;
               end;
            end loop;
         end loop;

         --  The ServerHello, and the changed flight under the same keys.

         Into (1 .. Server_Hello'Length + 5) :=
           Stream (1 .. 5 + Hello_Length);
         Into_Last := Server_Hello'Length + 5;
         Records.Start (Sealer, Suite, Server_Secret);
         if What = Data_In_Handshake then
            Seal (Application_Data_Content, (1, 2, 3));
         end if;
         declare
            From : Storage_Offset := 1;
         begin
            while From <= Changed_Last loop
               declare
                  Upto : constant Storage_Offset :=
                           Storage_Offset'Min
                             (Changed_Last, From + Max_Plaintext_Length - 1);
               begin
                  Seal (Handshake_Content, Changed (From .. Upto));
                  From := Upto + 1;
               end;
            end loop;
         end;

         if What = CCS_After_Handshake then
            Into (Into_Last + 1 .. Into_Last + 6) := (20, 3, 3, 0, 1, 1);
            Into_Last := Into_Last + 6;
         end if;

         --  A KeyUpdate after it, under the server's application keys.

         if What in Key_Update_Value | Key_Update_Not_Alone then
            Transcripts.Current (Transcript, Hash);
            Key_Schedule.Derive_Master_Secret (Schedule);
            Key_Schedule.Application_Traffic_Secrets
              (Schedule, Hash, Client_Secret, Server_Secret);
            Records.Start (Sealer, Suite, Server_Secret);
            if What = Key_Update_Value then
               Seal (Handshake_Content, (24, 0, 0, 1, 2));
            else
               Seal (Handshake_Content, (24, 0, 0, 1, 0, 4, 0, 0, 0));
            end if;
         end if;
      end;

      return Into (1 .. Into_Last);
   end Rewrite;

   ------------------
   -- Server_Bytes --
   ------------------

   function Server_Bytes
     (Lines : Line_Vectors.Vector)
      return Storage_Array
   is
      Result : Storage_Array (1 .. 4 * Capacity);
      Last   : Storage_Offset := 0;
   begin
      for Line of Lines loop
         if Word (Line, 1) = "server" then
            declare
               Data : constant Storage_Array := Bytes (Word (Line, 2));
            begin
               Result (Last + 1 .. Last + Data'Length) := Data;
               Last := Last + Data'Length;
            end;
         end if;
      end loop;
      return Result (1 .. Last);
   end Server_Bytes;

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
         while First <= Line'Last and then Line (First) = ' ' loop
            First := First + 1;
         end loop;
         declare
            Last : constant Natural :=
                     Ada.Strings.Fixed.Index (Line (First .. Line'Last), " ");
            Stop : constant Natural :=
                     (if Last = 0 then Line'Last else Last - 1);
         begin
            if First > Line'Last then
               return "";
            elsif I = Index then
               return Line (First .. Stop);
            end if;
            First := Stop + 1;
         end;
      end loop;
      return "";
   end Word;

begin
   Replay ("p256 chacha20", "p256-chacha");
   Replay ("p256 chacha20 in pieces", "p256-chacha", Chunk => 100);
   Replay ("p256 aes-128", "p256-aes128");
   Replay ("p384 aes-256", "p384-aes256");
   Replay ("rsa-pss sha-256, intermediate", "rsa-pss256");
   Replay ("rsa-pss sha-384", "rsa-pss384");
   Replay ("rsa-pss sha-512", "rsa-pss512");
   Replay ("retry", "retry");
   Replay ("retry byte by byte", "retry", Chunk => 1);
   Replay ("certificate request", "request");
   Replay ("key update", "key-update");

   Control ("p256-aes128");
   Control ("rsa-pss256");

   Refuse ("unknown ca", "p256-aes128", Unknown_CA, Unknown_Issuer,
           Anchors => Other_CA);
   Refuse ("unknown ca, intermediate", "rsa-pss256", Unknown_CA,
           Unknown_Issuer, Anchors => Other_CA);
   Refuse ("unknown ca after retry", "retry", Unknown_CA, Unknown_Issuer,
           Anchors => Other_CA);
   Refuse ("expired", "p256-aes128", Certificate_Expired, Expired,
           Shift => Eleven_Years);
   Refuse ("not yet valid", "p384-aes256", Certificate_Expired,
           Not_Yet_Valid, Shift => -Day);

   Refuse ("alpn changed", "p256-aes128", Illegal_Parameter,
           What => ALPN_Changed);
   Refuse ("extension not offered", "p256-aes128", Unsupported_Extension,
           What => Extension_Not_Offered);
   Refuse ("key share in extensions", "p256-aes128", Illegal_Parameter,
           What => Key_Share_In_Extensions);
   Refuse ("duplicate extension", "p256-aes128", Illegal_Parameter,
           What => Duplicate_Extension);
   Refuse ("server name with data", "p256-aes128", Decode_Error,
           What => Server_Name_Data);
   Refuse ("no encrypted extensions", "p256-aes128", Unexpected_Message,
           What => No_Extensions);
   Refuse ("certificate context", "p256-aes128", Illegal_Parameter,
           What => Certificate_Context);
   Refuse ("empty certificate list", "p256-aes128", Decode_Error,
           What => Empty_Certificate_List);
   Refuse ("request context", "request", Illegal_Parameter,
           What => Request_Context);
   Refuse ("request without signature_algorithms", "request",
           Missing_Extension, What => Request_No_Algorithms);
   Refuse ("request extensions malformed", "request", Decode_Error,
           What => Request_Bad_Extensions);
   Refuse ("certificate entry extension", "p256-aes128",
           Unsupported_Extension, What => Entry_Extension);
   Refuse ("certificate entry extensions malformed", "p256-aes128",
           Decode_Error, What => Entry_Bad_Extensions);
   Refuse ("ecdsa signature changed", "p256-aes128", Decrypt_Error,
           What => Signature_Changed);
   Refuse ("rsa signature changed", "rsa-pss256", Decrypt_Error,
           What => Signature_Changed);
   Refuse ("scheme not for ecdsa key", "p256-aes128", Illegal_Parameter,
           What => Scheme_Changed);
   Refuse ("scheme not for rsa key", "rsa-pss256", Illegal_Parameter,
           What => Scheme_Changed);
   Refuse ("finished changed", "p256-chacha", Decrypt_Error,
           What => Finished_Changed);
   Refuse ("message after finished", "p256-aes128", Unexpected_Message,
           What => Message_After_Finished);
   Refuse ("data in handshake", "p256-aes128", Unexpected_Message,
           What => Data_In_Handshake);
   Refuse ("change cipher spec after handshake", "p256-aes128",
           Unexpected_Message, What => CCS_After_Handshake);
   Refuse ("key update value", "p384-aes256", Illegal_Parameter,
           What => Key_Update_Value);
   Refuse ("key update not alone", "p256-aes128", Unexpected_Message,
           What => Key_Update_Not_Alone);

   Close_Then_Bad ("p256-aes128");

   Report ("sessions", Before, Sessions,
           "sessions in " & Directory);
   if Checks_Made = Start then
      Fail ("sessions: no checks");
   end if;
end Session_Tests;
