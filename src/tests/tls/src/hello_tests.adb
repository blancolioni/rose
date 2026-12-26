with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.X25519;
with Rose.TLS.Hello;

with Checks;
with Vector_Files;

procedure Hello_Tests (Directory : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Rose.TLS.Hello;
   use Checks;
   use Vector_Files;

   Before : constant Natural := Failures;
   Start  : constant Natural := Checks_Made;

   function Bytes (Hex : String) return Storage_Array
     renames From_Hex;

   function Message (Path, Side, Name : String; Index : Positive := 1)
                     return Storage_Array;
   --  The Index'th message Name of Side in the vectors file Path.

   function Server_Hello_Of
     (Random     : Storage_Array;
      Extensions : Storage_Array;
      Session    : Storage_Array := (1 .. 0 => 0);
      Suite      : Storage_Array := (16#13#, 16#01#);
      Method     : Storage_Element := 0)
      return Storage_Array;
   --  A ServerHello with these fields, header and all.

   function Extension (Kind : Natural; Data : Storage_Array)
                       return Storage_Array;

   function U16 (Value : Natural) return Storage_Array
   is ((Storage_Element (Value / 256), Storage_Element (Value mod 256)));

   procedure Read_Check
     (Name     : String;
      Data     : Storage_Array;
      Expected : Outcome;
      Retried  : Boolean := False;
      Suite    : Cipher_Suite := AES_128_GCM_SHA256);
   --  Read_Server_Hello of Data gives Expected.

   ---------------
   -- Extension --
   ---------------

   function Extension (Kind : Natural; Data : Storage_Array)
                       return Storage_Array
   is (U16 (Kind) & U16 (Data'Length) & Data);

   -------------
   -- Message --
   -------------

   function Message (Path, Side, Name : String; Index : Positive := 1)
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
            if Line'Length = 0 or else Line (Line'First) = '#' then
               Count := 0;
            else
               Split (Line, Fields, Count);
            end if;
            if Count = 4 and then Text (1) = "message"
              and then Text (2) = Side and then Text (3) = Name
            then
               Found := Found + 1;
               if Found = Index then
                  Ada.Text_IO.Close (File);
                  return From_Hex (Text (4));
               end if;
            end if;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      raise Constraint_Error with Path & ": no " & Side & " " & Name;
   end Message;

   ----------------
   -- Read_Check --
   ----------------

   procedure Read_Check
     (Name     : String;
      Data     : Storage_Array;
      Expected : Outcome;
      Retried  : Boolean := False;
      Suite    : Cipher_Suite := AES_128_GCM_SHA256)
   is
      Item   : Reply;
      Result : Outcome;
   begin
      Read_Server_Hello (Data, Retried, Suite, Item, Result);
      Check ("hello " & Name, Result, Expected);
   end Read_Check;

   ---------------------
   -- Server_Hello_Of --
   ---------------------

   function Server_Hello_Of
     (Random     : Storage_Array;
      Extensions : Storage_Array;
      Session    : Storage_Array := (1 .. 0 => 0);
      Suite      : Storage_Array := (16#13#, 16#01#);
      Method     : Storage_Element := 0)
      return Storage_Array
   is
      Fields : constant Storage_Array :=
                 (16#03#, 16#03#) & Random
                 & Storage_Element (Session'Length) & Session
                 & Suite & Method
                 & (if Extensions'Length = 0 then (1 .. 0 => 0)
                    else U16 (Extensions'Length) & Extensions);
      Result : constant Storage_Array (1 .. Fields'Length + 4) :=
                 (2, 0) & U16 (Fields'Length) & Fields;
   begin
      return Result;
   end Server_Hello_Of;

   Ordinary : constant Storage_Array (1 .. 32) := (others => 16#5A#);
   Retry    : constant Storage_Array :=
                Bytes ("cf21ad74e59a6111be1d8c021e65b891"
                       & "c2a211167abb8c5e079e09e2c8a8339c");
   Share    : constant Storage_Array (1 .. 32) := (others => 16#77#);

   Versions : constant Storage_Array := Extension (43, (16#03#, 16#04#));
   Key      : constant Storage_Array :=
                Extension (51, (16#00#, 16#1D#, 16#00#, 16#20#) & Share);
   Cookie   : constant Storage_Array :=
                Extension (44, (16#00#, 16#03#, 16#C0#, 16#0C#, 16#1E#));

   Good  : constant Storage_Array :=
             Server_Hello_Of (Ordinary, Versions & Key);
   Retry_Hello : constant Storage_Array :=
                   Server_Hello_Of (Retry, Versions & Cookie);

begin

   --  The ClientHello, against hello_ref's bytes from RFC 8446.

   declare
      Random : Random_Bytes;
      Public : Rose.Crypto.X25519.Point;
   begin
      for I in Random'Range loop
         Random (I) := Storage_Element (I - 1);
         Public (I) := Storage_Element (16#40# + I - 1);
      end loop;

      declare
         Expected : constant Storage_Array :=
                      Bytes ("010000b50303000102030405060708090a0b0c0d0e0f"
                             & "101112131415161718191a1b1c1d1e1f0000061303"
                             & "130113020100008600000014001200000f7777772e"
                             & "6578616d706c652e6f7267000a00040002001d000d"
                             & "000c000a04030503080408050806003200120010"
                             & "040305030804080508060401050106010010000b"
                             & "000908687474702f312e31002b00030203040033"
                             & "00260024001d0020404142434445464748494a4b"
                             & "4c4d4e4f505152535455565758595a5b5c5d5e5f");
         Plain    : Storage_Array
                      (1 .. Client_Hello_Length ("www.example.org", 0));
         Dotted   : Storage_Array
                      (101 .. 100 + Client_Hello_Length
                                      ("www.example.org.", 0));
      begin
         Put_Client_Hello
           ("www.example.org", Random, Public, (1 .. 0 => 0), Plain);
         Check ("client-hello", Plain, Expected);
         Put_Client_Hello
           ("www.example.org.", Random, Public, (1 .. 0 => 0), Dotted);
         Check ("client-hello-trailing-dot", Dotted, Expected);
      end;

      declare
         Expected : constant Storage_Array :=
                      Bytes ("010000b40303000102030405060708090a0b0c0d0e0f"
                             & "101112131415161718191a1b1c1d1e1f0000061303"
                             & "1301130201000085000000080006000003612e62"
                             & "000a00040002001d000d000c000a040305030804"
                             & "08050806003200120010040305030804080508060"
                             & "401050106010010000b000908687474702f312e31"
                             & "002b0003020304003300260024001d0020404142"
                             & "434445464748494a4b4c4d4e4f50515253545556"
                             & "5758595a5b5c5d5e5f002c00070005ababababab");
         Result   : Storage_Array (1 .. Client_Hello_Length ("a.b", 5));
      begin
         Put_Client_Hello
           ("a.b", Random, Public, (1 .. 5 => 16#AB#), Result);
         Check ("client-hello-cookie", Result, Expected);
      end;
   end;

   Check ("client-hello-hosts",
          Is_Valid_Host ("rose-os.org")
          and then not Is_Valid_Host ("192.0.2.1")
          and then not Is_Valid_Host ("")
          and then not Is_Valid_Host ("*.example.org"));

   --  RFC 8448's ServerHello, and the HelloRetryRequest of its section 5,
   --  which asks for P-256.

   declare
      Item   : Reply;
      Result : Outcome;
      Server : constant Storage_Array :=
                 Message (Directory & "/rfc8448.txt", "server",
                          "ServerHello");
      Retry_8448 : constant Storage_Array :=
                     Message (Directory & "/rfc8448-5.txt", "server",
                              "ServerHello");
   begin
      Read_Server_Hello (Server, False, AES_128_GCM_SHA256, Item, Result);
      Check ("hello rfc8448", Result, Success);
      Check ("hello rfc8448 reply",
             not Item.Is_Retry and then Item.Suite = AES_128_GCM_SHA256);
      Check ("hello rfc8448 share", Item.Key_Share,
             Bytes ("c9828876112095fe66762bdbf7c672e1"
                    & "56d6cc253b833df1dd69b1b04e751f0f"));
      Read_Check ("rfc8448-5 retry for P-256", Retry_8448,
                  Failure (Illegal_Parameter));
      Read_Check ("rfc8448-5 second retry", Retry_8448,
                  Failure (Unexpected_Message), Retried => True);
   end;

   --  Made ones.

   declare
      Item   : Reply;
      Result : Outcome;
   begin
      Read_Server_Hello (Good, False, AES_128_GCM_SHA256, Item, Result);
      Check ("hello good", Result, Success);
      Check ("hello good reply",
             not Item.Is_Retry and then Item.Suite = AES_128_GCM_SHA256);
      Check ("hello good share", Item.Key_Share, Share);

      Read_Server_Hello
        (Server_Hello_Of (Ordinary, Key & Versions, Suite => (19, 3)),
         False, AES_128_GCM_SHA256, Item, Result);
      Check ("hello chacha", Result, Success);
      Check ("hello chacha suite",
             Item.Suite = ChaCha20_Poly1305_SHA256);

      Read_Server_Hello
        (Retry_Hello, False, AES_128_GCM_SHA256, Item, Result);
      Check ("hello retry", Result, Success);
      Check ("hello retry reply",
             Item.Is_Retry and then Item.Suite = AES_128_GCM_SHA256);
      Check ("hello retry cookie",
             Retry_Hello (Item.Cookie_From .. Item.Cookie_To),
             (16#C0#, 16#0C#, 16#1E#));

      Read_Server_Hello
        (Good, True, AES_128_GCM_SHA256, Item, Result);
      Check ("hello after retry", Result, Success);
   end;

   --  The version.

   Read_Check ("tls 1.2 without extensions",
               Server_Hello_Of (Ordinary, (1 .. 0 => 0)),
               Failure (Protocol_Version));
   Read_Check ("tls 1.2 with key share",
               Server_Hello_Of (Ordinary, Key),
               Failure (Protocol_Version));
   Read_Check ("tls 1.2 with renegotiation_info",
               Server_Hello_Of (Ordinary, Extension (16#FF01#, (1 => 0))),
               Failure (Protocol_Version));
   Read_Check ("downgrade to 1.2",
               Server_Hello_Of
                 (Ordinary (1 .. 24) & Bytes ("444f574e47524401"),
                  (1 .. 0 => 0)),
               Failure (Illegal_Parameter));
   Read_Check ("downgrade to 1.1",
               Server_Hello_Of
                 (Ordinary (1 .. 24) & Bytes ("444f574e47524400"),
                  (1 .. 0 => 0)),
               Failure (Illegal_Parameter));
   Read_Check ("not quite a downgrade",
               Server_Hello_Of
                 (Ordinary (1 .. 24) & Bytes ("444f574e47524402"),
                  (1 .. 0 => 0)),
               Failure (Protocol_Version));
   Read_Check ("version 1.2 in supported_versions",
               Server_Hello_Of
                 (Ordinary, Extension (43, (16#03#, 16#03#)) & Key),
               Failure (Illegal_Parameter));
   Read_Check ("supported_versions too long",
               Server_Hello_Of
                 (Ordinary, Extension (43, (2, 16#03#, 16#04#)) & Key),
               Failure (Decode_Error));
   Read_Check ("retry of tls 1.2",
               Server_Hello_Of (Retry, Cookie),
               Failure (Protocol_Version));

   --  The fields.

   Read_Check ("session echoed",
               Server_Hello_Of (Ordinary, Versions & Key,
                                Session => (1 .. 32 => 9)),
               Failure (Illegal_Parameter));
   Read_Check ("suite TLS_AES_128_CCM_SHA256",
               Server_Hello_Of (Ordinary, Versions & Key,
                                Suite => (16#13#, 16#04#)),
               Failure (Illegal_Parameter));
   Read_Check ("suite of TLS 1.2",
               Server_Hello_Of (Ordinary, Versions & Key,
                                Suite => (16#00#, 16#2F#)),
               Failure (Illegal_Parameter));
   Read_Check ("compression",
               Server_Hello_Of (Ordinary, Versions & Key, Method => 1),
               Failure (Illegal_Parameter));
   Read_Check ("suite changed after retry",
               Server_Hello_Of (Ordinary, Versions & Key,
                                Suite => (16#13#, 16#02#)),
               Failure (Illegal_Parameter), Retried => True);

   --  The extensions.

   Read_Check ("unoffered extension",
               Server_Hello_Of
                 (Ordinary, Versions & Key & Extension (16#FF01#, (1 => 0))),
               Failure (Unsupported_Extension));
   Read_Check ("pre_shared_key not offered",
               Server_Hello_Of
                 (Ordinary, Versions & Key & Extension (41, (0, 0))),
               Failure (Unsupported_Extension));
   Read_Check ("server_name in ServerHello",
               Server_Hello_Of
                 (Ordinary, Versions & Key & Extension (0, (1 .. 0 => 0))),
               Failure (Illegal_Parameter));
   Read_Check ("ALPN in ServerHello",
               Server_Hello_Of
                 (Ordinary,
                  Versions & Key
                  & Extension (16, Bytes ("000908687474702f312e31"))),
               Failure (Illegal_Parameter));
   Read_Check ("cookie in ServerHello",
               Server_Hello_Of (Ordinary, Versions & Key & Cookie),
               Failure (Illegal_Parameter));
   Read_Check ("two supported_versions",
               Server_Hello_Of (Ordinary, Versions & Key & Versions),
               Failure (Illegal_Parameter));
   Read_Check ("two key shares",
               Server_Hello_Of (Ordinary, Versions & Key & Key),
               Failure (Illegal_Parameter));
   Read_Check ("no key share",
               Server_Hello_Of (Ordinary, Versions),
               Failure (Missing_Extension));
   Read_Check ("P-256 key share",
               Server_Hello_Of
                 (Ordinary,
                  Versions
                  & Extension (51, (16#00#, 16#17#, 16#00#, 16#20#)
                                   & Share)),
               Failure (Illegal_Parameter));
   Read_Check ("short X25519 key",
               Server_Hello_Of
                 (Ordinary,
                  Versions
                  & Extension (51, (16#00#, 16#1D#, 16#00#, 16#1F#)
                                   & Share (1 .. 31))),
               Failure (Illegal_Parameter));
   Read_Check ("key share length wrong",
               Server_Hello_Of
                 (Ordinary,
                  Versions
                  & Extension (51, (16#00#, 16#1D#, 16#00#, 16#21#)
                                   & Share)),
               Failure (Decode_Error));

   --  HelloRetryRequests.

   Read_Check ("retry without cookie",
               Server_Hello_Of (Retry, Versions),
               Failure (Illegal_Parameter));
   Read_Check ("retry for X25519",
               Server_Hello_Of
                 (Retry, Versions & Extension (51, (16#00#, 16#1D#))),
               Failure (Illegal_Parameter));
   Read_Check ("retry for X25519 with a cookie",
               Server_Hello_Of
                 (Retry,
                  Versions & Extension (51, (16#00#, 16#1D#)) & Cookie),
               Failure (Illegal_Parameter));
   Read_Check ("retry key share too long",
               Server_Hello_Of
                 (Retry, Versions & Extension (51, (16#00#, 16#1D#, 0))),
               Failure (Decode_Error));
   Read_Check ("retry empty cookie",
               Server_Hello_Of (Retry, Versions & Extension (44, (0, 0))),
               Failure (Decode_Error));
   Read_Check ("retry cookie too long for Rose",
               Server_Hello_Of
                 (Retry,
                  Versions
                  & Extension (44, U16 (Max_Cookie_Length + 1)
                                   & (1 .. Max_Cookie_Length + 1 => 1))),
               Failure (Internal_Error));
   Read_Check ("second retry", Retry_Hello,
               Failure (Unexpected_Message), Retried => True);

   --  Lengths.

   Read_Check ("length too long",
               Good (1 .. 3) & 16#FF# & Good (5 .. Good'Last),
               Failure (Decode_Error));
   Read_Check ("extensions length wrong",
               Good (1 .. 42) & 16#FF# & Good (44 .. Good'Last),
               Failure (Decode_Error));

   declare
      Refused : Boolean := True;
   begin
      for Length in
        Storage_Count range Handshake_Header_Length .. Good'Length - 1
      loop
         declare
            Body_Length : constant Storage_Count :=
                            Length - Handshake_Header_Length;
            Cut         : constant Storage_Array :=
                            (2, 0) & U16 (Natural (Body_Length))
                            & Good (5 .. Length);
            Item        : Reply;
            Result      : Outcome;
         begin
            Read_Server_Hello
              (Cut, False, AES_128_GCM_SHA256, Item, Result);
            if not Result.Failed then
               Refused := False;
               Fail ("hello cut to" & Length'Image & " accepted");
            end if;
         end;
      end loop;
      Check ("hello every cut refused", Refused);
   end;

   Report ("hello", Before, Checks_Made - Start, "checks");
end Hello_Tests;
