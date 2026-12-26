with Interfaces;

package body Rose.TLS.Hello is

   use System.Storage_Elements;
   use type Interfaces.Unsigned_16;

   subtype Code is Interfaces.Unsigned_16;

   --  Extension types (section 4.2).

   Server_Name_Extension         : constant Code := 0;
   Supported_Groups_Extension    : constant Code := 10;
   Signature_Algorithms_Extension : constant Code := 13;
   ALPN_Extension                : constant Code := 16;
   Supported_Versions_Extension  : constant Code := 43;
   Cookie_Extension              : constant Code := 44;
   Signature_Certs_Extension     : constant Code := 50;
   Key_Share_Extension           : constant Code := 51;

   X25519_Group : constant Code := 16#001D#;
   TLS_1_3      : constant Code := 16#0304#;

   Retry_Random : constant Random_Bytes :=
                    (16#CF#, 16#21#, 16#AD#, 16#74#, 16#E5#, 16#9A#,
                     16#61#, 16#11#, 16#BE#, 16#1D#, 16#8C#, 16#02#,
                     16#1E#, 16#65#, 16#B8#, 16#91#, 16#C2#, 16#A2#,
                     16#11#, 16#16#, 16#7A#, 16#BB#, 16#8C#, 16#5E#,
                     16#07#, 16#9E#, 16#09#, 16#E2#, 16#C8#, 16#A8#,
                     16#33#, 16#9C#);
   --  The random of a HelloRetryRequest, SHA-256 of "HelloRetryRequest"
   --  (section 4.1.3).

   Downgrade : constant Storage_Array :=
                 (16#44#, 16#4F#, 16#57#, 16#4E#, 16#47#, 16#52#, 16#44#);
   --  "DOWNGRD", which a TLS 1.3 server that chose TLS 1.2 or lower puts
   --  before a last byte of 1 or 0 at the end of its random.

   Signature_Schemes : constant Storage_Array :=
                         (16#04#, 16#03#,   --  ecdsa_secp256r1_sha256
                          16#05#, 16#03#,   --  ecdsa_secp384r1_sha384
                          16#08#, 16#04#,   --  rsa_pss_rsae_sha256
                          16#08#, 16#05#,   --  rsa_pss_rsae_sha384
                          16#08#, 16#06#);  --  rsa_pss_rsae_sha512
   --  What a CertificateVerify may be signed with (ADR 0071).

   Certificate_Schemes : constant Storage_Array :=
                           (16#04#, 16#03#,
                            16#05#, 16#03#,
                            16#08#, 16#04#,
                            16#08#, 16#05#,
                            16#08#, 16#06#,
                            16#04#, 16#01#,   --  rsa_pkcs1_sha256
                            16#05#, 16#01#,   --  rsa_pkcs1_sha384
                            16#06#, 16#01#);  --  rsa_pkcs1_sha512
   --  What a certificate may be signed with: the same, and PKCS #1 v1.5,
   --  which CAs still sign with.

   Protocol : constant String := "http/1.1";
   --  The one application protocol offered (ADR 0071).

   Fixed_Length : constant := 170;
   --  The length of a ClientHello without the host's name and a cookie:
   --  the header and fixed fields (51 bytes), and the extensions
   --  server_name less the name (9), supported_groups (8),
   --  signature_algorithms (16), signature_algorithms_cert (22), ALPN
   --  (15), supported_versions (7) and key_share (42).

   function Name_Length (Host : String) return Storage_Count
   is (Storage_Count
         (if Host (Host'Last) = '.' then Host'Length - 1 else Host'Length));
   --  The length of Host without a trailing dot.

   function Is_Offered (Kind : Code) return Boolean
   is (Kind = Server_Name_Extension
       or else Kind = Supported_Groups_Extension
       or else Kind = Signature_Algorithms_Extension
       or else Kind = ALPN_Extension
       or else Kind = Supported_Versions_Extension
       or else Kind = Cookie_Extension
       or else Kind = Signature_Certs_Extension
       or else Kind = Key_Share_Extension);
   --  The extensions a ClientHello of Put_Client_Hello can have; the
   --  cookie only in one that answers a HelloRetryRequest.

   -------------------------
   -- Client_Hello_Length --
   -------------------------

   function Client_Hello_Length
     (Host          : String;
      Cookie_Length : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Count
   is
   begin
      return Fixed_Length + Name_Length (Host)
        + (if Cookie_Length = 0 then 0 else 6 + Cookie_Length);
   end Client_Hello_Length;

   ----------------------
   -- Put_Client_Hello --
   ----------------------

   procedure Put_Client_Hello
     (Host      : String;
      Random    : Random_Bytes;
      Key_Share : Rose.Crypto.X25519.Point;
      Cookie    : System.Storage_Elements.Storage_Array;
      Into      : out System.Storage_Elements.Storage_Array)
   is
      Name : constant Storage_Count := Name_Length (Host);
      Next : Storage_Offset := Into'First;

      procedure Put (Data : Storage_Array);
      procedure Put_8 (Value : Storage_Count);
      procedure Put_16 (Value : Storage_Count);
      procedure Put_24 (Value : Storage_Count);

      ---------
      -- Put --
      ---------

      procedure Put (Data : Storage_Array) is
      begin
         Into (Next .. Next + Data'Length - 1) := Data;
         Next := Next + Data'Length;
      end Put;

      -----------
      -- Put_8 --
      -----------

      procedure Put_8 (Value : Storage_Count) is
      begin
         Put ((1 => Storage_Element (Value)));
      end Put_8;

      ------------
      -- Put_16 --
      ------------

      procedure Put_16 (Value : Storage_Count) is
      begin
         Put ((Storage_Element (Value / 256),
               Storage_Element (Value mod 256)));
      end Put_16;

      ------------
      -- Put_24 --
      ------------

      procedure Put_24 (Value : Storage_Count) is
      begin
         Put_8 (Value / 65536);
         Put_16 (Value mod 65536);
      end Put_24;

   begin
      Put_8 (Storage_Count (Client_Hello));
      Put_24 (Into'Length - Handshake_Header_Length);
      Put ((16#03#, 16#03#));
      Put (Random);
      Put_8 (0);

      Put_16 (2 * Storage_Count (Cipher_Suite'Pos (Cipher_Suite'Last) + 1));
      for Suite in Cipher_Suite loop
         Put_16 (Storage_Count (Suite_Code (Suite)));
      end loop;
      Put ((1, 0));

      Put_16 (Into'Length - 51);

      Put_16 (Storage_Count (Server_Name_Extension));
      Put_16 (5 + Name);
      Put_16 (3 + Name);
      Put_8 (0);
      Put_16 (Name);
      for I in Host'First .. Host'First + Natural (Name) - 1 loop
         Put_8 (Character'Pos (Host (I)));
      end loop;

      Put_16 (Storage_Count (Supported_Groups_Extension));
      Put_16 (4);
      Put_16 (2);
      Put_16 (Storage_Count (X25519_Group));

      Put_16 (Storage_Count (Signature_Algorithms_Extension));
      Put_16 (2 + Signature_Schemes'Length);
      Put_16 (Signature_Schemes'Length);
      Put (Signature_Schemes);

      Put_16 (Storage_Count (Signature_Certs_Extension));
      Put_16 (2 + Certificate_Schemes'Length);
      Put_16 (Certificate_Schemes'Length);
      Put (Certificate_Schemes);

      Put_16 (Storage_Count (ALPN_Extension));
      Put_16 (3 + Protocol'Length);
      Put_16 (1 + Protocol'Length);
      Put_8 (Protocol'Length);
      for Ch of Protocol loop
         Put_8 (Character'Pos (Ch));
      end loop;

      Put_16 (Storage_Count (Supported_Versions_Extension));
      Put_16 (3);
      Put_8 (2);
      Put_16 (Storage_Count (TLS_1_3));

      Put_16 (Storage_Count (Key_Share_Extension));
      Put_16 (38);
      Put_16 (36);
      Put_16 (Storage_Count (X25519_Group));
      Put_16 (32);
      Put (Key_Share);

      if Cookie'Length > 0 then
         Put_16 (Storage_Count (Cookie_Extension));
         Put_16 (2 + Cookie'Length);
         Put_16 (Cookie'Length);
         Put (Cookie);
      end if;

      pragma Assert (Next = Into'Last + 1);
   end Put_Client_Hello;

   -----------------------
   -- Read_Server_Hello --
   -----------------------

   procedure Read_Server_Hello
     (Message     : System.Storage_Elements.Storage_Array;
      Retried     : Boolean;
      Retry_Suite : Cipher_Suite;
      Item        : out Reply;
      Result      : out Outcome)
   is
      Last : constant Storage_Offset := Message'Last;
      Next : Storage_Offset := Message'First + Handshake_Header_Length;

      Random         : Random_Bytes := (others => 0);
      Session_Length : Storage_Count := 0;
      Suite          : Code := 0;
      Compression    : Storage_Element := 0;

      Has_Versions   : Boolean := False;
      Version        : Code := 0;
      Has_Key_Share  : Boolean := False;
      Key_From       : Storage_Offset := 1;
      Key_To         : Storage_Offset := 0;
      Has_Cookie     : Boolean := False;
      Cookie_From    : Storage_Offset := 1;
      Cookie_To      : Storage_Offset := 0;
      Problem        : Outcome := Success;
      --  The first extension that shouldn't be there, which is only
      --  reported once the version is known: a server that chose TLS 1.2
      --  sends extensions that TLS 1.3 doesn't have.

      function Left return Storage_Count
      is (if Next > Last then 0 else Last - Next + 1);

      function Value_16 (At_Index : Storage_Offset) return Code
      is (Code (Message (At_Index)) * 256 + Code (Message (At_Index + 1)));

      function Is_Retry return Boolean
      is (Random = Retry_Random);

   begin
      Item := (others => <>);

      --  The fixed fields.

      if Storage_Count (Message (Message'First + 1)) * 65536
        + Storage_Count (Message (Message'First + 2)) * 256
        + Storage_Count (Message (Message'First + 3))
        /= Message'Length - Handshake_Header_Length
        or else Left < 2 + Random_Length + 1
      then
         Result := Failure (Decode_Error);
         return;
      end if;

      Next := Next + 2;
      Random := Message (Next .. Next + Random_Length - 1);
      Next := Next + Random_Length;
      Session_Length := Storage_Count (Message (Next));
      Next := Next + 1;

      if Left < Session_Length + 3 then
         Result := Failure (Decode_Error);
         return;
      end if;

      Next := Next + Session_Length;
      Suite := Value_16 (Next);
      Compression := Message (Next + 2);
      Next := Next + 3;

      --  The extensions, which a server that chose TLS 1.2 may leave out.

      if Left > 0 then
         if Left < 2
           or else Storage_Count (Value_16 (Next)) /= Left - 2
         then
            Result := Failure (Decode_Error);
            return;
         end if;
         Next := Next + 2;

         while Left > 0 loop
            if Left < 4
              or else Storage_Count (Value_16 (Next + 2)) > Left - 4
            then
               Result := Failure (Decode_Error);
               return;
            end if;

            declare
               Kind   : constant Code := Value_16 (Next);
               Length : constant Storage_Count :=
                          Storage_Count (Value_16 (Next + 2));
               First  : constant Storage_Offset := Next + 4;
            begin
               Next := First + Length;

               if Kind = Supported_Versions_Extension then
                  if Length /= 2 then
                     Result := Failure (Decode_Error);
                     return;
                  elsif Has_Versions and then Problem = Success then
                     Problem := Failure (Illegal_Parameter);
                  end if;
                  Has_Versions := True;
                  Version := Value_16 (First);

               elsif Kind = Key_Share_Extension then
                  if Length < 2 then
                     Result := Failure (Decode_Error);
                     return;
                  elsif Has_Key_Share and then Problem = Success then
                     Problem := Failure (Illegal_Parameter);
                  end if;
                  Has_Key_Share := True;
                  Key_From := First;
                  Key_To := First + Length - 1;

               elsif Kind = Cookie_Extension then
                  if Length < 3
                    or else Storage_Count (Value_16 (First)) /= Length - 2
                  then
                     Result := Failure (Decode_Error);
                     return;
                  elsif Has_Cookie and then Problem = Success then
                     Problem := Failure (Illegal_Parameter);
                  end if;
                  Has_Cookie := True;
                  Cookie_From := First + 2;
                  Cookie_To := First + Length - 1;

               elsif Problem = Success then
                  Problem :=
                    Failure (if Is_Offered (Kind) then Illegal_Parameter
                             else Unsupported_Extension);
               end if;
            end;
         end loop;
      end if;

      --  The version first, since the rest depends on it.

      if not Has_Versions then
         Result :=
           Failure (if not Is_Retry
                      and then Random (25 .. 31) = Downgrade
                      and then Random (32) <= 1
                    then Illegal_Parameter
                    else Protocol_Version);
         return;
      elsif Version /= TLS_1_3 then
         Result := Failure (Illegal_Parameter);
         return;
      end if;

      --  A cookie is only for a HelloRetryRequest.

      if Has_Cookie and then not Is_Retry and then Problem = Success then
         Problem := Failure (Illegal_Parameter);
      end if;

      if Problem /= Success then
         Result := Problem;
         return;
      elsif Session_Length /= 0
        or else not Is_Suite_Code (Suite)
        or else Compression /= 0
      then
         Result := Failure (Illegal_Parameter);
         return;
      elsif Retried and then Is_Retry then
         Result := Failure (Unexpected_Message);
         return;
      elsif Retried and then Suite_Of (Suite) /= Retry_Suite then
         Result := Failure (Illegal_Parameter);
         return;
      end if;

      if Is_Retry then

         --  The only group offered is X25519, and its share was sent, so a
         --  HelloRetryRequest can't ask for a group; and without one it
         --  must send a cookie, or the second ClientHello would be the
         --  same as the first (section 4.1.4).

         if Has_Key_Share and then Key_To - Key_From + 1 /= 2 then
            Result := Failure (Decode_Error);
         elsif Has_Key_Share or else not Has_Cookie then
            Result := Failure (Illegal_Parameter);
         elsif Cookie_To - Cookie_From + 1 > Max_Cookie_Length then
            Result := Failure (Internal_Error);
         else
            Item := (Is_Retry    => True,
                     Suite       => Suite_Of (Suite),
                     Key_Share   => (others => 0),
                     Cookie_From => Cookie_From,
                     Cookie_To   => Cookie_To);
            Result := Success;
         end if;

      elsif not Has_Key_Share then
         Result := Failure (Missing_Extension);

      elsif Key_To - Key_From + 1 < 4
        or else Storage_Count (Value_16 (Key_From + 2))
                  /= Key_To - Key_From + 1 - 4
      then
         Result := Failure (Decode_Error);

      elsif Value_16 (Key_From) /= X25519_Group
        or else Key_To - Key_From + 1 /= 4 + Rose.Crypto.X25519.Key_Length
      then
         Result := Failure (Illegal_Parameter);

      else
         Item := (Is_Retry    => False,
                  Suite       => Suite_Of (Suite),
                  Key_Share   => Message (Key_From + 4 .. Key_To),
                  Cookie_From => 1,
                  Cookie_To   => 0);
         Result := Success;
      end if;
   end Read_Server_Hello;

end Rose.TLS.Hello;
