with Rose.Crypto.ECDSA;
with Rose.Crypto.RSA;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;
with Rose.Crypto.SHA_512;
with Rose.X509;

package body Rose.TLS.Client is

   use System.Storage_Elements;
   use type Interfaces.Unsigned_16;

   subtype Code is Interfaces.Unsigned_16;

   Server_Name_Extension          : constant Code := 0;
   Supported_Groups_Extension     : constant Code := 10;
   Signature_Algorithms_Extension : constant Code := 13;
   ALPN_Extension                 : constant Code := 16;
   Pre_Shared_Key_Extension       : constant Code := 41;
   Early_Data_Extension           : constant Code := 42;
   Supported_Versions_Extension   : constant Code := 43;
   Cookie_Extension               : constant Code := 44;
   PSK_Modes_Extension            : constant Code := 45;
   Signature_Certs_Extension      : constant Code := 50;
   Key_Share_Extension            : constant Code := 51;

   Own_Offers : constant Offered_Array :=
                  (Server_Name_Extension,
                   Supported_Groups_Extension,
                   Signature_Algorithms_Extension,
                   ALPN_Extension,
                   Supported_Versions_Extension,
                   Signature_Certs_Extension,
                   Key_Share_Extension,
                   Cookie_Extension,
                   others => 0);
   Own_Offer_Count : constant := 8;
   --  What Put_Client_Hello offers; the cookie only after a retry, but
   --  the server can't send one in EncryptedExtensions anyway.

   Protocol : constant String := "http/1.1";

   Verify_Prefix : constant String :=
                     "TLS 1.3, server CertificateVerify";
   --  After 64 spaces, and before a zero byte and the transcript hash, the
   --  content that a server's CertificateVerify signs (section 4.4.3).

   function Value_16
     (Data     : Storage_Array;
      At_Index : Storage_Offset)
      return Code
   is (Code (Data (At_Index)) * 256 + Code (Data (At_Index + 1)));

   function Value_24
     (Data     : Storage_Array;
      At_Index : Storage_Offset)
      return Storage_Count
   is (Storage_Count (Data (At_Index)) * 65536
       + Storage_Count (Data (At_Index + 1)) * 256
       + Storage_Count (Data (At_Index + 2)));

   function Hash_Length_Of (Item : Connection) return Storage_Count
   is (Hash_Length (Item.Suite));

   function Is_Offered
     (Item : Connection;
      Kind : Code)
      return Boolean
   is (for some I in 1 .. Item.Offered_Count => Item.Offered (I) = Kind);

   function Record_Ends_Here (Item : Connection) return Boolean
   is (Framing.Is_Empty (Item.Messages) and then Item.Pending = 0);
   --  True if nothing follows the message just taken in its record:
   --  neither a message held, nor bytes of the record not yet added to
   --  Messages (#2344).

   function Extensions_Fit (List : Storage_Array) return Boolean;
   --  True if List is a whole number of extensions, each with a header
   --  whose length fits in what is left.

   procedure Check_Entry_Extensions
     (Item       : Connection;
      Extensions : Storage_Array;
      Result     : out Outcome);
   --  Check the extensions of an entry of the server's Certificate. An
   --  entry may only answer status_request or signed_certificate_timestamp
   --  (section 4.4.2), which Rose doesn't offer, so any is refused: one
   --  that the client offered for another message with illegal_parameter,
   --  and any other with unsupported_extension (section 4.2, #2344).

   procedure Fail
     (Item   : in out Connection;
      Alert  : Alert_Description;
      Output : in out Storage_Array;
      Last   : in out Storage_Offset);
   --  Fail the connection with Alert, which replaces Output's bytes so
   --  far, and wipe its keys.

   procedure Put_Record
     (Item    : in out Connection;
      Kind    : Content_Type;
      Content : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset);
   --  Add a record of Content after Output (Output'First .. Last):
   --  protected if the keys to send are started, and plain if not.

   procedure Process_Messages
     (Item   : in out Connection;
      Output : in out Storage_Array;
      Last   : in out Storage_Offset;
      Result : out Outcome);
   --  Take the whole handshake messages held, and answer them.

   procedure On_Server_Hello
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome);

   procedure On_Encrypted_Extensions
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome);

   procedure On_Certificate_Request
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome);

   procedure On_Certificate
     (Item    : in out Connection;
      Length  : Storage_Count;
      Result  : out Outcome);
   --  The Certificate in Item.Message (1 .. Length).

   procedure On_Certificate_Verify
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome);

   procedure On_Finished
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome);

   procedure On_Post_Handshake
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome);

   procedure On_Alert
     (Item     : in out Connection;
      Fragment : Storage_Array;
      Output   : in out Storage_Array;
      Last     : in out Storage_Offset);

   procedure Begin_Handshake
     (Item    : in out Connection;
      Host    : String;
      Random  : Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean);

   function Alert_For
     (Reason : Rose.X509.Paths.Failure)
      return Alert_Description;
   --  The alert for a chain refused for Reason.

   ---------------
   -- Alert_For --
   ---------------

   function Alert_For
     (Reason : Rose.X509.Paths.Failure)
      return Alert_Description
   is
      use all type Rose.X509.Paths.Failure;
   begin
      case Reason is
         when None | Untrusted_Clock =>
            return Certificate_Unknown;
         when Unknown_Issuer =>
            return Unknown_CA;
         when Expired | Not_Yet_Valid =>
            return Certificate_Expired;
         when Unsupported_Algorithm | Unknown_Critical
            | Unsupported_Constraint =>
            return Unsupported_Certificate;
         when Malformed | Bad_Signature | Not_A_CA | Path_Too_Long
            | Not_For_Servers | Name_Mismatch =>
            return Bad_Certificate;
      end case;
   end Alert_For;

   ---------------------
   -- Begin_Handshake --
   ---------------------

   procedure Begin_Handshake
     (Item    : in out Connection;
      Host    : String;
      Random  : Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean)
   is
      Name : constant String :=
               (if Host'Length > 0 and then Host (Host'Last) = '.'
                then Host (Host'First .. Host'Last - 1)
                else Host);
      --  The host without its trailing dot, which the ClientHello leaves
      --  out too: so a name of 253 characters and a dot, which
      --  Is_Valid_Host takes, fits Item.Host (#2344).
   begin
      Item.State := Handshaking;
      Item.Stage := Wait_Server_Hello;
      Item.Host (1 .. Name'Length) := Name;
      Item.Host_Length := Name'Length;
      Item.Pending := 0;
      Item.Random := Random;
      Item.Now := Now;
      Item.Trusted := Trusted;
      Item.Retried := False;
      Item.Requested := False;
      Item.Key := No_Key;
      Item.Chain_Result := (others => <>);
      Transcripts.Start (Item.Transcript);
      Framing.Reset (Item.Reader);
      Framing.Reset (Item.Messages);
      Alerts.Start (Item.Closure);
      Records.Clear (Item.Sending);
      Records.Clear (Item.Receiving);
   end Begin_Handshake;

   -----------------
   -- Can_Receive --
   -----------------

   function Can_Receive (Item : Connection) return Boolean is
   begin
      return Item.State in Handshaking | Established
        and then Alerts.Can_Receive (Item.Closure);
   end Can_Receive;

   --------------
   -- Can_Send --
   --------------

   function Can_Send (Item : Connection) return Boolean is
   begin
      return Item.State in Handshaking | Established | Closed
        and then Alerts.Can_Send (Item.Closure);
   end Can_Send;

   ------------------------
   -- Certificate_Result --
   ------------------------

   function Certificate_Result
     (Item : Connection)
      return Rose.X509.Paths.Outcome
   is
   begin
      return Item.Chain_Result;
   end Certificate_Result;

   ----------------------------
   -- Check_Entry_Extensions --
   ----------------------------

   procedure Check_Entry_Extensions
     (Item       : Connection;
      Extensions : Storage_Array;
      Result     : out Outcome)
   is
   begin
      if not Extensions_Fit (Extensions) then
         Result := Failure (Decode_Error);
      elsif Extensions'Length = 0 then
         Result := Success;
      elsif Is_Offered (Item, Value_16 (Extensions, Extensions'First)) then
         Result := Failure (Illegal_Parameter);
      else
         Result := Failure (Unsupported_Extension);
      end if;
   end Check_Entry_Extensions;

   -----------
   -- Close --
   -----------

   procedure Close
     (Item   : in out Connection;
      Output : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
   is
   begin
      Output := (others => 0);
      Last := Output'First - 1;
      if Item.State in Handshaking | Established | Closed
        and then Alerts.Can_Send (Item.Closure)
      then
         Put_Record (Item, Alert_Content, Alerts.Encode (Close_Notify),
                     Output, Last);
         Alerts.Sent (Item.Closure, Close_Notify);

         --  Nothing is sent after close_notify (section 6.1), so the
         --  sending keys go. During the handshake that ends it, as the
         --  client's Finished can't follow (#2344).

         Records.Clear (Item.Sending);
         if Item.State = Handshaking then
            Item.State := Failed;
            Item.Failure_Alert := Close_Notify;
            Item.Failure_Sent := True;
            Records.Clear (Item.Receiving);
            Key_Schedule.Clear (Item.Schedule);
            Wipe (Item.Client_Secret);
            Wipe (Item.Server_Secret);
            Wipe (Item.Random.Private_Key);
         end if;
      end if;
   end Close;

   -------------------
   -- Current_Phase --
   -------------------

   function Current_Phase (Item : Connection) return Phase is
   begin
      return Item.State;
   end Current_Phase;

   -----------
   -- Error --
   -----------

   function Error (Item : Connection) return Alert_Description is
   begin
      return Item.Failure_Alert;
   end Error;

   --------------------
   -- Error_Was_Sent --
   --------------------

   function Error_Was_Sent (Item : Connection) return Boolean is
   begin
      return Item.Failure_Sent;
   end Error_Was_Sent;

   --------------------
   -- Extensions_Fit --
   --------------------

   function Extensions_Fit (List : Storage_Array) return Boolean is
      Next : Storage_Offset := List'First;
   begin
      while Next <= List'Last loop
         if List'Last - Next + 1 < 4
           or else Storage_Count (Value_16 (List, Next + 2))
                     > List'Last - Next + 1 - 4
         then
            return False;
         end if;
         Next := Next + 4 + Storage_Offset (Value_16 (List, Next + 2));
      end loop;
      return True;
   end Extensions_Fit;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Item   : in out Connection;
      Alert  : Alert_Description;
      Output : in out Storage_Array;
      Last   : in out Storage_Offset)
   is
      Sending : constant Boolean := Alerts.Can_Send (Item.Closure);
      --  False after this side's close_notify: the alert isn't written,
      --  and Error_Was_Sent says so (#2344).
   begin
      Last := Output'First - 1;
      if Sending then
         Put_Record (Item, Alert_Content, Alerts.Encode (Alert),
                     Output, Last);
      end if;
      Alerts.Sent (Item.Closure, Alert);
      Item.State := Failed;
      Item.Failure_Alert := Alert;
      Item.Failure_Sent := Sending;
      Records.Clear (Item.Sending);
      Records.Clear (Item.Receiving);
      Key_Schedule.Clear (Item.Schedule);
      Wipe (Item.Client_Secret);
      Wipe (Item.Server_Secret);
      Wipe (Item.Random.Private_Key);
   end Fail;

   --------------
   -- On_Alert --
   --------------

   procedure On_Alert
     (Item     : in out Connection;
      Fragment : Storage_Array;
      Output   : in out Storage_Array;
      Last     : in out Storage_Offset)
   is
      Description : Alert_Description;
      Result      : Outcome;
   begin
      Alerts.Decode (Fragment, Description, Result);
      if Result.Failed then
         Fail (Item, Result.Alert, Output, Last);
         return;
      end if;

      Alerts.Received (Item.Closure, Description);

      if Alerts.Is_Closure (Description)
        and then Item.State = Established
      then
         if Description = Close_Notify then

            --  The server sends nothing more, so its keys go; this side
            --  may still send (#2344).

            Item.State := Closed;
            Records.Clear (Item.Receiving);
         end if;
      else

         --  An error alert, or the end of a connection that never got
         --  going: the server gave up.

         Item.State := Failed;
         Item.Failure_Alert := Description;
         Item.Failure_Sent := False;
         Records.Clear (Item.Sending);
         Records.Clear (Item.Receiving);
         Key_Schedule.Clear (Item.Schedule);
         Wipe (Item.Client_Secret);
         Wipe (Item.Server_Secret);
         Wipe (Item.Random.Private_Key);
      end if;
   end On_Alert;

   --------------------
   -- On_Certificate --
   --------------------

   procedure On_Certificate
     (Item    : in out Connection;
      Length  : Storage_Count;
      Result  : out Outcome)
   is
      Message : Storage_Array renames Item.Message (1 .. Length);
      Chain   : Rose.X509.Paths.Slices (1 .. Rose.X509.Paths.Max_Chain + 1);
      Count   : Natural := 0;
      Next    : Storage_Offset := Handshake_Header_Length + 1;
   begin
      if Length < Handshake_Header_Length + 4 then
         Result := Failure (Decode_Error);
         return;
      elsif Message (Next) /= 0 then
         Result := Failure (Illegal_Parameter);
         return;
      elsif Value_24 (Message, Next + 1) /= Length - Next - 3 then
         Result := Failure (Decode_Error);
         return;
      end if;

      Next := Next + 4;
      while Next <= Length loop
         if Length - Next + 1 < 3 then
            Result := Failure (Decode_Error);
            return;
         end if;

         declare
            Cert_Length : constant Storage_Count := Value_24 (Message, Next);
            Cert_First  : constant Storage_Offset := Next + 3;
         begin
            if Cert_Length = 0
              or else Cert_Length + 2 > Length - Cert_First + 1
            then
               Result := Failure (Decode_Error);
               return;
            end if;

            Next := Cert_First + Cert_Length;
            declare
               Extensions : constant Storage_Count :=
                              Storage_Count (Value_16 (Message, Next));
            begin
               if Extensions > Length - Next - 1 then
                  Result := Failure (Decode_Error);
                  return;
               end if;
               Next := Next + 2 + Extensions;
               Check_Entry_Extensions
                 (Item, Message (Next - Extensions .. Next - 1), Result);
               if Result.Failed then
                  return;
               end if;
            end;

            if Count < Chain'Last then
               Count := Count + 1;
               Chain (Count) := (Cert_First, Cert_First + Cert_Length - 1);
            end if;
         end;
      end loop;

      if Count = 0 then
         Result := Failure (Decode_Error);
         return;
      end if;

      Rose.X509.Paths.Validate
        (Data    => Message,
         Chain   => Chain (1 .. Count),
         Anchors => Item.Anchors.all,
         Host    => Item.Host (1 .. Item.Host_Length),
         Now     => Item.Now,
         Trusted => Item.Trusted,
         Result  => Item.Chain_Result);

      if not Rose.X509.Paths.Is_Valid (Item.Chain_Result) then
         Result := Failure (Alert_For (Item.Chain_Result.Reason));
         return;
      end if;

      --  The server's key, for its CertificateVerify.

      declare
         use all type Rose.X509.Key_Kind;
         use type Rose.X509.Status;
         Leaf   : Rose.X509.Certificate;
         Status : Rose.X509.Status;
         function Bytes (Item : Rose.X509.Slice) return Storage_Array
         is (Message (Item.First .. Item.Last));
      begin
         Rose.X509.Decode
           (Message (Chain (1).First .. Chain (1).Last), Leaf, Status);
         if Status /= Rose.X509.Valid then
            Result := Failure (Bad_Certificate);
            return;
         end if;

         case Leaf.Public_Key is
            when RSA =>
               declare
                  Modulus  : constant Storage_Array := Bytes (Leaf.Modulus);
                  Exponent : constant Storage_Array := Bytes (Leaf.Exponent);
               begin
                  if Modulus'Length + Exponent'Length
                    > Max_Public_Key_Length
                  then
                     Result := Failure (Unsupported_Certificate);
                     return;
                  end if;
                  Item.Key := RSA_Key;
                  Item.Modulus_Length := Modulus'Length;
                  Item.Key_Length := Modulus'Length + Exponent'Length;
                  Item.Key_Bytes (1 .. Item.Key_Length) :=
                    Modulus & Exponent;
               end;
            when EC_P256 | EC_P384 =>
               declare
                  Point : constant Storage_Array := Bytes (Leaf.Point);
               begin
                  if Point'Length > Max_Public_Key_Length then
                     Result := Failure (Unsupported_Certificate);
                     return;
                  end if;
                  Item.Key :=
                    (if Leaf.Public_Key = EC_P256 then P256_Key
                     else P384_Key);
                  Item.Modulus_Length := 0;
                  Item.Key_Length := Point'Length;
                  Item.Key_Bytes (1 .. Point'Length) := Point;
               end;
            when Unknown =>
               Result := Failure (Unsupported_Certificate);
               return;
         end case;
      end;

      Transcripts.Add (Item.Transcript, Message);
      Item.Stage := Wait_Certificate_Verify;
      Result := Success;
   end On_Certificate;

   ----------------------------
   -- On_Certificate_Request --
   ----------------------------

   procedure On_Certificate_Request
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome)
   is
      First  : constant Storage_Offset :=
                 Message'First + Handshake_Header_Length;
      Length : constant Storage_Count :=
                 Message'Length - Handshake_Header_Length;
   begin
      if Item.Requested then
         Result := Failure (Unexpected_Message);
      elsif Length < 3 then
         Result := Failure (Decode_Error);
      elsif Message (First) /= 0 then

         --  Its context is empty in the handshake (section 4.3.2).

         Result := Failure (Illegal_Parameter);
      elsif Storage_Count (Value_16 (Message, First + 1)) /= Length - 3
        or else not Extensions_Fit (Message (First + 3 .. Message'Last))
      then
         Result := Failure (Decode_Error);
      else

         --  Its extensions, each once, with signature_algorithms among
         --  them (section 4.3.2, #2344). The client sends no certificate,
         --  so their contents don't matter.

         declare
            Next       : Storage_Offset := First + 3;
            Seen       : Offered_Array := (others => 0);
            Seen_Count : Natural := 0;
            Algorithms : Boolean := False;
         begin
            while Next <= Message'Last loop
               declare
                  Kind : constant Code := Value_16 (Message, Next);
               begin
                  if (for some I in 1 .. Seen_Count => Seen (I) = Kind) then
                     Result := Failure (Illegal_Parameter);
                     return;
                  end if;
                  if Seen_Count < Seen'Last then
                     Seen_Count := Seen_Count + 1;
                     Seen (Seen_Count) := Kind;
                  end if;
                  Algorithms := Algorithms
                    or else Kind = Signature_Algorithms_Extension;
                  Next := Next + 4
                    + Storage_Offset (Value_16 (Message, Next + 2));
               end;
            end loop;

            if not Algorithms then
               Result := Failure (Missing_Extension);
               return;
            end if;
         end;

         Item.Requested := True;
         Transcripts.Add (Item.Transcript, Message);
         Result := Success;
      end if;
   end On_Certificate_Request;

   ---------------------------
   -- On_Certificate_Verify --
   ---------------------------

   procedure On_Certificate_Verify
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome)
   is
      package ECDSA renames Rose.Crypto.ECDSA;
      package RSA renames Rose.Crypto.RSA;

      First     : constant Storage_Offset :=
                    Message'First + Handshake_Header_Length;
      Scheme    : Code;
      Hash      : Storage_Array (1 .. Hash_Length_Of (Item));
      Verified  : Boolean;
   begin
      if Message'Length < Handshake_Header_Length + 4
        or else Storage_Count (Value_16 (Message, First + 2))
                  /= Message'Length - Handshake_Header_Length - 4
      then
         Result := Failure (Decode_Error);
         return;
      end if;

      Scheme := Value_16 (Message, First);

      --  The scheme must be one offered, and for the key of the
      --  certificate (section 4.4.3).

      if not (case Scheme is
                 when 16#0403#                       => Item.Key = P256_Key,
                 when 16#0503#                       => Item.Key = P384_Key,
                 when 16#0804# | 16#0805# | 16#0806# => Item.Key = RSA_Key,
                 when others                         => False)
      then
         Result := Failure (Illegal_Parameter);
         return;
      end if;

      Transcripts.Current (Item.Transcript, Hash);

      declare
         Spaces    : constant Storage_Array (1 .. 64) := (others => 32);
         Prefix    : Storage_Array (1 .. Verify_Prefix'Length);
         Signature : constant Storage_Array :=
                       Message (First + 4 .. Message'Last);
         Key       : constant Storage_Array :=
                       Item.Key_Bytes (1 .. Item.Key_Length);
         Modulus   : constant Storage_Array :=
                       Item.Key_Bytes (1 .. Item.Modulus_Length);
         Exponent  : constant Storage_Array :=
                       Item.Key_Bytes
                         (Item.Modulus_Length + 1 .. Item.Key_Length);
      begin
         for I in Verify_Prefix'Range loop
            Prefix (Storage_Offset (I)) :=
              Character'Pos (Verify_Prefix (I));
         end loop;

         declare
            Content : constant Storage_Array :=
                        Spaces & Prefix & 0 & Hash;
         begin
            case Scheme is
               when 16#0403# =>
                  Verified :=
                    ECDSA.Verify_DER
                      (ECDSA.P_256, Key,
                       Rose.Crypto.SHA_256.Hash (Content), Signature);
               when 16#0503# =>
                  Verified :=
                    ECDSA.Verify_DER
                      (ECDSA.P_384, Key,
                       Rose.Crypto.SHA_384.Hash (Content), Signature);
               when 16#0804# =>
                  Verified :=
                    RSA.Verify_PSS
                      (Modulus, Exponent, RSA.SHA_256,
                       Rose.Crypto.SHA_256.Hash (Content), Signature);
               when 16#0805# =>
                  Verified :=
                    RSA.Verify_PSS
                      (Modulus, Exponent, RSA.SHA_384,
                       Rose.Crypto.SHA_384.Hash (Content), Signature);
               when others =>
                  Verified :=
                    RSA.Verify_PSS
                      (Modulus, Exponent, RSA.SHA_512,
                       Rose.Crypto.SHA_512.Hash (Content), Signature);
            end case;
         end;
      end;

      if not Verified then
         Result := Failure (Decrypt_Error);
         return;
      end if;

      Transcripts.Add (Item.Transcript, Message);
      Item.Stage := Wait_Finished;
      Result := Success;
   end On_Certificate_Verify;

   -----------------------------
   -- On_Encrypted_Extensions --
   -----------------------------

   procedure On_Encrypted_Extensions
     (Item    : in out Connection;
      Message : Storage_Array;
      Result  : out Outcome)
   is
      Last : constant Storage_Offset := Message'Last;
      Next : Storage_Offset := Message'First + Handshake_Header_Length;
      Seen : Offered_Array := (others => 0);
      Seen_Count : Natural := 0;
   begin
      if Message'Length < Handshake_Header_Length + 2
        or else Storage_Count (Value_16 (Message, Next))
                  /= Message'Length - Handshake_Header_Length - 2
      then
         Result := Failure (Decode_Error);
         return;
      end if;
      Next := Next + 2;

      while Next <= Last loop
         if Last - Next + 1 < 4
           or else Storage_Count (Value_16 (Message, Next + 2))
                     > Last - Next + 1 - 4
         then
            Result := Failure (Decode_Error);
            return;
         end if;

         declare
            Kind   : constant Code := Value_16 (Message, Next);
            Length : constant Storage_Count :=
                       Storage_Count (Value_16 (Message, Next + 2));
            First  : constant Storage_Offset := Next + 4;
         begin
            Next := First + Length;

            if (for some I in 1 .. Seen_Count => Seen (I) = Kind) then
               Result := Failure (Illegal_Parameter);
               return;
            elsif not Is_Offered (Item, Kind) then
               Result := Failure (Unsupported_Extension);
               return;
            elsif Kind = Signature_Algorithms_Extension
              or else Kind = Supported_Versions_Extension
              or else Kind = Cookie_Extension
              or else Kind = Signature_Certs_Extension
              or else Kind = Key_Share_Extension
              or else Kind = Pre_Shared_Key_Extension
              or else Kind = PSK_Modes_Extension
            then
               Result := Failure (Illegal_Parameter);
               return;
            elsif Kind = Server_Name_Extension and then Length /= 0 then
               Result := Failure (Decode_Error);
               return;
            elsif Kind = ALPN_Extension then

               --  One protocol, which must be the one offered.

               if Length < 3
                 or else Storage_Count (Value_16 (Message, First))
                           /= Length - 2
                 or else Storage_Count (Message (First + 2)) /= Length - 3
               then
                  Result := Failure (Decode_Error);
                  return;
               elsif Length - 3 /= Protocol'Length
                 or else (for some I in Protocol'Range =>
                            Message (First + 2 + Storage_Offset (I))
                              /= Character'Pos (Protocol (I)))
               then
                  Result := Failure (Illegal_Parameter);
                  return;
               end if;
            elsif Kind = Early_Data_Extension then
               Result := Failure (Illegal_Parameter);
               return;
            end if;

            if Seen_Count < Seen'Last then
               Seen_Count := Seen_Count + 1;
               Seen (Seen_Count) := Kind;
            end if;
         end;
      end loop;

      Transcripts.Add (Item.Transcript, Message);
      Item.Stage := Wait_Certificate;
      Result := Success;
   end On_Encrypted_Extensions;

   -----------------
   -- On_Finished --
   -----------------

   procedure On_Finished
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome)
   is
      Length   : constant Storage_Count := Hash_Length_Of (Item);
      Hash     : Storage_Array (1 .. Length);
      Key      : Storage_Array (1 .. Length);
      Expected : Storage_Array (1 .. Length);
      Client   : Storage_Array (1 .. Length);
      Server   : Storage_Array (1 .. Length);
   begin
      if Message'Length /= Handshake_Header_Length + Length then
         Result := Failure (Decode_Error);
         return;
      end if;

      Transcripts.Current (Item.Transcript, Hash);
      Key_Schedule.Finished_Key
        (Hash_Of (Item.Suite), Item.Server_Secret (1 .. Length), Key);
      Key_Schedule.Verify_Data (Hash_Of (Item.Suite), Key, Hash, Expected);

      if not Rose.Crypto.Equal
        (Expected, Message (Message'First + Handshake_Header_Length
                            .. Message'Last))
      then
         Result := Failure (Decrypt_Error);
         return;
      end if;

      Transcripts.Add (Item.Transcript, Message);
      Transcripts.Current (Item.Transcript, Hash);
      Key_Schedule.Derive_Master_Secret (Item.Schedule);
      Key_Schedule.Application_Traffic_Secrets
        (Item.Schedule, Hash, Client, Server);

      --  The client's last flight, under its handshake keys: an empty
      --  Certificate if one was asked for, and Finished.

      if Item.Requested then
         declare
            Empty : constant Storage_Array (1 .. 8) :=
                      (Storage_Element (Certificate), 0, 0, 4, 0, 0, 0, 0);
         begin
            Transcripts.Add (Item.Transcript, Empty);
            Put_Record (Item, Handshake_Content, Empty, Output, Last);
         end;
      end if;

      Transcripts.Current (Item.Transcript, Hash);
      Key_Schedule.Finished_Key
        (Hash_Of (Item.Suite), Item.Client_Secret (1 .. Length), Key);
      Key_Schedule.Verify_Data (Hash_Of (Item.Suite), Key, Hash, Expected);
      declare
         Ours : Storage_Array (1 .. Handshake_Header_Length + Length) :=
                  (others => 0);
      begin
         Ours (1) := Storage_Element (Finished);
         Ours (4) := Storage_Element (Length);
         Ours (5 .. Ours'Last) := Expected;
         Put_Record (Item, Handshake_Content, Ours, Output, Last);
      end;

      Records.Start (Item.Sending, Item.Suite, Client);
      Records.Start (Item.Receiving, Item.Suite, Server);
      Key_Schedule.Clear (Item.Schedule);
      Wipe (Client);
      Wipe (Server);
      Wipe (Key);
      Wipe (Item.Client_Secret);
      Wipe (Item.Server_Secret);
      Wipe (Item.Random.Private_Key);

      Item.Stage := Connected;
      Item.State := Established;
      Result := Success;
   end On_Finished;

   -----------------------
   -- On_Post_Handshake --
   -----------------------

   procedure On_Post_Handshake
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome)
   is
      Kind : constant Handshake_Type :=
               Handshake_Type (Message (Message'First));
   begin
      if Kind = New_Session_Ticket then

         --  Rose doesn't resume sessions.

         Result := Success;

      elsif Kind = Key_Update then
         declare
            Request : Boolean;
         begin
            Framing.Read_Key_Update (Message, Request, Result);
            if Result.Failed then
               return;
            elsif not Record_Ends_Here (Item) then
               Result := Failure (Unexpected_Message);
               return;
            end if;

            Records.Update (Item.Receiving);

            if Request and then Alerts.Can_Send (Item.Closure) then
               declare
                  Update : Storage_Array (1 .. Framing.Key_Update_Length);
               begin
                  Framing.Put_Key_Update (False, Update);
                  Put_Record (Item, Handshake_Content, Update, Output, Last);
                  Records.Update (Item.Sending);
               end;
            end if;
         end;
      else
         Result := Failure (Unexpected_Message);
      end if;
   end On_Post_Handshake;

   ---------------------
   -- On_Server_Hello --
   ---------------------

   procedure On_Server_Hello
     (Item    : in out Connection;
      Message : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset;
      Result  : out Outcome)
   is
      Answer : Hello.Reply;
   begin
      Hello.Read_Server_Hello
        (Message, Item.Retried, Item.Suite, Answer, Result);
      if Result.Failed then
         return;
      elsif not Record_Ends_Here (Item) then

         --  Nothing may follow in the same record: the keys change, or a
         --  new ClientHello comes first.

         Result := Failure (Unexpected_Message);
         return;
      end if;

      if not Transcripts.Is_Chosen (Item.Transcript) then
         Transcripts.Choose (Item.Transcript, Hash_Of (Answer.Suite));
      end if;
      Item.Suite := Answer.Suite;

      if Answer.Is_Retry then
         if Item.Replayed then
            Result := Failure (Internal_Error);
            return;
         end if;

         Item.Retried := True;
         Transcripts.Restart_After_Retry (Item.Transcript);
         Transcripts.Add (Item.Transcript, Message);

         declare
            Host   : constant String := Item.Host (1 .. Item.Host_Length);
            Cookie : constant Storage_Array :=
                       Message (Answer.Cookie_From .. Answer.Cookie_To);
            Again  : Storage_Array
                       (1 .. Hello.Client_Hello_Length
                               (Host, Cookie'Length));
         begin
            Hello.Put_Client_Hello
              (Host, Item.Random.Client_Random,
               Rose.Crypto.X25519.Public_Key (Item.Random.Private_Key),
               Cookie, Again);
            Transcripts.Add (Item.Transcript, Again);
            Put_Record (Item, Handshake_Content, Again, Output, Last);
         end;
         Result := Success;
         return;
      end if;

      Transcripts.Add (Item.Transcript, Message);

      declare
         Shared : Rose.Crypto.X25519.Point;
         Valid  : Boolean;
         Hash   : Storage_Array (1 .. Hash_Length_Of (Item));
      begin
         Rose.Crypto.X25519.Shared_Secret
           (Item.Random.Private_Key, Answer.Key_Share, Shared, Valid);
         if not Valid then
            Result := Failure (Illegal_Parameter);
            return;
         end if;

         Key_Schedule.Start (Item.Schedule, Item.Suite);
         Key_Schedule.Add_Shared_Secret (Item.Schedule, Shared);
         Wipe (Shared);
         Transcripts.Current (Item.Transcript, Hash);
         Key_Schedule.Handshake_Traffic_Secrets
           (Item.Schedule, Hash,
            Item.Client_Secret (1 .. Hash'Length),
            Item.Server_Secret (1 .. Hash'Length));
      end;

      Records.Start
        (Item.Sending, Item.Suite,
         Item.Client_Secret (1 .. Hash_Length_Of (Item)));
      Records.Start
        (Item.Receiving, Item.Suite,
         Item.Server_Secret (1 .. Hash_Length_Of (Item)));
      Item.Stage := Wait_Encrypted_Extensions;
      Result := Success;
   end On_Server_Hello;

   ----------------------
   -- Process_Messages --
   ----------------------

   procedure Process_Messages
     (Item   : in out Connection;
      Output : in out Storage_Array;
      Last   : in out Storage_Offset;
      Result : out Outcome)
   is
   begin
      Result := Success;
      while Framing.Has_Message (Item.Messages) loop
         declare
            Kind   : constant Handshake_Type :=
                       Framing.Message_Kind (Item.Messages);
            Length : constant Storage_Count :=
                       Framing.Message_Length (Item.Messages);
         begin
            Framing.Take (Item.Messages, Item.Message (1 .. Length));

            declare
               Message : Storage_Array renames Item.Message (1 .. Length);
            begin
               case Item.Stage is
                  when Wait_Server_Hello =>
                     if Kind /= Server_Hello then
                        Result := Failure (Unexpected_Message);
                     else
                        On_Server_Hello
                          (Item, Message, Output, Last, Result);
                     end if;
                  when Wait_Encrypted_Extensions =>
                     if Kind /= Encrypted_Extensions then
                        Result := Failure (Unexpected_Message);
                     else
                        On_Encrypted_Extensions (Item, Message, Result);
                     end if;
                  when Wait_Certificate =>
                     if Kind = Certificate_Request then
                        On_Certificate_Request (Item, Message, Result);
                     elsif Kind = Certificate then
                        On_Certificate (Item, Length, Result);
                     else
                        Result := Failure (Unexpected_Message);
                     end if;
                  when Wait_Certificate_Verify =>
                     if Kind /= Certificate_Verify then
                        Result := Failure (Unexpected_Message);
                     else
                        On_Certificate_Verify (Item, Message, Result);
                     end if;
                  when Wait_Finished =>
                     if Kind /= Finished then
                        Result := Failure (Unexpected_Message);
                     elsif not Record_Ends_Here (Item) then
                        Result := Failure (Unexpected_Message);
                     else
                        On_Finished (Item, Message, Output, Last, Result);
                     end if;
                  when Connected =>
                     On_Post_Handshake
                       (Item, Message, Output, Last, Result);
               end case;
            end;
         end;

         exit when Result.Failed;
      end loop;
   end Process_Messages;

   ----------------
   -- Put_Record --
   ----------------

   procedure Put_Record
     (Item    : in out Connection;
      Kind    : Content_Type;
      Content : Storage_Array;
      Output  : in out Storage_Array;
      Last    : in out Storage_Offset)
   is
   begin
      if Records.Is_Started (Item.Sending) then
         declare
            Length : constant Storage_Count :=
                       Records.Sealed_Length (Content'Length, 0);
         begin
            Records.Seal
              (Item.Sending, Kind, Content, 0,
               Output (Last + 1 .. Last + Length));
            Last := Last + Length;
         end;
      else
         declare
            Header : Framing.Header_Bytes;
         begin
            Framing.Put_Header ((Kind, Content'Length), Header);
            Output (Last + 1 .. Last + Header'Length) := Header;
            Output (Last + Header'Length + 1
                    .. Last + Header'Length + Content'Length) := Content;
            Last := Last + Header'Length + Content'Length;
         end;
      end if;
   end Put_Record;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Item       : in out Connection;
      Data       : System.Storage_Elements.Storage_Array;
      Used       : out System.Storage_Elements.Storage_Count;
      Output     : out System.Storage_Elements.Storage_Array;
      Last       : out System.Storage_Elements.Storage_Offset;
      Plain      : out System.Storage_Elements.Storage_Array;
      Plain_Last : out System.Storage_Elements.Storage_Offset)
   is
      Result : Outcome;
   begin
      Output := (others => 0);
      Last := Output'First - 1;
      Plain_Last := Plain'First - 1;

      Framing.Feed (Item.Reader, Data, Used, Result);
      if Result.Failed then
         Fail (Item, Result.Alert, Output, Last);
         return;
      elsif not Framing.Has_Record (Item.Reader) then
         return;
      end if;

      declare
         Header : constant Framing.Record_Header :=
                    Framing.Header (Item.Reader);
         Raw    : constant Framing.Header_Bytes :=
                    Framing.Raw_Header (Item.Reader);
         Length : constant Storage_Count := Header.Length;
         Kind   : Content_Type := Header.Kind;
         Size   : Storage_Count := Length;
      begin
         Framing.Take (Item.Reader, Item.Fragment (1 .. Length));

         if Kind /= Application_Data_Content
           and then Length > Max_Plaintext_Length
         then

            --  Only a protected record may be longer than 2^14 bytes, by
            --  what protection adds (section 5.1, #2344).

            Fail (Item, Record_Overflow, Output, Last);
            return;
         end if;

         if Kind = Application_Data_Content then
            if not Records.Is_Started (Item.Receiving)
              or else Records.Is_Exhausted (Item.Receiving)
            then
               Fail (Item, Unexpected_Message, Output, Last);
               return;
            end if;

            Records.Open
              (Item.Receiving, Raw, Item.Fragment (1 .. Length),
               Kind, Size, Result);
            if Result.Failed then
               Fail (Item, Result.Alert, Output, Last);
               return;
            end if;

         elsif Kind = Change_Cipher_Spec_Content then

            --  A server in middlebox compatibility mode sends one, which
            --  is ignored until its Finished (section 5).

            if Item.Stage = Connected
              or else Length /= 1
              or else Item.Fragment (1) /= 1
              or else not Framing.Is_Empty (Item.Messages)
            then
               Fail (Item, Unexpected_Message, Output, Last);
            end if;
            return;

         elsif Records.Is_Started (Item.Receiving) then

            --  Only the ServerHello and alerts before it come unprotected.

            Fail (Item, Unexpected_Message, Output, Last);
            return;
         end if;

         if Kind /= Handshake_Content
           and then not Framing.Is_Empty (Item.Messages)
         then
            Fail (Item, Unexpected_Message, Output, Last);
            return;
         end if;

         if Kind = Handshake_Content then

            --  As much of the record as fits, then the whole messages
            --  that it completes, until it has all gone in: a record can
            --  end one long message and hold the next (#2344).

            declare
               Next  : Storage_Offset := 1;
               Taken : Storage_Count;
            begin
               loop
                  Framing.Add
                    (Item.Messages, Item.Fragment (Next .. Size), Taken,
                     Result);
                  Next := Next + Taken;
                  Item.Pending := Size - Next + 1;
                  exit when Result.Failed;
                  Process_Messages (Item, Output, Last, Result);
                  exit when Result.Failed or else Next > Size;
                  if Framing.Room (Item.Messages) = 0 then
                     Result := Failure (Internal_Error);
                     exit;
                  end if;
               end loop;
               Item.Pending := 0;
            end;
            if Result.Failed then
               Fail (Item, Result.Alert, Output, Last);
            end if;

         elsif Kind = Alert_Content then
            On_Alert (Item, Item.Fragment (1 .. Size), Output, Last);

         elsif Kind /= Application_Data_Content
           or else Item.Stage /= Connected
         then
            Fail (Item, Unexpected_Message, Output, Last);

         else
            Plain (Plain'First .. Plain'First + Size - 1) :=
              Item.Fragment (1 .. Size);
            Plain_Last := Plain'First + Size - 1;
         end if;
      end;
   end Receive;

   ----------
   -- Send --
   ----------

   procedure Send
     (Item   : in out Connection;
      Data   : System.Storage_Elements.Storage_Array;
      Output : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
   is
   begin
      Output := (others => 0);
      Last := Output'First - 1;

      if Records.Needs_Update (Item.Sending) then
         declare
            Update : Storage_Array (1 .. Framing.Key_Update_Length);
         begin
            Framing.Put_Key_Update (False, Update);
            Put_Record (Item, Handshake_Content, Update, Output, Last);
            Records.Update (Item.Sending);
         end;
      end if;

      Put_Record (Item, Application_Data_Content, Data, Output, Last);
   end Send;

   -----------------
   -- Send_Length --
   -----------------

   function Send_Length
     (Data_Length : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Count
   is
   begin
      return Records.Sealed_Length (Data_Length, 0)
        + Records.Sealed_Length (Framing.Key_Update_Length, 0);
   end Send_Length;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item    : in out Connection;
      Host    : String;
      Random  : Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean;
      Output  : out System.Storage_Elements.Storage_Array;
      Last    : out System.Storage_Elements.Storage_Offset)
   is
      Hello_Message : Storage_Array (1 .. Hello.Client_Hello_Length (Host, 0));
      Header        : Framing.Header_Bytes;
   begin
      Begin_Handshake (Item, Host, Random, Now, Trusted);
      Item.Replayed := False;
      Item.Offered := Own_Offers;
      Item.Offered_Count := Own_Offer_Count;

      Hello.Put_Client_Hello
        (Host, Random.Client_Random,
         Rose.Crypto.X25519.Public_Key (Random.Private_Key),
         (1 .. 0 => 0), Hello_Message);
      Transcripts.Add (Item.Transcript, Hello_Message);

      Output := (others => 0);
      Framing.Put_Header
        ((Handshake_Content, Hello_Message'Length), Header, Initial => True);
      Output (Output'First .. Output'First + Header'Length - 1) := Header;
      Output (Output'First + Header'Length
              .. Output'First + Header'Length + Hello_Message'Length - 1) :=
        Hello_Message;
      Last := Output'First + Header'Length + Hello_Message'Length - 1;
   end Start;

   ----------------------
   -- Start_From_Hello --
   ----------------------

   procedure Start_From_Hello
     (Item         : in out Connection;
      Host         : String;
      Random       : Randomness;
      Now          : Rose.DER.Seconds;
      Trusted      : Boolean;
      Client_Hello : System.Storage_Elements.Storage_Array;
      Output       : out System.Storage_Elements.Storage_Array;
      Last         : out System.Storage_Elements.Storage_Offset)
   is
      Header : Framing.Header_Bytes;
      Next   : Storage_Offset := Client_Hello'First + 4 + 2 + 32;
   begin
      Begin_Handshake (Item, Host, Random, Now, Trusted);
      Item.Replayed := True;
      Item.Offered_Count := 0;

      --  What the hello offered: skip its session ID, suites and
      --  compression methods, and list its extensions.

      Next := Next + 1 + Storage_Offset (Client_Hello (Next));
      Next := Next + 2 + Storage_Offset (Value_16 (Client_Hello, Next));
      Next := Next + 1 + Storage_Offset (Client_Hello (Next));
      Next := Next + 2;
      while Next + 3 <= Client_Hello'Last
        and then Item.Offered_Count < Max_Offered
      loop
         Item.Offered_Count := Item.Offered_Count + 1;
         Item.Offered (Item.Offered_Count) := Value_16 (Client_Hello, Next);
         Next := Next + 4
           + Storage_Offset (Value_16 (Client_Hello, Next + 2));
      end loop;

      Transcripts.Add (Item.Transcript, Client_Hello);

      Output := (others => 0);
      Framing.Put_Header
        ((Handshake_Content, Client_Hello'Length), Header, Initial => True);
      Output (Output'First .. Output'First + Header'Length - 1) := Header;
      Output (Output'First + Header'Length
              .. Output'First + Header'Length + Client_Hello'Length - 1) :=
        Client_Hello;
      Last := Output'First + Header'Length + Client_Hello'Length - 1;
   end Start_From_Hello;

   --------------
   -- Suite_Of --
   --------------

   function Suite_Of (Item : Connection) return Cipher_Suite is
   begin
      return Item.Suite;
   end Suite_Of;

end Rose.TLS.Client;
