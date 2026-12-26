with Interfaces;
with System.Storage_Elements;

with Rose.Crypto.HKDF;

package Rose.TLS is

   --  TLS 1.3 (RFC 8446) for a client, as a library that does no I/O
   --  (ADR 0071): it is given the bytes that arrived, and gives back the
   --  bytes to send, so that all of it can be tested on the host. Its
   --  children are the transcript hash, the key schedule, the framing of
   --  records and handshake messages, and alerts (#1863).

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   subtype Hash_Algorithm is Rose.Crypto.HKDF.Hash_Algorithm;

   type Cipher_Suite is
     (ChaCha20_Poly1305_SHA256,
      AES_128_GCM_SHA256,
      AES_256_GCM_SHA384);
   --  The suites Rose offers, in the order it prefers them (ADR 0071,
   --  section 6).

   function Suite_Code
     (Suite : Cipher_Suite)
      return Interfaces.Unsigned_16
   is (case Suite is
          when AES_128_GCM_SHA256       => 16#1301#,
          when AES_256_GCM_SHA384       => 16#1302#,
          when ChaCha20_Poly1305_SHA256 => 16#1303#);
   --  The suite's number on the wire (section B.4).

   function Is_Suite_Code
     (Code : Interfaces.Unsigned_16)
      return Boolean;
   --  True if Code is the number of one of the suites Rose offers.

   function Suite_Of
     (Code : Interfaces.Unsigned_16)
      return Cipher_Suite
     with Pre => Is_Suite_Code (Code);

   function Hash_Of
     (Suite : Cipher_Suite)
      return Hash_Algorithm
   is (case Suite is
          when ChaCha20_Poly1305_SHA256
             | AES_128_GCM_SHA256 => Rose.Crypto.HKDF.SHA_256,
          when AES_256_GCM_SHA384 => Rose.Crypto.HKDF.SHA_384);
   --  The hash of the suite's transcript and key schedule.

   function Hash_Length
     (Suite : Cipher_Suite)
      return System.Storage_Elements.Storage_Count
   is (Rose.Crypto.HKDF.Hash_Length (Hash_Of (Suite)));

   function Key_Length
     (Suite : Cipher_Suite)
      return System.Storage_Elements.Storage_Count
   is (case Suite is
          when AES_128_GCM_SHA256 => 16,
          when ChaCha20_Poly1305_SHA256
             | AES_256_GCM_SHA384 => 32);
   --  The length of the suite's AEAD key.

   Max_Hash_Length : constant := 48;
   Max_Key_Length  : constant := 32;
   IV_Length       : constant := 12;
   Tag_Length      : constant := 16;
   --  Every suite has a 12-byte nonce, made from its IV, and a 16-byte
   --  tag (section 5.3).

   Record_Header_Length    : constant := 5;
   Max_Plaintext_Length    : constant := 2 ** 14;
   Max_Ciphertext_Length   : constant := 2 ** 14 + 256;
   Max_Record_Length       : constant :=
                               Record_Header_Length + Max_Ciphertext_Length;
   Handshake_Header_Length : constant := 4;
   --  The limits of section 5.1 and 5.2: a record's fragment holds at
   --  most Max_Plaintext_Length bytes of plaintext, and a protected one
   --  at most Max_Ciphertext_Length bytes.

   type Content_Type is new System.Storage_Elements.Storage_Element;
   --  The type of a record (section 5.1). Others than these can arrive,
   --  and are refused.

   Invalid_Content            : constant Content_Type := 0;
   Change_Cipher_Spec_Content : constant Content_Type := 20;
   Alert_Content              : constant Content_Type := 21;
   Handshake_Content          : constant Content_Type := 22;
   Application_Data_Content   : constant Content_Type := 23;

   type Handshake_Type is new System.Storage_Elements.Storage_Element;
   --  The type of a handshake message (section 4).

   Client_Hello         : constant Handshake_Type := 1;
   Server_Hello         : constant Handshake_Type := 2;
   New_Session_Ticket   : constant Handshake_Type := 4;
   End_Of_Early_Data    : constant Handshake_Type := 5;
   Encrypted_Extensions : constant Handshake_Type := 8;
   Certificate          : constant Handshake_Type := 11;
   Certificate_Request  : constant Handshake_Type := 13;
   Certificate_Verify   : constant Handshake_Type := 15;
   Finished             : constant Handshake_Type := 20;
   Key_Update           : constant Handshake_Type := 24;
   Message_Hash         : constant Handshake_Type := 254;

   type Alert_Description is new System.Storage_Elements.Storage_Element;
   --  What an alert says (section 6). An alert that arrives can say
   --  something that isn't named here.

   Close_Notify                    : constant Alert_Description := 0;
   Unexpected_Message              : constant Alert_Description := 10;
   Bad_Record_MAC                  : constant Alert_Description := 20;
   Record_Overflow                 : constant Alert_Description := 22;
   Handshake_Failure               : constant Alert_Description := 40;
   Bad_Certificate                 : constant Alert_Description := 42;
   Unsupported_Certificate         : constant Alert_Description := 43;
   Certificate_Revoked             : constant Alert_Description := 44;
   Certificate_Expired             : constant Alert_Description := 45;
   Certificate_Unknown             : constant Alert_Description := 46;
   Illegal_Parameter               : constant Alert_Description := 47;
   Unknown_CA                      : constant Alert_Description := 48;
   Access_Denied                   : constant Alert_Description := 49;
   Decode_Error                    : constant Alert_Description := 50;
   Decrypt_Error                   : constant Alert_Description := 51;
   Protocol_Version                : constant Alert_Description := 70;
   Insufficient_Security           : constant Alert_Description := 71;
   Internal_Error                  : constant Alert_Description := 80;
   Inappropriate_Fallback          : constant Alert_Description := 86;
   User_Canceled                   : constant Alert_Description := 90;
   Missing_Extension               : constant Alert_Description := 109;
   Unsupported_Extension           : constant Alert_Description := 110;
   Unrecognized_Name               : constant Alert_Description := 112;
   Bad_Certificate_Status_Response : constant Alert_Description := 113;
   Unknown_PSK_Identity            : constant Alert_Description := 115;
   Certificate_Required            : constant Alert_Description := 116;
   No_Application_Protocol         : constant Alert_Description := 120;

   type Outcome (Failed : Boolean := False) is
      record
         case Failed is
            when False =>
               null;
            when True =>
               Alert : Alert_Description;
               --  The alert to send the peer before closing.
         end case;
      end record;
   --  What became of bytes that arrived: they were taken, or the
   --  connection fails, and the peer is told why with Alert.

   Success : constant Outcome := (Failed => False);

   function Failure
     (Alert : Alert_Description)
      return Outcome
   is ((Failed => True, Alert => Alert));

   procedure Wipe
     (Item : in out System.Storage_Elements.Storage_Array)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again: for secrets
   --  that are done with.

end Rose.TLS;
