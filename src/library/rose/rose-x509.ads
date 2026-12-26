with System.Storage_Elements;

with Rose.DER;

package Rose.X509
  with Pure, SPARK_Mode
is

   --  Decoding X.509 certificates (RFC 5280, #1861, ADR 0071), for TLS's
   --  path validation (#1862). Decode checks that a certificate is well
   --  formed, in DER, and finds its fields in place: a field that is bytes
   --  is a Slice of the certificate. It checks nothing that needs another
   --  certificate, a clock or a host name: that is #1862's.
   --
   --  The algorithms are the ones ADR 0071 accepts: RSA (PKCS #1 v1.5 and
   --  PSS) and ECDSA on P-256 and P-384, with SHA-256, SHA-384 and SHA-512.
   --  A certificate signed with any other algorithm, or with a key of any
   --  other kind, still decodes: its Algorithm or Public_Key is Unknown,
   --  and nothing can be verified with it.
   --
   --  Of the extensions, Decode reads basicConstraints, keyUsage,
   --  extendedKeyUsage, subjectAltName and the key identifiers. A critical
   --  extension that it doesn't read sets Unknown_Critical, so that path
   --  validation can refuse the certificate; one that isn't critical is
   --  skipped. The same extension twice is an error.
   --
   --  Name constraints and the policy extensions that constrain a path
   --  (nameConstraints, policyConstraints, policyMappings and
   --  inhibitAnyPolicy) set Has_Unsupported_Constraint, critical or not:
   --  path validation doesn't apply them (ADR 0071), so a chain with one
   --  fails rather than passing unchecked.

   use System.Storage_Elements;

   type Slice is
      record
         First : Rose.DER.Index := 1;
         Last  : Rose.DER.Index := 0;
      end record;
   --  The bytes First .. Last of the certificate; none when Last is
   --  First - 1.

   function Is_Empty (Item : Slice) return Boolean
   is (Item.Last < Item.First);

   type Signature_Algorithm is
     (Unknown,
      RSA_PKCS1_SHA256, RSA_PKCS1_SHA384, RSA_PKCS1_SHA512,
      RSA_PSS_SHA256, RSA_PSS_SHA384, RSA_PSS_SHA512,
      ECDSA_SHA256, ECDSA_SHA384);
   --  RSA_PSS is RSASSA-PSS with MGF1 on the same hash, a salt as long as
   --  the digest and the usual trailer: what RFC 8446 calls rsa_pss_pss_*,
   --  and the only PSS parameters that certificates use.

   type Key_Kind is (Unknown, RSA, EC_P256, EC_P384);

   type Key_Usage_Bit is
     (Digital_Signature, Non_Repudiation, Key_Encipherment,
      Data_Encipherment, Key_Agreement, Key_Cert_Sign, CRL_Sign,
      Encipher_Only, Decipher_Only);

   type Key_Usages is array (Key_Usage_Bit) of Boolean;

   type Certificate is
      record
         Version                    : Positive range 1 .. 3 := 1;
         Serial                     : Slice;
         To_Be_Signed               : Slice;
         Algorithm                  : Signature_Algorithm := Unknown;
         Signature                  : Slice;
         Issuer                     : Slice;
         Subject                    : Slice;
         Not_Before                 : Rose.DER.Seconds := 0;
         Not_After                  : Rose.DER.Seconds := 0;
         Public_Key_Info            : Slice;
         Public_Key                 : Key_Kind := Unknown;
         Modulus                    : Slice;
         Exponent                   : Slice;
         Point                      : Slice;
         Has_Basic_Constraints      : Boolean := False;
         Is_CA                      : Boolean := False;
         Has_Path_Length            : Boolean := False;
         Path_Length                : Natural := 0;
         Has_Key_Usage              : Boolean := False;
         Key_Usage                  : Key_Usages := (others => False);
         Has_Extended_Key_Usage     : Boolean := False;
         Server_Auth                : Boolean := False;
         Any_Extended_Key_Usage     : Boolean := False;
         Has_Alt_Names              : Boolean := False;
         Alt_Names                  : Slice;
         Has_Subject_Key_Id         : Boolean := False;
         Subject_Key_Id             : Slice;
         Has_Authority_Key_Id       : Boolean := False;
         Authority_Key_Id           : Slice;
         Unknown_Critical           : Boolean := False;
         Has_Unsupported_Constraint : Boolean := False;
      end record;
   --  To_Be_Signed is the bytes that Signature signs, tag and length
   --  included. Signature is the signature's bytes, in the form its
   --  algorithm gives: as long as the modulus for RSA, and DER's
   --  SEQUENCE { r, s } for ECDSA. Issuer and Subject are the whole of
   --  each name, tag and length included, to compare as bytes.
   --  Public_Key_Info is the whole SubjectPublicKeyInfo, as a key is
   --  pinned. Modulus and Exponent, for an RSA key, are the integers'
   --  bytes, a leading zero included; Point, for an EC key, is an
   --  uncompressed point, 04 then X then Y: the forms that Rose.Crypto.RSA
   --  and Rose.Crypto.ECDSA take. Alt_Names is the contents of the
   --  subjectAltName, which First_Alt_Name and Next_Alt_Name read. A key
   --  identifier is the identifier's bytes.

   type Status is
     (Valid,
      Truncated, Not_DER, Unsupported_Encoding, Bad_Structure,
      Trailing_Data,
      Bad_Version, Bad_Serial, Bad_Algorithm, Algorithm_Mismatch,
      Bad_Name, Bad_Time, Bad_Key, Bad_Extension, Duplicate_Extension,
      Bad_Signature);
   --  Why a certificate didn't decode. Truncated, Not_DER and
   --  Unsupported_Encoding are Rose.DER's (an element that runs past its
   --  parent, a form that DER doesn't allow, a length or tag too large),
   --  wherever in the certificate they are; Bad_Structure is an element
   --  that isn't what RFC 5280 puts there. Trailing_Data is bytes after
   --  the certificate. Algorithm_Mismatch is a signature algorithm that
   --  isn't the one named inside what it signs. The rest are a field that
   --  is well formed DER but not a valid value for that field.

   function Is_Within (Data : Storage_Array) return Boolean
   is (Data'First > -Rose.DER.Max_Offset
       and then Data'Last < Rose.DER.Max_Offset);

   procedure Decode
     (Data   : Storage_Array;
      Cert   : out Certificate;
      Result : out Status)
     with Pre => Is_Within (Data);
   --  Decode the certificate that is the whole of Data. If Result isn't
   --  Valid, Cert says nothing.

   type Alt_Name_Kind is (DNS_Name, IP_Address, Other_Name);

   type Alt_Name_Cursor is private;

   function First_Alt_Name (Cert : Certificate) return Alt_Name_Cursor;

   procedure Next_Alt_Name
     (Data   : Storage_Array;
      Cert   : Certificate;
      Cursor : in out Alt_Name_Cursor;
      Kind   : out Alt_Name_Kind;
      Value  : out Slice;
      Found  : out Boolean)
     with Pre => Is_Within (Data);
   --  The next of Cert's alternative names, from Data, the bytes it was
   --  decoded from: a host name in ASCII, an IP address of four or sixteen
   --  bytes, or another kind, which Value doesn't hold. Found is False
   --  after the last.

private

   type Alt_Name_Cursor is
      record
         Next : Rose.DER.Index := 1;
      end record;

end Rose.X509;
