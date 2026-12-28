with System.Storage_Elements;

package Rose.Crypto.RSA is

   --  Verifying RSA signatures (RFC 8017, #1859): PKCS #1 v1.5, which
   --  signs certificates (sha256WithRSAEncryption and the like), and PSS,
   --  which signs TLS 1.3's CertificateVerify (rsa_pss_rsae_*). Only
   --  verification: everything here is public.
   --
   --  A key is its modulus and public exponent, as unsigned big-endian
   --  bytes, from which leading zeros may be missing or present. The
   --  modulus has 2048 to 4096 bits; the exponent is odd, above 1, below
   --  the modulus and has at most 33 bits, which every exponent in use
   --  has, 65537 among them: a longer one would only make each check
   --  slower (#2343). A key outside that verifies nothing.
   --
   --  A signature is exactly as long as the modulus, in bytes. Each check
   --  builds or decodes the one encoding that RFC 8017 allows, and
   --  rejects any other, however nearly right.

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   Min_Modulus_Bits : constant := 2048;
   Max_Modulus_Bits : constant := 4096;
   Max_Exponent_Bits : constant := 33;

   type Hash_Algorithm is (SHA_256, SHA_384, SHA_512);

   function Digest_Length
     (Hash : Hash_Algorithm)
      return System.Storage_Elements.Storage_Count
   is (case Hash is
          when SHA_256 => 32,
          when SHA_384 => 48,
          when SHA_512 => 64);

   function Verify_PKCS1
     (Modulus   : System.Storage_Elements.Storage_Array;
      Exponent  : System.Storage_Elements.Storage_Array;
      Hash      : Hash_Algorithm;
      Digest    : System.Storage_Elements.Storage_Array;
      Signature : System.Storage_Elements.Storage_Array)
      return Boolean
     with Pre => Digest'Length = Digest_Length (Hash);
   --  True if Signature is the RSASSA-PKCS1-v1_5 signature of a message
   --  whose Hash is Digest. The DigestInfo must be the DER one, with the
   --  NULL parameters.

   function Verify_PSS
     (Modulus   : System.Storage_Elements.Storage_Array;
      Exponent  : System.Storage_Elements.Storage_Array;
      Hash      : Hash_Algorithm;
      Digest    : System.Storage_Elements.Storage_Array;
      Signature : System.Storage_Elements.Storage_Array)
      return Boolean
     with Pre => Digest'Length = Digest_Length (Hash);
   --  True if Signature is the RSASSA-PSS signature of a message whose
   --  Hash is Digest, with MGF1 on the same hash and a salt as long as
   --  the digest, as TLS 1.3 requires.

end Rose.Crypto.RSA;
