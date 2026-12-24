with System.Storage_Elements;

package Rose.Crypto.ECDSA is

   --  Verifying ECDSA signatures (FIPS 186-5, #1860) on the curves P-256
   --  and P-384 (SEC 2's secp256r1 and secp384r1): certificate chains such
   --  as rose-os.org's, TLS 1.3's ecdsa_secp256r1_sha256 and
   --  ecdsa_secp384r1_sha384, and package signatures (ADR 0077). Only
   --  verification: everything here is public, and nothing takes the same
   --  time whatever the values.
   --
   --  A public key is an uncompressed SEC 1 point: 04, then X and then Y,
   --  each as long as the curve's coordinates. A key that is not one, or
   --  whose point is not on the curve, verifies nothing.
   --
   --  The caller hashes the message, with whatever hash goes with the
   --  signature, and passes the digest. A digest longer than the curve's
   --  order is cut to the order's length, as FIPS 186-5 says.

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   type Curve is (P_256, P_384);

   function Coordinate_Length
     (On : Curve)
      return System.Storage_Elements.Storage_Count
   is (case On is
          when P_256 => 32,
          when P_384 => 48);
   --  The length of a coordinate, and of r and of s, in bytes.

   function Verify
     (On         : Curve;
      Public_Key : System.Storage_Elements.Storage_Array;
      Digest     : System.Storage_Elements.Storage_Array;
      Signature  : System.Storage_Elements.Storage_Array)
      return Boolean
     with Pre => Digest'Length > 0;
   --  True if Signature, r and then s, each Coordinate_Length bytes long
   --  (IEEE P1363's form), is a signature of Digest by Public_Key on the
   --  curve On.

   function Verify_DER
     (On         : Curve;
      Public_Key : System.Storage_Elements.Storage_Array;
      Digest     : System.Storage_Elements.Storage_Array;
      Signature  : System.Storage_Elements.Storage_Array)
      return Boolean
     with Pre => Digest'Length > 0;
   --  As Verify, for a Signature in DER, the form that X.509 and TLS use:
   --  SEQUENCE { INTEGER r, INTEGER s }. Anything other than the one DER
   --  encoding fails: BER lengths, integers with needless leading bytes
   --  or a sign bit set, and bytes left over.

end Rose.Crypto.ECDSA;
