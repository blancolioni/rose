with System.Storage_Elements;

with Rose.Crypto.SHA_256;
with Rose.Packages.Versions;

--  A package's signature (ADR 0077, section 1, as amended by #2071): the
--  archive's "signature" entry, 96 bytes, which are the key id, then r
--  and s of an ECDSA P-256 signature of the manifest's text with SHA-256,
--  32 bytes each, big-endian. The key id is the SHA-256 of the signing
--  key's public point, as 64 bytes, x and then y, and says which trusted
--  key to verify with.
--
--  A key is a test key, a release key or a nightly key (ADR 0077,
--  sections 7 and 9; #2387). A test key signs any version. A release key
--  never signs a -dev version, nightly or not, and a nightly key signs
--  only nightly versions, -dev.YYYYMMDD.

package Rose.Packages.Signatures is

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   Signature_Length : constant := 96;
   Point_Length     : constant := 64;

   subtype Public_Point is
     System.Storage_Elements.Storage_Array (1 .. Point_Length);
   --  x and then y, each 32 bytes, big-endian

   type Key_Use is (Test_Key, Release_Key, Nightly_Key);

   type Trusted_Key is
      record
         Point  : Public_Point;
         Use_As : Key_Use;
      end record;

   type Trusted_Key_Array is array (Positive range <>) of Trusted_Key;

   function Key_Id (Point : Public_Point) return Rose.Crypto.SHA_256.Digest;

   function Signer
     (Signature : System.Storage_Elements.Storage_Array;
      Keys      : Trusted_Key_Array)
      return Natural
     with Post => Signer'Result = 0 or else Signer'Result in Keys'Range;
   --  The index in Keys of the key whose id Signature gives, or 0 if
   --  Signature isn't Signature_Length bytes long or none has it

   type Check_Result is
     (Verified,
      Wrong_Length,                  --  not Signature_Length bytes
      Untrusted_Key,                 --  by a key that Keys doesn't have
      Not_Verified,                  --  doesn't verify with that key
      Development_By_Release_Key,    --  a -dev version, by a release key
      Not_Nightly_By_Nightly_Key);   --  another version, by a nightly key

   function Check
     (Manifest_Text : String;
      Signature     : System.Storage_Elements.Storage_Array;
      Keys          : Trusted_Key_Array;
      Kind          : Rose.Packages.Versions.Version_Kind)
      return Check_Result;
   --  Whether Signature is a signature of Manifest_Text by one of Keys,
   --  for a manifest whose version is of Kind

   function Verify
     (Text      : String;
      Signature : System.Storage_Elements.Storage_Array;
      Keys      : Trusted_Key_Array)
      return Check_Result
     with Post => Verify'Result in
       Verified | Wrong_Length | Untrusted_Key | Not_Verified;
   --  Whether Signature is a signature of Text by one of Keys, whatever
   --  the key's use: an index's signature (Indexes; #2388), or the first
   --  part of Check

end Rose.Packages.Signatures;
