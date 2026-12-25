with System.Storage_Elements;

package Rose.Crypto.HKDF is

   --  HKDF (RFC 5869) with HMAC-SHA-256 or HMAC-SHA-384: what TLS 1.3
   --  derives its secrets with (RFC 8446, section 7.1; #1855).

   pragma Pure;

   use type System.Storage_Elements.Storage_Offset;

   type Hash_Algorithm is (SHA_256, SHA_384);

   function Hash_Length
     (Hash : Hash_Algorithm)
      return System.Storage_Elements.Storage_Count
   is (case Hash is
          when SHA_256 => 32,
          when SHA_384 => 48);

   function Can_Expand
     (Hash   : Hash_Algorithm;
      Length : System.Storage_Elements.Storage_Count)
      return Boolean
   is (Length <= 255 * Hash_Length (Hash));
   --  True if Expand can make Length bytes: RFC 5869 numbers the blocks
   --  of output in one byte.

   procedure Extract
     (Hash             : Hash_Algorithm;
      Salt             : System.Storage_Elements.Storage_Array;
      Key_Material     : System.Storage_Elements.Storage_Array;
      Pseudorandom_Key : out System.Storage_Elements.Storage_Array)
     with Pre => Pseudorandom_Key'Length = Hash_Length (Hash);
   --  HKDF-Extract: Pseudorandom_Key is HMAC-Hash with the key Salt of
   --  Key_Material. An empty Salt is the same as Hash_Length zeros, which
   --  is what RFC 5869 says it stands for, because HMAC pads a short key
   --  with zeros.

   procedure Expand
     (Hash             : Hash_Algorithm;
      Pseudorandom_Key : System.Storage_Elements.Storage_Array;
      Info             : System.Storage_Elements.Storage_Array;
      Result           : out System.Storage_Elements.Storage_Array)
     with Pre => Pseudorandom_Key'Length >= Hash_Length (Hash)
                 and then Can_Expand (Hash, Result'Length);
   --  HKDF-Expand: Result is the first Result'Length bytes of
   --  T(1) | T(2) | ..., where T(I) is HMAC-Hash with the key
   --  Pseudorandom_Key of T(I - 1) | Info | I, and T(0) is empty.

end Rose.Crypto.HKDF;
