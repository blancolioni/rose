with System.Storage_Elements;

with Rose.Crypto.ChaCha20;
with Rose.Crypto.Poly1305;

package Rose.Crypto.ChaCha20_Poly1305 is

   --  AEAD_CHACHA20_POLY1305 (RFC 8439, section 2.8): TLS 1.3's
   --  TLS_CHACHA20_POLY1305_SHA256 (#1856), the suite Rose offers first.
   --  Like ChaCha20 and Poly1305, it takes the same time whatever the key
   --  and the data are.
   --
   --  Seal and Open have the same form as Rose.Crypto.AES_GCM's (#1857),
   --  so that TLS's record layer (#1863) can pick either by the suite.

   pragma Pure;

   Key_Length   : constant := Rose.Crypto.ChaCha20.Key_Length;
   Nonce_Length : constant := Rose.Crypto.ChaCha20.Nonce_Length;
   Tag_Length   : constant := Rose.Crypto.Poly1305.Tag_Length;

   subtype Key is Rose.Crypto.ChaCha20.Key;
   subtype Nonce is Rose.Crypto.ChaCha20.Nonce;
   subtype Tag_Type is Rose.Crypto.Poly1305.Tag_Type;

   function Fits
     (Length : System.Storage_Elements.Storage_Count)
      return Boolean
   is (Rose.Crypto.ChaCha20.Fits (1, Length));
   --  True if a message of Length bytes can be sealed: its keystream
   --  starts at block 1, and the 32-bit block counter must not wrap.

   procedure Seal
     (K    : Key;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
     with Pre => Fits (Data'Length);
   --  Encrypt Data in place, and make the Tag of AAD and the ciphertext.
   --  A nonce must never seal two messages with the same key.

   procedure Open
     (K     : Key;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
     with Pre => Fits (Data'Length);
   --  Check Tag against AAD and the ciphertext in Data, and only if it is
   --  right, decrypt Data in place and make Valid True. If it is wrong,
   --  Valid is False and Data is left as it was, so that no plaintext of
   --  a forged message is released.

end Rose.Crypto.ChaCha20_Poly1305;
