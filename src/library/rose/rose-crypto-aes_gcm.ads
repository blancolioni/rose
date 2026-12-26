with System.Storage_Elements;

with Rose.Crypto.AES;

package Rose.Crypto.AES_GCM is

   --  AES-GCM (NIST SP 800-38D) with 96-bit nonces and 128-bit tags: the
   --  AEAD of TLS's TLS_AES_128_GCM_SHA256 and TLS_AES_256_GCM_SHA384
   --  (#1857). Seal and Open have the same shape as ChaCha20_Poly1305's
   --  (#1856), so that TLS's record layer can call either.
   --
   --  It takes the same time whatever the key and the data are: AES is
   --  bitsliced (Rose.Crypto.AES), and GHASH multiplies in GF(2 ** 128)
   --  with integer multiplications of numbers whose bits are spread four
   --  apart, so that no carry reaches a bit that is kept, rather than
   --  with a table of multiples of the hash key.

   pragma Pure;

   Nonce_Length : constant := 12;
   Tag_Length   : constant := 16;

   subtype Key_128 is Rose.Crypto.AES.Key_128;
   subtype Key_256 is Rose.Crypto.AES.Key_256;

   subtype Nonce is
     System.Storage_Elements.Storage_Array (1 .. Nonce_Length);
   subtype Tag_Type is
     System.Storage_Elements.Storage_Array (1 .. Tag_Length);

   pragma Warnings (Off, "condition is always *");
   pragma Warnings (Off, "condition can only be False if invalid values*");
   function Fits
     (Length : System.Storage_Elements.Storage_Count)
      return Boolean
   is (Long_Long_Integer (Length) <= (2 ** 32 - 2) * 16);
   pragma Warnings (On, "condition is always *");
   pragma Warnings (On, "condition can only be False if invalid values*");
   --  True if a message of Length bytes is within GCM's limit of
   --  2 ** 32 - 2 blocks, so that the 32-bit block counter never wraps.
   --  On a 32-bit target no Storage_Count is that long, and the compiler
   --  says so; on a 64-bit one the limit is real.

   procedure Seal
     (K    : Key_128;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
     with Pre => Fits (Data'Length);

   procedure Seal
     (K    : Key_256;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
     with Pre => Fits (Data'Length);
   --  Encrypt Data in place, and make the Tag that authenticates it and
   --  AAD. A nonce must never be used twice with the same key.

   procedure Open
     (K     : Key_128;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
     with Pre => Fits (Data'Length);

   procedure Open
     (K     : Key_256;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
     with Pre => Fits (Data'Length);
   --  Check Tag against Data and AAD, and decrypt Data in place if it is
   --  right. Open checks the tag before it decrypts: when the tag is
   --  wrong, Valid is False, Data is left as it was, and no plaintext is
   --  released.

end Rose.Crypto.AES_GCM;
