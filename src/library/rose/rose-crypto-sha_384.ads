private with Rose.Crypto.SHA_512_Core;

with System.Storage_Elements;

package Rose.Crypto.SHA_384 is

   --  SHA-384 (FIPS 180-4): SHA-512 from other starting values, cut to
   --  48 bytes. TLS's TLS_AES_256_GCM_SHA384 suite and certificates
   --  signed ecdsa-with-SHA384 use it (#1855).

   pragma Pure;

   Digest_Length : constant := 48;
   Block_Length  : constant := 128;

   subtype Digest is
     System.Storage_Elements.Storage_Array (1 .. Digest_Length);

   type Context is private;
   --  A hash being computed: Initialize, Update with the data, and then
   --  Finish.

   procedure Initialize (Item : out Context);

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array);

   procedure Finish
     (Item   : in out Context;
      Result : out Digest);

   function Hash
     (Data : System.Storage_Elements.Storage_Array)
      return Digest;

private

   type Context is
      record
         Core : Rose.Crypto.SHA_512_Core.Context;
      end record;

end Rose.Crypto.SHA_384;
