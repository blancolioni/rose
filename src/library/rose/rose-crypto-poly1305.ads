private with Interfaces;

with System.Storage_Elements;

package Rose.Crypto.Poly1305 is

   --  Poly1305 (RFC 8439, section 2.5): a one-time authenticator. A key
   --  must never authenticate two messages; ChaCha20-Poly1305 (#1856)
   --  makes a new one from ChaCha20 for each.
   --
   --  It works in five 26-bit limbs with 64-bit products, and makes the
   --  final reduction with masks rather than a branch, so it takes the
   --  same time whatever the key and the message are. Finish clears the
   --  context, so that the key isn't left where a checkpoint would keep
   --  it.

   pragma Pure;

   Key_Length   : constant := 32;
   Tag_Length   : constant := 16;
   Block_Length : constant := 16;

   subtype Key is
     System.Storage_Elements.Storage_Array (1 .. Key_Length);
   subtype Tag_Type is
     System.Storage_Elements.Storage_Array (1 .. Tag_Length);

   type Context is private;
   --  A tag being computed: Initialize with the key, Update with the
   --  message, and then Finish.

   procedure Initialize
     (Item : out Context;
      K    : Key);

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array);

   procedure Pad (Item : in out Context);
   --  Add zeros to the message up to the end of a 16-byte block, if it
   --  doesn't end on one: RFC 8439's pad16 (section 2.8).

   procedure Finish
     (Item   : in out Context;
      Result : out Tag_Type);
   --  Result is the tag of the message, and Item is cleared.

   function Authenticate
     (K       : Key;
      Message : System.Storage_Elements.Storage_Array)
      return Tag_Type;

private

   type Limbs is array (0 .. 4) of Interfaces.Unsigned_32;
   --  A number below about 2 ** 131, in limbs of 26 bits and a little
   --  more, least significant first.

   type Words is array (0 .. 3) of Interfaces.Unsigned_32;

   type Context is
      record
         R      : Limbs := (others => 0);
         --  The clamped first half of the key.
         S      : Words := (others => 0);
         --  The second half, added at the end.
         H      : Limbs := (others => 0);
         --  The accumulator.
         Buffer : System.Storage_Elements.Storage_Array
                    (1 .. Block_Length) := (others => 0);
         Filled : System.Storage_Elements.Storage_Count := 0;
         --  Buffer (1 .. Filled) is the start of a block not yet added.
      end record;

end Rose.Crypto.Poly1305;
