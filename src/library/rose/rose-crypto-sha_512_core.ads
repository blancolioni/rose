with Interfaces;
with System.Storage_Elements;

private package Rose.Crypto.SHA_512_Core is

   --  The hash that SHA-512 and SHA-384 share (FIPS 180-4, 6.4 and 6.5).
   --  They differ only in the state they start from and in how much of
   --  the final state is the digest.

   pragma Pure;

   Block_Length : constant := 128;

   type State_Array is array (0 .. 7) of Interfaces.Unsigned_64;

   type Context is
      record
         State  : State_Array := (others => 0);
         Block  : System.Storage_Elements.Storage_Array (1 .. Block_Length) :=
                    (others => 0);
         Filled : System.Storage_Elements.Storage_Count := 0;
         Length : Interfaces.Unsigned_64 := 0;
         --  The number of bytes hashed so far. FIPS 180-4 allows up to
         --  2 ** 128 bits, which no caller here comes near.
      end record;

   procedure Initialize
     (Item    : out Context;
      Initial : State_Array);

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array);

   procedure Finish
     (Item   : in out Context;
      Result : out System.Storage_Elements.Storage_Array)
     with Pre => Result'Length <= 64 and then Result'Length mod 8 = 0;
   --  Pad the message and hash the last block; Result is the first
   --  Result'Length bytes of the state, big-endian.

end Rose.Crypto.SHA_512_Core;
