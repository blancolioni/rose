private with Interfaces;

with System.Storage_Elements;

package Rose.Crypto.AES is

   --  AES encryption (FIPS 197) with 128-bit and 256-bit keys, for
   --  AES-GCM (#1857). Only encryption: CTR mode and GCM never decrypt
   --  a block.
   --
   --  It is bitsliced. Two blocks at a time are spread over eight 32-bit
   --  words, word J holding bit J of each of their 32 bytes, and the
   --  S-box is Boyar and Peralta's circuit of logic gates on those words.
   --  Nothing is looked up by the key or the data, and no branch depends
   --  on them, so it takes the same time whatever they are. Its working
   --  copies of the state are cleared before it returns, and Wipe clears
   --  an expanded key, so that they aren't left where a checkpoint would
   --  keep them.

   pragma Pure;

   Block_Length : constant := 16;

   subtype Block is
     System.Storage_Elements.Storage_Array (1 .. Block_Length);

   type Key_128 is new System.Storage_Elements.Storage_Array (1 .. 16);
   type Key_256 is new System.Storage_Elements.Storage_Array (1 .. 32);
   --  Types of their own, rather than subtypes, so that a call can be
   --  overloaded on the length of its key.

   type Expanded_Key is private;
   --  The round keys of one key, made by Expand.

   procedure Expand
     (K      : Key_128;
      Result : out Expanded_Key);

   procedure Expand
     (K      : Key_256;
      Result : out Expanded_Key);

   procedure Encrypt
     (Key  : Expanded_Key;
      Data : in out System.Storage_Elements.Storage_Array)
     with Pre => Data'Length mod Block_Length = 0;
   --  Encrypt each block of Data in place, two blocks at a time.

   procedure Wipe (Key : in out Expanded_Key)
     with No_Inline;
   --  Clear Key's round keys.

private

   type Sliced is array (0 .. 7) of Interfaces.Unsigned_32;
   --  Two blocks, bitsliced: bit P of word J is bit J of byte P, where
   --  bytes 0 to 15 are the first block and 16 to 31 the second.

   type Sliced_Keys is array (0 .. 14) of Sliced;
   --  Each round key, bitsliced into both blocks.

   type Expanded_Key is
      record
         Rounds : Natural range 0 .. 14 := 0;
         --  10 for a 128-bit key and 14 for a 256-bit one.
         Keys   : Sliced_Keys := (others => (others => 0));
      end record;

end Rose.Crypto.AES;
