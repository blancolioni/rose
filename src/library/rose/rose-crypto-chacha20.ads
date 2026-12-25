with Interfaces;
with System.Storage_Elements;

package Rose.Crypto.ChaCha20 is

   --  ChaCha20 (RFC 8439, sections 2.3 and 2.4): the block function and
   --  the stream cipher. It is the generator of the random driver (ADR
   --  0016, #1871), and the cipher of TLS's ChaCha20-Poly1305 (#1856).
   --
   --  It only adds, rotates and xors 32-bit words, and looks nothing up
   --  by the key or the data, so it takes the same time whatever they
   --  are. Its working copies of the key and the keystream are cleared
   --  before it returns, so that they aren't left on the stack, where a
   --  checkpoint would keep them (ADR 0016, section 2).

   pragma Pure;

   Key_Length   : constant := 32;
   Nonce_Length : constant := 12;
   Block_Length : constant := 64;

   subtype Key is
     System.Storage_Elements.Storage_Array (1 .. Key_Length);
   subtype Nonce is
     System.Storage_Elements.Storage_Array (1 .. Nonce_Length);
   subtype Block is
     System.Storage_Elements.Storage_Array (1 .. Block_Length);

   subtype Block_Counter is Interfaces.Unsigned_32;

   function Fits
     (Counter : Block_Counter;
      Length  : System.Storage_Elements.Storage_Count)
      return Boolean;
   --  True if Length bytes of keystream from block Counter need no block
   --  after the last that a 32-bit counter can number. The counter never
   --  wraps: RFC 8439 limits a message to 2 ** 32 blocks.

   procedure Block_Function
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Result  : out Block);
   --  The 64 bytes of keystream of block Counter (RFC 8439, 2.3).

   procedure Keystream
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Result  : out System.Storage_Elements.Storage_Array)
     with Pre => Fits (Counter, Result'Length);
   --  Result'Length bytes of keystream, from the start of block Counter.

   procedure Xor_Keystream
     (K       : Key;
      Counter : Block_Counter;
      N       : Nonce;
      Data    : in out System.Storage_Elements.Storage_Array)
     with Pre => Fits (Counter, Data'Length);
   --  Xor Data with the keystream from the start of block Counter (RFC
   --  8439, 2.4). It encrypts, and the same call decrypts.

end Rose.Crypto.ChaCha20;
