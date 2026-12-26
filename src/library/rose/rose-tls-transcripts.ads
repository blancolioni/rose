private with Rose.Crypto.SHA_256;
private with Rose.Crypto.SHA_384;

with System.Storage_Elements;

package Rose.TLS.Transcripts is

   --  The transcript hash (RFC 8446, section 4.4.1): the hash of the
   --  handshake messages so far, each with its four-byte header, with the
   --  hash of the suite. A client sends its ClientHello before it knows
   --  the suite, so a transcript hashes with both until it is told which
   --  (#1863).

   pragma Pure;

   type Transcript is private;

   procedure Start (Item : out Transcript);
   --  A transcript of no messages, with neither hash chosen.

   procedure Add
     (Item    : in out Transcript;
      Message : System.Storage_Elements.Storage_Array);
   --  Add the bytes of Message, whole or a piece of it, in order.

   function Is_Chosen (Item : Transcript) return Boolean;

   procedure Choose
     (Item : in out Transcript;
      Hash : Hash_Algorithm)
     with Pre => not Is_Chosen (Item),
          Post => Is_Chosen (Item);
   --  Keep only the hash Hash, which is the suite's.

   function Hash_Of (Item : Transcript) return Hash_Algorithm
     with Pre => Is_Chosen (Item);

   procedure Current
     (Item   : Transcript;
      Result : out System.Storage_Elements.Storage_Array)
     with Pre => Is_Chosen (Item)
                 and then Result'Length
                   = Rose.Crypto.HKDF.Hash_Length (Hash_Of (Item));
   --  The hash of the messages added so far. More can be added after.

   procedure Restart_After_Retry (Item : in out Transcript)
     with Pre => Is_Chosen (Item);
   --  After a HelloRetryRequest, before it is added: the first
   --  ClientHello, which is all that has been added, is replaced by the
   --  message_hash message that holds its hash.

private

   type Transcript is
      record
         Chosen  : Boolean := False;
         Hash    : Hash_Algorithm := Rose.Crypto.HKDF.SHA_256;
         Hash256 : Rose.Crypto.SHA_256.Context;
         Hash384 : Rose.Crypto.SHA_384.Context;
         --  Both are updated until one is chosen.
      end record;

end Rose.TLS.Transcripts;
