with System.Storage_Elements;

package Rose.TLS.Key_Schedule is

   --  The key schedule of RFC 8446, section 7: the secrets of a
   --  handshake with no pre-shared key, the traffic keys and IVs made
   --  from them, the keys of the Finished messages, and the next traffic
   --  secret for a KeyUpdate (#1863). Secrets are as long as the suite's
   --  hash.

   pragma Pure;

   Max_Label_Length : constant := 255 - 6;
   --  A label is given without its "tls13 " prefix, and the whole must
   --  fit in a byte.

   procedure Expand_Label
     (Hash    : Hash_Algorithm;
      Secret  : System.Storage_Elements.Storage_Array;
      Label   : String;
      Context : System.Storage_Elements.Storage_Array;
      Result  : out System.Storage_Elements.Storage_Array)
     with Pre => Secret'Length = Rose.Crypto.HKDF.Hash_Length (Hash)
                 and then Label'Length <= Max_Label_Length
                 and then Context'Length <= 255
                 and then Result'Length <= 2 ** 16 - 1
                 and then Rose.Crypto.HKDF.Can_Expand
                            (Hash, Result'Length);
   --  HKDF-Expand-Label (section 7.1): HKDF-Expand of Secret with the
   --  HkdfLabel of Result'Length, "tls13 " & Label and Context.

   procedure Derive_Secret
     (Hash            : Hash_Algorithm;
      Secret          : System.Storage_Elements.Storage_Array;
      Label           : String;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Result          : out System.Storage_Elements.Storage_Array)
     with Pre => Secret'Length = Rose.Crypto.HKDF.Hash_Length (Hash)
                 and then Label'Length <= Max_Label_Length
                 and then Transcript_Hash'Length = Secret'Length
                 and then Result'Length = Secret'Length;
   --  Derive-Secret (section 7.1), given the transcript hash of the
   --  messages rather than the messages.

   type Stage is (Early, Handshake, Master, Cleared);
   --  Which secret a schedule holds: the early secret, the handshake
   --  secret once the shared secret is added, the master secret, and
   --  none once cleared.

   type Schedule is private;

   function Current_Stage (Item : Schedule) return Stage;

   function Suite_Of (Item : Schedule) return Cipher_Suite;

   procedure Start
     (Item  : out Schedule;
      Suite : Cipher_Suite)
     with Post => Current_Stage (Item) = Early
                  and then Suite_Of (Item) = Suite;
   --  The early secret of a handshake with no pre-shared key.

   procedure Add_Shared_Secret
     (Item          : in out Schedule;
      Shared_Secret : System.Storage_Elements.Storage_Array)
     with Pre  => Current_Stage (Item) = Early,
          Post => Current_Stage (Item) = Handshake;
   --  The handshake secret, from the (EC)DHE shared secret.

   procedure Handshake_Traffic_Secrets
     (Item            : Schedule;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Client          : out System.Storage_Elements.Storage_Array;
      Server          : out System.Storage_Elements.Storage_Array)
     with Pre => Current_Stage (Item) = Handshake
                 and then Transcript_Hash'Length
                   = Hash_Length (Suite_Of (Item))
                 and then Client'Length = Hash_Length (Suite_Of (Item))
                 and then Server'Length = Hash_Length (Suite_Of (Item));
   --  The traffic secrets of the handshake, with the transcript hash of
   --  ClientHello to ServerHello.

   procedure Derive_Master_Secret (Item : in out Schedule)
     with Pre  => Current_Stage (Item) = Handshake,
          Post => Current_Stage (Item) = Master;

   procedure Application_Traffic_Secrets
     (Item            : Schedule;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Client          : out System.Storage_Elements.Storage_Array;
      Server          : out System.Storage_Elements.Storage_Array)
     with Pre => Current_Stage (Item) = Master
                 and then Transcript_Hash'Length
                   = Hash_Length (Suite_Of (Item))
                 and then Client'Length = Hash_Length (Suite_Of (Item))
                 and then Server'Length = Hash_Length (Suite_Of (Item));
   --  The first traffic secrets of the application data, with the
   --  transcript hash of ClientHello to the server's Finished.

   procedure Clear (Item : in out Schedule)
     with Post => Current_Stage (Item) = Cleared;
   --  Wipe the secret, once the traffic secrets are made.

   procedure Traffic_Keys
     (Suite          : Cipher_Suite;
      Traffic_Secret : System.Storage_Elements.Storage_Array;
      Key            : out System.Storage_Elements.Storage_Array;
      IV             : out System.Storage_Elements.Storage_Array)
     with Pre => Traffic_Secret'Length = Hash_Length (Suite)
                 and then Key'Length = Key_Length (Suite)
                 and then IV'Length = IV_Length;
   --  The AEAD key and IV of one direction (section 7.3).

   procedure Finished_Key
     (Hash     : Hash_Algorithm;
      Base_Key : System.Storage_Elements.Storage_Array;
      Result   : out System.Storage_Elements.Storage_Array)
     with Pre => Base_Key'Length = Rose.Crypto.HKDF.Hash_Length (Hash)
                 and then Result'Length = Base_Key'Length;
   --  The key of a Finished message (section 4.4.4), from the sender's
   --  handshake traffic secret.

   procedure Verify_Data
     (Hash            : Hash_Algorithm;
      Finished_Key    : System.Storage_Elements.Storage_Array;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Result          : out System.Storage_Elements.Storage_Array)
     with Pre => Finished_Key'Length = Rose.Crypto.HKDF.Hash_Length (Hash)
                 and then Transcript_Hash'Length = Finished_Key'Length
                 and then Result'Length = Finished_Key'Length;
   --  The body of a Finished message: HMAC with Finished_Key of the
   --  transcript hash of the messages before it.

   procedure Next_Traffic_Secret
     (Hash    : Hash_Algorithm;
      Current : System.Storage_Elements.Storage_Array;
      Result  : out System.Storage_Elements.Storage_Array)
     with Pre => Current'Length = Rose.Crypto.HKDF.Hash_Length (Hash)
                 and then Result'Length = Current'Length;
   --  The traffic secret after a KeyUpdate (section 7.2).

private

   type Schedule is
      record
         Suite  : Cipher_Suite := Cipher_Suite'First;
         Phase  : Stage := Cleared;
         Secret : System.Storage_Elements.Storage_Array
                    (1 .. Max_Hash_Length) := (others => 0);
         --  The first Hash_Length (Suite) bytes are the secret of Phase.
      end record;

end Rose.TLS.Key_Schedule;
