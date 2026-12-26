private with Interfaces;

with System.Storage_Elements;

with Rose.TLS.Framing;

package Rose.TLS.Records is

   --  The protection of the records of one direction (RFC 8446, section
   --  5.2 to 5.5): the AEAD of the suite, with a nonce made from the IV
   --  and the record's sequence number, the record's header as the
   --  additional data, and the real content type and the padding inside
   --  (#1863). A connection has one Protection for what it sends and one
   --  for what it receives, each started again when its keys change.

   pragma Pure;

   Max_Inner_Length : constant := Max_Plaintext_Length + 1;
   --  The longest TLSInnerPlaintext: content, type and padding.

   type Protection is private;

   function Is_Started (Item : Protection) return Boolean;

   function Suite_Of (Item : Protection) return Cipher_Suite
     with Pre => Is_Started (Item);

   procedure Start
     (Item           : out Protection;
      Suite          : Cipher_Suite;
      Traffic_Secret : System.Storage_Elements.Storage_Array)
     with Pre  => Traffic_Secret'Length = Hash_Length (Suite),
          Post => Is_Started (Item) and then Suite_Of (Item) = Suite
                  and then not Is_Exhausted (Item);
   --  Protect with the keys of Traffic_Secret, from sequence number 0.

   procedure Update (Item : in out Protection)
     with Pre  => Is_Started (Item),
          Post => Is_Started (Item) and then not Is_Exhausted (Item);
   --  Move to the next traffic secret, after a KeyUpdate (section 7.2):
   --  the sender's once it has sent the KeyUpdate, the receiver's once it
   --  has received it.

   procedure Clear (Item : in out Protection)
     with Post => not Is_Started (Item);
   --  Wipe the keys.

   function Needs_Update (Item : Protection) return Boolean
     with Pre => Is_Started (Item);
   --  True once this direction's keys have protected as many records as
   --  they safely can (section 5.5): 2 ** 24 for AES-GCM. The sender
   --  should send a KeyUpdate, and then Update.

   function Is_Exhausted (Item : Protection) return Boolean
     with Pre => Is_Started (Item);
   --  True if the sequence number has reached its last value: the keys
   --  must change before another record (section 5.3).

   function Sealed_Length
     (Content_Length : System.Storage_Elements.Storage_Count;
      Padding        : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Count
   is (Record_Header_Length + Content_Length + 1 + Padding + Tag_Length);
   --  The length of a protected record, with its header.

   procedure Seal
     (Item    : in out Protection;
      Kind    : Content_Type;
      Content : System.Storage_Elements.Storage_Array;
      Padding : System.Storage_Elements.Storage_Count;
      Into    : out System.Storage_Elements.Storage_Array)
     with Pre => Is_Started (Item) and then not Is_Exhausted (Item)
                 and then (Kind = Handshake_Content
                           or else Kind = Alert_Content
                           or else Kind = Application_Data_Content)
                 and then Content'Length + 1 + Padding <= Max_Inner_Length
                 and then Into'Length
                   = Sealed_Length (Content'Length, Padding);
   --  Into is the protected record of Content, of type Kind, followed by
   --  Padding zeros, header and all.

   procedure Open
     (Item     : in out Protection;
      Header   : Framing.Header_Bytes;
      Fragment : in out System.Storage_Elements.Storage_Array;
      Kind     : out Content_Type;
      Length   : out System.Storage_Elements.Storage_Count;
      Result   : out Outcome)
     with Pre => Is_Started (Item) and then not Is_Exhausted (Item)
                 and then Fragment'Length
                   = System.Storage_Elements.Storage_Count (Header (4)) * 256
                     + System.Storage_Elements.Storage_Count (Header (5));
   --  Open the protected record with Header, as it arrived, and Fragment,
   --  in place. If it opens, Kind is its real type, and its content is the
   --  first Length bytes of Fragment. It fails with unexpected_message if
   --  the header doesn't say application_data, or if there is no real type
   --  or it isn't handshake, alert or application_data; with
   --  record_overflow if the record or its plaintext is too long; and
   --  with bad_record_mac if it doesn't open.

private

   type Protection is
      record
         Started  : Boolean := False;
         Suite    : Cipher_Suite := Cipher_Suite'First;
         Secret   : System.Storage_Elements.Storage_Array
                      (1 .. Max_Hash_Length) := (others => 0);
         Key      : System.Storage_Elements.Storage_Array
                      (1 .. Max_Key_Length) := (others => 0);
         IV       : System.Storage_Elements.Storage_Array
                      (1 .. IV_Length) := (others => 0);
         --  The traffic secret, and the key and IV made from it; only
         --  the first Hash_Length and Key_Length bytes are used.
         Sequence : Interfaces.Unsigned_64 := 0;
         --  The sequence number of the next record.
      end record;

end Rose.TLS.Records;
