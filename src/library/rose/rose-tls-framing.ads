with System.Storage_Elements;

package Rose.TLS.Framing is

   --  Records and handshake messages as bytes (RFC 8446, sections 4 and
   --  5.1): records collected from the bytes that arrive, in whatever
   --  pieces they come, handshake messages put back together from the
   --  records they were split across, and KeyUpdate messages (#1863).
   --  Protecting a record is Rose.TLS.Records.

   pragma Pure;

   subtype Header_Bytes is
     System.Storage_Elements.Storage_Array (1 .. Record_Header_Length);

   type Record_Header is
      record
         Kind   : Content_Type;
         Length : System.Storage_Elements.Storage_Count;
         --  The length of the fragment that follows the header.
      end record;

   procedure Put_Header
     (Header  : Record_Header;
      Into    : out Header_Bytes;
      Initial : Boolean := False)
     with Pre => Header.Length <= Max_Ciphertext_Length;
   --  The five bytes of a record header. Its legacy_record_version is
   --  0x0303, or 0x0301 if Initial, for the record that holds the first
   --  ClientHello, as servers that predate TLS 1.3 expect (section 5.1).

   ------------
   -- Records --
   ------------

   type Record_Reader is private;
   --  Collects one record at a time.

   procedure Reset (Item : out Record_Reader)
     with Post => not Has_Record (Item);

   function Has_Record (Item : Record_Reader) return Boolean;

   procedure Feed
     (Item   : in out Record_Reader;
      Data   : System.Storage_Elements.Storage_Array;
      Used   : out System.Storage_Elements.Storage_Count;
      Result : out Outcome)
     with Pre => not Has_Record (Item);
   --  Take bytes from the start of Data until a record is whole, or
   --  until Data runs out: Used is how many were taken. The rest of Data
   --  belongs to later records. A header with a content type that isn't
   --  one of section 5.1's fails with unexpected_message, and one longer
   --  than Max_Ciphertext_Length with record_overflow. Whether the record
   --  should be protected, and so how long it can be, is for the caller.
   --  The version in the header is ignored, as section 5.1 says.

   function Header (Item : Record_Reader) return Record_Header
     with Pre => Has_Record (Item);

   function Raw_Header (Item : Record_Reader) return Header_Bytes
     with Pre => Has_Record (Item);
   --  The header as it arrived, which is the additional data of a
   --  protected record.

   procedure Take
     (Item     : in out Record_Reader;
      Fragment : out System.Storage_Elements.Storage_Array)
     with Pre  => Has_Record (Item)
                  and then Fragment'Length = Header (Item).Length,
          Post => not Has_Record (Item);
   --  The record's fragment, after which the reader collects the next.

   -------------------------
   -- Handshake messages --
   -------------------------

   type Message_Reader
     (Capacity : System.Storage_Elements.Storage_Count)
   is private;
   --  Puts handshake messages back together from the fragments of the
   --  records that hold them. It holds at most Capacity bytes: the
   --  longest message that is accepted, and what is left of a record
   --  after a message is taken. Capacity is the caller's choice, because
   --  certificate chains can be long.

   procedure Reset (Item : in out Message_Reader)
     with Post => Is_Empty (Item);

   function Is_Empty (Item : Message_Reader) return Boolean;
   --  True if no bytes of a message are held. A record of another type,
   --  or a change of keys, is allowed only then: a handshake message may
   --  not span either (section 5.1), and the caller fails the connection
   --  with unexpected_message if it would.

   procedure Add
     (Item     : in out Message_Reader;
      Fragment : System.Storage_Elements.Storage_Array;
      Result   : out Outcome);
   --  Add the fragment of a handshake record. An empty fragment fails
   --  with unexpected_message, and a message longer than the reader can
   --  hold with internal_error.

   procedure Add
     (Item     : in out Message_Reader;
      Fragment : System.Storage_Elements.Storage_Array;
      Taken    : out System.Storage_Elements.Storage_Count;
      Result   : out Outcome);
   --  As Add, but only as much of Fragment as there is room for: Taken
   --  bytes from its start. The caller takes the whole messages held and
   --  adds the rest, so that a record with the end of one message and
   --  the whole of the next is read, however long the first was, as long
   --  as each fits (#2344). Room is 0 only when a whole message is held.

   function Room
     (Item : Message_Reader)
      return System.Storage_Elements.Storage_Count;
   --  The bytes that Add can take now.

   function Has_Message (Item : Message_Reader) return Boolean;
   --  True if a whole message is held.

   function Message_Kind (Item : Message_Reader) return Handshake_Type
     with Pre => Has_Message (Item);

   function Message_Length
     (Item : Message_Reader)
      return System.Storage_Elements.Storage_Count
     with Pre => Has_Message (Item);
   --  The length of the message with its four-byte header.

   procedure Take
     (Item    : in out Message_Reader;
      Message : out System.Storage_Elements.Storage_Array)
     with Pre => Has_Message (Item)
                 and then Message'Length = Message_Length (Item);
   --  The first message held, with its header, which is what the
   --  transcript hashes. The rest stay.

   ----------------
   -- Key update --
   ----------------

   Key_Update_Length : constant := Handshake_Header_Length + 1;

   procedure Put_Key_Update
     (Request_Update : Boolean;
      Into           : out System.Storage_Elements.Storage_Array)
     with Pre => Into'Length = Key_Update_Length;
   --  A KeyUpdate message (section 4.6.3). If Request_Update, the peer
   --  is asked to update its keys too.

   procedure Read_Key_Update
     (Message        : System.Storage_Elements.Storage_Array;
      Request_Update : out Boolean;
      Result         : out Outcome)
     with Pre => Message'Length >= Handshake_Header_Length
                 and then Handshake_Type (Message (Message'First))
                   = Key_Update;
   --  A KeyUpdate message, with its header: decode_error if it isn't one
   --  byte long, illegal_parameter if that byte isn't 0 or 1.

private

   type Record_Reader is
      record
         Buffer : System.Storage_Elements.Storage_Array
                    (1 .. Max_Record_Length) := (others => 0);
         Filled : System.Storage_Elements.Storage_Count := 0;
         --  Bytes of the record so far, header first.
         Whole  : Boolean := False;
      end record;

   type Message_Reader
     (Capacity : System.Storage_Elements.Storage_Count)
   is
      record
         Buffer : System.Storage_Elements.Storage_Array (1 .. Capacity) :=
                    (others => 0);
         Filled : System.Storage_Elements.Storage_Count := 0;
         --  Bytes held: whole messages first, then perhaps part of one.
      end record;

end Rose.TLS.Framing;
