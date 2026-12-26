with Ada.Streams;

with System.Storage_Elements;

with Rose.DER;
with Rose.TLS.Client;

private with Rose.TLS;

package Http.Secure is

   --  TLS for http_reader (#1865, ADR 0071, section 2): a session of
   --  Rose.TLS.Client over a channel of bytes, which http_reader makes
   --  from its Network.Connection and the tests from a recorded session.
   --  It reads from the channel only when the client needs more, and
   --  writes what the client gives to send at once.
   --
   --  Each failure raises TLS_Error, with a message that says why: the
   --  certificate expired, is for another host or has an issuer that
   --  isn't trusted, the clock isn't trusted, the server sent an alert,
   --  or the connection ended. http_reader fails the transfer with it.

   TLS_Error : exception;

   type Channel is limited interface;

   procedure Read
     (Item   : in out Channel;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is abstract;
   --  Some bytes, or none (Last < Buffer'First) once the far end has
   --  closed.

   procedure Write
     (Item : in out Channel;
      Data : Ada.Streams.Stream_Element_Array)
   is abstract;

   Max_Anchors_Length : constant := 1_048_576;
   --  The most bytes of PEM that a session trusts: the Mozilla bundle is
   --  about 200 KB.

   function Server_Name (Host_Field : String) return String;
   --  The host of a Host field, without its port.

   function Is_Name (Host : String) return Boolean;
   --  True if Host is a DNS name that TLS can ask for and a certificate
   --  can name: not an IP address, which server_name can't carry.

   type Session is tagged limited private;

   function Is_Started (Item : Session) return Boolean;

   procedure Start
     (Item    : in out Session;
      Over    : not null access Channel'Class;
      Host    : String;
      Anchors : System.Storage_Elements.Storage_Array;
      Random  : Rose.TLS.Client.Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean)
     with Pre  => not Is_Started (Item)
                  and then Anchors'Length <= Max_Anchors_Length,
          Post => Is_Started (Item);
   --  Make the handshake with the server named Host over Over, which the
   --  session uses until it ends and must last as long, trusting
   --  the PEM certificates Anchors, at the time Now, which is a guess if
   --  not Trusted. Raises TLS_Error if Host is not a name, or if the
   --  handshake fails.

   procedure Write
     (Item : in out Session;
      Data : Ada.Streams.Stream_Element_Array)
     with Pre => Is_Started (Item);
   --  Send Data, protected.

   procedure Read
     (Item   : in out Session;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
     with Pre => Is_Started (Item);
   --  Some data, or none (Last < Buffer'First) once the server has sent
   --  close_notify. Raises TLS_Error if the connection ends without one,
   --  which could cut a body short (RFC 8446, section 6.1).

   procedure Close (Item : in out Session);
   --  Send close_notify, if the session can still send. A failure to send
   --  it is ignored: the connection is closing anyway.

private

   use type Ada.Streams.Stream_Element_Offset;

   type Anchors_Access is access System.Storage_Elements.Storage_Array;
   --  To variables, so that the copy of the anchors can be made on the
   --  heap and then filled in, never on the stack (#2339).

   type Connection_Access is access Rose.TLS.Client.Connection;

   type Channel_Access is access all Channel'Class;

   Capacity : constant := 65_536;
   --  The longest handshake message the session takes: the server's
   --  Certificate is the longest.

   Raw_Length : constant := 16_384;

   Sent_Length : constant := Rose.TLS.Max_Plaintext_Length + 1_024;
   --  At least Send_Length (Max_Plaintext_Length).

   type Session is tagged limited
      record
         Over       : Channel_Access;
         Anchors    : Anchors_Access;
         Connection : Connection_Access;
         Raw        : Ada.Streams.Stream_Element_Array (1 .. Raw_Length) :=
                        (others => 0);
         Raw_First  : Ada.Streams.Stream_Element_Offset := 1;
         Raw_Last   : Ada.Streams.Stream_Element_Offset := 0;
         --  Bytes read from the channel that the client hasn't taken.
         Plain      : System.Storage_Elements.Storage_Array
                        (1 .. Rose.TLS.Max_Plaintext_Length) :=
                        (others => 0);
         Held_First : System.Storage_Elements.Storage_Offset := 1;
         Held_Last  : System.Storage_Elements.Storage_Offset := 0;
         --  Data that came and hasn't been read.
         Output     : System.Storage_Elements.Storage_Array
                        (1 .. Sent_Length) := (others => 0);
      end record;

   function Is_Started (Item : Session) return Boolean
   is (Item.Connection /= null);

end Http.Secure;
