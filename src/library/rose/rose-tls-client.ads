private with Interfaces;

with System.Storage_Elements;

with Rose.Crypto.X25519;
with Rose.DER;
with Rose.X509.Paths;

private with Rose.TLS.Alerts;
private with Rose.TLS.Framing;
private with Rose.TLS.Key_Schedule;
private with Rose.TLS.Records;
private with Rose.TLS.Transcripts;

with Rose.TLS.Hello;

private with Rose.X509.Names;

package Rose.TLS.Client is

   --  The client side of a TLS 1.3 connection (RFC 8446, #1864): the
   --  handshake of ADR 0071, with no pre-shared key, early data or client
   --  certificate, and then application data. Like the rest of Rose.TLS it
   --  does no I/O. Start gives the bytes of the ClientHello; Receive takes
   --  the bytes that arrive, a record at a time, and gives back what to
   --  send, and the application data that came; Send and Close give the
   --  bytes of application data and of the end of the connection.
   --
   --  The server's certificate chain is validated by Rose.X509.Paths
   --  against the trust anchors of the connection, for the host and the
   --  time given to Start, and its CertificateVerify by Rose.Crypto.
   --  Anything wrong fails the connection, with the alert RFC 8446 names,
   --  which Receive gives to send.

   pragma Pure;

   type Randomness is
      record
         Client_Random : Hello.Random_Bytes;
         Private_Key   : Rose.Crypto.X25519.Scalar;
      end record;
   --  The random values of a handshake: the ClientHello's random and the
   --  X25519 private key of its key share. A HelloRetryRequest can't ask
   --  for another share, so these are all a handshake needs. Rose takes
   --  them from its random service (ADR 0016); tests fix them.

   type Phase is
     (Not_Started, Handshaking, Established, Closed, Failed);
   --  Closed: the server sent close_notify, and sends nothing more.
   --  Failed: either side sent an error alert, or this side closed the
   --  connection during the handshake.

   Max_Output_Length : constant := 4_608;
   --  The most bytes that Start, Receive or Close give to send at once:
   --  a ClientHello with the longest cookie, or the client's last flight.

   type Connection
     (Anchors  : not null access constant
                   System.Storage_Elements.Storage_Array;
      Capacity : System.Storage_Elements.Storage_Count)
   is limited private;
   --  A connection that trusts the certificates in the PEM text Anchors,
   --  whose handshake messages may be up to Capacity bytes long: the
   --  server's Certificate is the longest, and 65_536 is ample for the
   --  chains servers send.

   function Current_Phase (Item : Connection) return Phase;

   function Can_Send (Item : Connection) return Boolean;
   --  True until this side closes or the connection fails: after the
   --  server's close_notify too, as TLS 1.3 lets either side go on.

   function Can_Receive (Item : Connection) return Boolean;
   --  True until the server closes or the connection fails. A connection
   --  that ends while this is True was cut short.

   procedure Start
     (Item    : in out Connection;
      Host    : String;
      Random  : Randomness;
      Now     : Rose.DER.Seconds;
      Trusted : Boolean;
      Output  : out System.Storage_Elements.Storage_Array;
      Last    : out System.Storage_Elements.Storage_Offset)
     with Pre  => Current_Phase (Item) = Not_Started
                  and then Hello.Is_Valid_Host (Host)
                  and then Item.Anchors'First > 0
                  and then Item.Anchors'Last < Rose.DER.Max_Offset
                  and then Item.Capacity >= 2 ** 14
                  and then Item.Capacity < Rose.DER.Max_Offset
                  and then Output'Length >= Max_Output_Length,
          Post => Current_Phase (Item) = Handshaking;
   --  Start a connection to Host, whose certificate must be valid at Now,
   --  which is a guess if not Trusted: Output (Output'First .. Last) is
   --  the record of the ClientHello.

   procedure Start_From_Hello
     (Item         : in out Connection;
      Host         : String;
      Random       : Randomness;
      Now          : Rose.DER.Seconds;
      Trusted      : Boolean;
      Client_Hello : System.Storage_Elements.Storage_Array;
      Output       : out System.Storage_Elements.Storage_Array;
      Last         : out System.Storage_Elements.Storage_Offset)
     with Pre  => Current_Phase (Item) = Not_Started
                  and then Hello.Is_Valid_Host (Host)
                  and then Item.Anchors'First > 0
                  and then Item.Anchors'Last < Rose.DER.Max_Offset
                  and then Item.Capacity >= 2 ** 14
                  and then Item.Capacity < Rose.DER.Max_Offset
                  and then Client_Hello'Length
                             in Handshake_Header_Length + 1
                              .. Max_Output_Length - Record_Header_Length
                  and then Output'Length >= Max_Output_Length,
          Post => Current_Phase (Item) = Handshaking;
   --  As Start, but with the ClientHello given, rather than made, for a
   --  test that replays a recorded handshake whose ClientHello Rose didn't
   --  make, such as RFC 8448's. It must hold the X25519 public key of
   --  Random.Private_Key; a HelloRetryRequest fails with internal_error.

   procedure Receive
     (Item       : in out Connection;
      Data       : System.Storage_Elements.Storage_Array;
      Used       : out System.Storage_Elements.Storage_Count;
      Output     : out System.Storage_Elements.Storage_Array;
      Last       : out System.Storage_Elements.Storage_Offset;
      Plain      : out System.Storage_Elements.Storage_Array;
      Plain_Last : out System.Storage_Elements.Storage_Offset)
     with Pre => (Current_Phase (Item) = Handshaking
                  or else Current_Phase (Item) = Established)
                 and then Can_Receive (Item)
                 and then Output'Length >= Max_Output_Length
                 and then Plain'Length >= Max_Plaintext_Length;
   --  Take bytes from the start of Data, up to the end of one record:
   --  Used is how many, and the rest are for the next call. Output
   --  (Output'First .. Last) is what to send in answer, and Plain
   --  (Plain'First .. Plain_Last) the application data that came. If the
   --  connection fails, Output holds the alert that says why.

   procedure Send
     (Item   : in out Connection;
      Data   : System.Storage_Elements.Storage_Array;
      Output : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
     with Pre => (Current_Phase (Item) = Established
                  or else Current_Phase (Item) = Closed)
                 and then Can_Send (Item)
                 and then Data'Length <= Max_Plaintext_Length
                 and then Output'Length >= Send_Length (Data'Length);
   --  Output (Output'First .. Last) is the record of the application data
   --  Data, after a KeyUpdate if the keys have protected as many records
   --  as they should.

   function Send_Length
     (Data_Length : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Count;
   --  The most bytes that Send gives for Data_Length bytes of data.

   procedure Close
     (Item   : in out Connection;
      Output : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset)
     with Pre => Current_Phase (Item) /= Not_Started
                 and then Output'Length >= Max_Output_Length;
   --  Output (Output'First .. Last) is close_notify, if this side can
   --  still send, and nothing otherwise. After it this side sends nothing
   --  more (RFC 8446, section 6.1), and its sending keys are wiped. The
   --  server may send more after it, until its own close_notify; but
   --  during the handshake, which the client can't finish without
   --  sending, it ends the connection: the phase is Failed, with
   --  close_notify the error this side sent (#2344).

   function Error (Item : Connection) return Alert_Description
     with Pre => Current_Phase (Item) = Failed;
   --  The alert that failed the connection, sent or received.

   function Error_Was_Sent (Item : Connection) return Boolean
     with Pre => Current_Phase (Item) = Failed;
   --  True if this side sent Error, False if the server did, or if this
   --  side could send nothing more, after its close_notify (#2344).

   function Certificate_Result
     (Item : Connection)
      return Rose.X509.Paths.Outcome;
   --  Why the server's certificate chain was refused, if it was: for
   --  telling the user, which an alert can't.

   function Suite_Of (Item : Connection) return Cipher_Suite
     with Pre => Current_Phase (Item) = Established;

private

   Max_Offered : constant := 32;

   type Offered_Array is array (1 .. Max_Offered) of Interfaces.Unsigned_16;
   --  The extensions the ClientHello offered: the server may answer only
   --  these.

   type Step is
     (Wait_Server_Hello,
      Wait_Encrypted_Extensions,
      Wait_Certificate,
      Wait_Certificate_Verify,
      Wait_Finished,
      Connected);

   type Key_Kind is (No_Key, RSA_Key, P256_Key, P384_Key);

   Max_Public_Key_Length : constant := 640;

   subtype Secret is
     System.Storage_Elements.Storage_Array (1 .. Max_Hash_Length);

   type Connection
     (Anchors  : not null access constant
                   System.Storage_Elements.Storage_Array;
      Capacity : System.Storage_Elements.Storage_Count)
   is limited
      record
         State           : Phase := Not_Started;
         Stage           : Step := Wait_Server_Hello;
         Host            : String (1 .. Rose.X509.Names.Max_Host_Length) :=
                             (others => ' ');
         Host_Length     : Natural := 0;
         Random          : Randomness :=
                             (Client_Random => (others => 0),
                              Private_Key   => (others => 0));
         Now             : Rose.DER.Seconds := 0;
         Trusted         : Boolean := False;
         Replayed        : Boolean := False;
         Retried         : Boolean := False;
         Suite           : Cipher_Suite := Cipher_Suite'First;
         Offered         : Offered_Array := (others => 0);
         Offered_Count   : Natural := 0;
         Transcript      : Transcripts.Transcript;
         Schedule        : Key_Schedule.Schedule;
         Client_Secret   : Secret := (others => 0);
         Server_Secret   : Secret := (others => 0);
         --  The handshake traffic secrets, whose Finished keys are needed
         --  after the record protection is started.
         Sending         : Records.Protection;
         Receiving       : Records.Protection;
         Reader          : Framing.Record_Reader;
         Messages        : Framing.Message_Reader (Capacity);
         Pending         : System.Storage_Elements.Storage_Count := 0;
         --  The bytes of the handshake record being read that aren't in
         --  Messages yet (#2344).
         Message         : System.Storage_Elements.Storage_Array
                             (1 .. Capacity) := (others => 0);
         Fragment        : System.Storage_Elements.Storage_Array
                             (1 .. Max_Ciphertext_Length) := (others => 0);
         Closure         : Alerts.Closure;
         Failure_Alert   : Alert_Description := Close_Notify;
         Failure_Sent    : Boolean := False;
         Chain_Result    : Rose.X509.Paths.Outcome;
         Key             : Key_Kind := No_Key;
         Key_Bytes       : System.Storage_Elements.Storage_Array
                             (1 .. Max_Public_Key_Length) := (others => 0);
         Modulus_Length  : System.Storage_Elements.Storage_Count := 0;
         Key_Length      : System.Storage_Elements.Storage_Count := 0;
         --  The server's public key: an EC point, or an RSA modulus of
         --  Modulus_Length bytes followed by its exponent.
         Requested       : Boolean := False;
         --  A CertificateRequest came: the client answers with no
         --  certificate.
      end record;

end Rose.TLS.Client;
