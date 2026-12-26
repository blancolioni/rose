with System.Storage_Elements;

with Rose.Crypto.X25519;
with Rose.X509.Names;

package Rose.TLS.Hello is

   --  The first messages of a handshake (RFC 8446, section 4.1): the
   --  ClientHello that Rose sends, and the ServerHello or
   --  HelloRetryRequest that answers it (#1864). Rose offers what ADR 0071
   --  chooses, and nothing else: TLS 1.3 only, its three suites, X25519
   --  with one key share, the signature algorithms it can verify, the
   --  server's name, and ALPN http/1.1. It offers no pre-shared key, no
   --  early data and no session ID, so a server can only answer with TLS
   --  1.3 and a full handshake.

   pragma Pure;

   Random_Length : constant := 32;

   subtype Random_Bytes is
     System.Storage_Elements.Storage_Array (1 .. Random_Length);

   Max_Cookie_Length : constant := 4096;
   --  The longest cookie of a HelloRetryRequest that Rose sends back.
   --  The protocol allows more, but a ClientHello must fit in a record;
   --  servers send a few hundred bytes.

   function Is_Valid_Host (Host : String) return Boolean
   is (Host'Last < Integer'Last
       and then Rose.X509.Names.Is_Valid_Host (Host));
   --  A host name that can be the server's name: not an IP address, and
   --  perhaps with one trailing dot, which the ClientHello leaves out
   --  (RFC 6066, section 3).

   function Client_Hello_Length
     (Host          : String;
      Cookie_Length : System.Storage_Elements.Storage_Count)
      return System.Storage_Elements.Storage_Count
     with Pre => Is_Valid_Host (Host)
                 and then Cookie_Length <= Max_Cookie_Length;
   --  The length of the ClientHello to Host, with its header, with a
   --  cookie of Cookie_Length bytes, or none if that is 0.

   procedure Put_Client_Hello
     (Host      : String;
      Random    : Random_Bytes;
      Key_Share : Rose.Crypto.X25519.Point;
      Cookie    : System.Storage_Elements.Storage_Array;
      Into      : out System.Storage_Elements.Storage_Array)
     with Pre => Is_Valid_Host (Host)
                 and then Cookie'Length <= Max_Cookie_Length
                 and then Into'Length
                   = Client_Hello_Length (Host, Cookie'Length);
   --  The ClientHello to Host, with its header: Random, the X25519 public
   --  key Key_Share, and Cookie, if it isn't empty, which is the cookie of
   --  a HelloRetryRequest.

   type Reply is
      record
         Is_Retry    : Boolean := False;
         --  The message is a HelloRetryRequest.
         Suite       : Cipher_Suite := Cipher_Suite'First;
         Key_Share   : Rose.Crypto.X25519.Point := (others => 0);
         --  The server's X25519 public key, if not Is_Retry.
         Cookie_From : System.Storage_Elements.Storage_Offset := 1;
         Cookie_To   : System.Storage_Elements.Storage_Offset := 0;
         --  The cookie of a HelloRetryRequest, in the message: empty if it
         --  has none.
      end record;
   --  What a ServerHello or HelloRetryRequest says.

   procedure Read_Server_Hello
     (Message     : System.Storage_Elements.Storage_Array;
      Retried     : Boolean;
      Retry_Suite : Cipher_Suite;
      Item        : out Reply;
      Result      : out Outcome)
     with Pre => Message'Length >= Handshake_Header_Length
                 and then Handshake_Type (Message (Message'First))
                   = Server_Hello
                 and then Message'Last < System.Storage_Elements
                                           .Storage_Offset'Last;
   --  The ServerHello or HelloRetryRequest Message, with its header, in
   --  answer to a ClientHello of Put_Client_Hello. Retried is True if a
   --  HelloRetryRequest came before, whose suite was Retry_Suite.
   --
   --  It fails as section 4.1 says: with protocol_version if the server
   --  chose TLS 1.2 or lower, or illegal_parameter if it did so with the
   --  sentinel in its random that says something forced it down; with
   --  illegal_parameter if it chose something that wasn't offered, a
   --  suite other than the HelloRetryRequest's, or the group already
   --  shared, or if a HelloRetryRequest would change nothing; with
   --  unexpected_message for a second HelloRetryRequest; with
   --  missing_extension if a ServerHello has no key share; with
   --  unsupported_extension for an extension that wasn't offered, and
   --  illegal_parameter for one that was but doesn't belong in the
   --  message; and with decode_error if it doesn't parse.

end Rose.TLS.Hello;
