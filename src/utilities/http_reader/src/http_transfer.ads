with Ada.Streams;

with Rose.Capabilities;

with Http.Messages;

package Http_Transfer is

   --  The connection of one HTTP transfer, which http_reader and
   --  http_writer share (ADR 0057, sections 4 and 7): the service it is
   --  made to, TLS for https (ADR 0071), and the head of the response.
   --  A process makes one transfer, so the state is the package's.

   use Ada.Streams;

   Transfer_Error : exception;
   --  The transfer failed, for the reason in the exception's message,
   --  such as a TLS failure, or a response that can't be read. A failed
   --  connection raises what the connection raised instead.

   procedure Initialize
     (Service : Rose.Capabilities.Capability;
      Host    : String;
      Anchors : Rose.Capabilities.Capability);
   --  Keep Service, the server's address and port, Host, the Host field
   --  and the name that https checks the certificate against, and
   --  Anchors, the PEM certificates that https trusts, or null for http.

   function Is_Secure return Boolean;
   --  Whether the transfer is https.

   function Is_Connected return Boolean;
   --  Whether Connect has connected, and Disconnect hasn't since.

   function Host_Field return String;
   --  The Host field that Initialize was given.

   procedure Connect;
   --  Connect to the service, and for https make the TLS handshake, with
   --  the trust anchors, random values for secrets (ADR 0016) and the
   --  clock (ADR 0071, sections 3 to 5). Raises Transfer_Error if any of
   --  them is missing, or if the handshake fails.

   procedure Send (Data : Stream_Element_Array);
   procedure Send (Text : String);
   --  Send Data or Text: through TLS for https. Raises Transfer_Error if
   --  TLS fails.

   procedure Receive
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  Some of the response, or none at its end: through TLS for https.
   --  Raises Transfer_Error if TLS fails.

   procedure Disconnect;
   --  Close the connection, if there is one. A failure is ignored: the
   --  connection is no use either way.

   Head_Buffer : Stream_Element_Array (1 .. Http.Messages.Max_Head_Size) :=
                   (others => 0);
   --  The head of the response, and any of its body that came with it.

   procedure Read_Head
     (Item  : out Http.Messages.Head;
      Ends  : out Stream_Element_Offset;
      Count : out Stream_Element_Offset);
   --  Read the head of the final response, past any interim (1xx) ones,
   --  into Head_Buffer (1 .. Ends); Head_Buffer (Ends + 1 .. Count) is
   --  what came of the body with it. Raises Transfer_Error if the head is
   --  too long, can't be parsed, or the connection closes before it ends.

end Http_Transfer;
