package Tests.Network is

   function Connection_Test return Boolean;
   --  TCP end to end (#301), through the same Remote_Hosts:
   --
   --  - a connection to 10.0.2.100, port 7, where QEMU runs cat for each
   --    connection (guestfwd, in scripts/qemu-test-lib.sh), gives back
   --    3000 bytes written to it, which take more than one segment;
   --  - Write fails once the connection is released;
   --  - a connection to the gateway's port 1 fails: QEMU passes it to
   --    the machine that runs it, where nothing listens on port 1.
   --
   --  Skipped as the echo test is. It needs QEMU's echo server, so it
   --  fails under a QEMU started without it.

   function Datagram_Test return Boolean;
   --  UDP end to end (#298), through the same Remote_Hosts:
   --
   --  - a datagram endpoint for 10.0.2.3, port 53, QEMU's DNS forwarder,
   --    sends a query for the root's name servers, and the answer, with
   --    the query's identifier, comes back within five seconds. The
   --    endpoint is Notified, and polled with the timer, so that the
   --    test can't hang;
   --  - Get_Service refuses port 0;
   --  - Send fails once the endpoint is released.
   --
   --  Skipped as the echo test is, and without the timer or the
   --  Create_Signal cap.

   function Echo_Test return Boolean;
   --  The network end to end (#297), through the Remote_Hosts and Status
   --  that Run_Self_Tests is given for its Remote_Hosts_Service and
   --  Status_Service roles on a fresh install:
   --
   --  - DHCP gave QEMU's gateway, 10.0.2.2, and name server, 10.0.2.3
   --    (#299);
   --  - an echo to the gateway, 10.0.2.2 under QEMU, comes back, and so
   --    does one to 127.0.0.1, without reaching the wire (#1318);
   --  - Get_Host refuses something that isn't an address;
   --  - an echo to 10.0.2.99, on the link but with nothing there, fails
   --    when ARP gives up, well before its timeout;
   --  - a set restricted to 10.0.2.0/24 gives the gateway and refuses
   --    8.8.8.8, and one restricted further, to a network outside it,
   --    refuses everything.
   --
   --  Skipped without the roles, as when petal runs it, and when the
   --  network has no address five seconds on, as on a machine with no
   --  card.

   function Http_Test return Boolean;
   --  The http scheme (#1382), through the Network.HTTP that
   --  Run_Self_Tests is given for its HTTP_Service role, with a scheme
   --  made from its own Remote_Hosts and Resolver. QEMU runs
   --  scripts/http-fixture.sh for each connection to 10.0.2.100 port 80:
   --
   --  - /hello.txt is a line, with a Content-Length, and reads the same a
   --    second time, and through HTTP://...:80/hello.txt#top;
   --  - /big is 500 lines of 40 bytes, with no Content-Length, so it ends
   --    when the fixture closes the connection;
   --  - /missing is a 404, which fails the first read;
   --  - a refused connection, to the gateway's port 1, fails the first
   --    read;
   --  - nothing.invalid, an ftp URL, port 0 and a user name are refused
   --    by Get_Readable.
   --
   --  Skipped as the echo test is, and when the role's cap is null, as
   --  petal gives it until it holds http's (#1382).

   function Resolver_Test return Boolean;
   --  Names (#300), through the Resolver that Run_Self_Tests is given for
   --  its Resolver_Service role:
   --
   --  - rose-os.org has an address, from QEMU's DNS forwarder, and has
   --    the same one when it is asked again. It has only one address, so
   --    the answers agree even if dns's cache misses; a name with several,
   --    such as example.org, could give another (#2382). The dns host
   --    tests (make test-dns) check the cache;
   --  - an address is a host as it is, with no query;
   --  - nothing.invalid has no address: .invalid never has (RFC 6761);
   --  - a name with an empty label is refused.
   --
   --  Skipped as the echo test is, and without the role. It needs the
   --  machine that runs QEMU to resolve names, as the datagram test needs
   --  it to answer.

end Tests.Network;
