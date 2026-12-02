package Tests.Network is

   function Datagram_Test return Boolean;
   --  UDP end to end (#298), through the same Remote_Hosts:
   --
   --  - a datagram endpoint for 10.0.2.3, port 53, QEMU's DNS forwarder,
   --    sends a query for the root's name servers, and the answer, with
   --    the query's identifier, comes back within five seconds. The
   --    endpoint is Notified, and polled with the timer, so that the
   --    test can't hang;
   --  - Get_Service refuses port 0, and Connect fails until TCP (#301);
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

   function Resolver_Test return Boolean;
   --  Names (#300), through the Resolver that Run_Self_Tests is given for
   --  its Resolver_Service role:
   --
   --  - example.org has an address, from QEMU's DNS forwarder, and has
   --    the same one when it is asked again, from dns's cache;
   --  - an address is a host as it is, with no query;
   --  - nothing.invalid has no address: .invalid never has (RFC 6761);
   --  - a name with an empty label is refused.
   --
   --  Skipped as the echo test is, and without the role. It needs the
   --  machine that runs QEMU to resolve names, as the datagram test needs
   --  it to answer.

end Tests.Network;
