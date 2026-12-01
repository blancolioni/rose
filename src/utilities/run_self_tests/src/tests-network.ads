package Tests.Network is

   function Echo_Test return Boolean;
   --  The network end to end (#297), through the Remote_Hosts and Status
   --  that Run_Self_Tests is given for its Remote_Hosts_Service and
   --  Status_Service roles on a fresh install:
   --
   --  - an echo to the gateway, 10.0.2.2 under QEMU, comes back;
   --  - Get_Host refuses something that isn't an address;
   --  - an echo to 10.0.2.99, on the link but with nothing there, fails
   --    when ARP gives up, well before its timeout;
   --  - a set restricted to 10.0.2.0/24 gives the gateway and refuses
   --    8.8.8.8, and one restricted further, to a network outside it,
   --    refuses everything.
   --
   --  Skipped without the roles, as when petal runs it, and when the
   --  network has no address, as on a machine with no card.

end Tests.Network;
