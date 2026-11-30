package Virtio_Net.Server is

   procedure Create_Server;
   --  Find the card, start it, and publish Network_Device. Without a
   --  card, or if it won't start, Network_Device is published all the
   --  same, with a MAC address of 0 and no frames, so that the installer
   --  can give it to net (#296).

   procedure Start_Server;

end Virtio_Net.Server;
