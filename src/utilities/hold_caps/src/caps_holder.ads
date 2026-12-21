package Caps_Holder is

   --  Hold 2,000 capabilities across restores, and check them each time
   --  the process is restored (#1924).

   procedure Create_Server;
   --  Make the capabilities, check them, and say so on standard output.
   --  Serve Restorable, so that the kernel says when the process is
   --  restored.

   procedure Start_Server;
   --  Serve. It does not return.

end Caps_Holder;
