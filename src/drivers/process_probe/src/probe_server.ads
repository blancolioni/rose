package Probe_Server is

   --  A server for End_Process_Test (#320) to launch with Launch, which
   --  gives its launcher a Process cap, as a command's launch doesn't. It
   --  publishes a Named interface, whose name is "probe", and serves it
   --  until its process ends. Every other userland server is a command
   --  (#831).
   --
   --  For Signal_Test (#1075), the probe handles Terminate from the first
   --  time it is asked its name, so a probe that hasn't been asked takes
   --  Terminate's default action, and is ended. Once its handler has run,
   --  its name is "terminating", and after it has said so it stops
   --  serving, and its process exits by itself.

   procedure Start_Server;
   --  Publish the Named interface, and serve it until the probe has said
   --  that it is terminating.

end Probe_Server;
