with Rose.Capabilities;

package Thread_Holder is

   --  Three threads of Rose.Threads, across a restore (#1069).

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability;
      Held          : Rose.Capabilities.Capability);
   --  Give Rose.Threads the clock, which the generated main has opened,
   --  and Timer, the timer's Timer interface, with Create_Signal for its
   --  signal cap, and create the three threads, which call Held, an
   --  Open_Hold interface.

   procedure Start_Server;
   --  Let the threads run. It does not return.

end Thread_Holder;
