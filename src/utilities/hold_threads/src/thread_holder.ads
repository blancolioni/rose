with Rose.Capabilities;

package Thread_Holder is

   --  Three threads of Rose.Threads, across a restore (#1069).

   procedure Create_Server (Held : Rose.Capabilities.Capability);
   --  Create the three threads, which call Held, an Open_Hold interface.
   --  Their delays use the clock and the timer of the program's roles.

   procedure Start_Server;
   --  Let the threads run. It does not return.

end Thread_Holder;
