package Task_Holder is

   --  Two Ada tasks, a protected object and a rendezvous, across a restore
   --  (#363).

   procedure Create_Server;
   --  Create the two tasks. Their delays use the clock and the timer of
   --  the program's roles.

   procedure Start_Server;
   --  Let the tasks run. It does not return.

end Task_Holder;
