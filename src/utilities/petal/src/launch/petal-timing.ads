with Rose.Capabilities;

package Petal.Timing is

   --  The breakdown by stage of petal's time prefix (ADR 0081; #1837).
   --  While it times, petal makes an account for each stage that it
   --  launches, and is charged to it while it launches the stage, so that
   --  the stage's processes are charged to the account, and the calls
   --  that petal makes for the launch carry it. When what it timed has
   --  ended, petal reads each account and writes a Core.Timings
   --  Stage_Timing for each stage, as a table, and then the time that
   --  other processes spent serving each stage, by the endpoint served.

   procedure Start (Accounting : Rose.Capabilities.Capability);
   --  Time the stages that are launched until Finish, with accounts from
   --  Accounting, the cap of petal's Processes.Accounting_Service role.
   --  The clock is open.

   function Is_Timing return Boolean;
   --  True between Start and Finish.

   procedure Charge (Stage : Natural; Name : String);
   --  Petal is about to launch the command Name, as Stage of a pipeline,
   --  or 0 for a single command. If it is timing, make an account for
   --  the stage, note the time, and charge petal to the account.

   procedure Stop_Charging;
   --  Petal has launched the stage, or failed to: it is charged to its
   --  own account again.

   procedure Stage_Ended (Stage : Natural);
   --  Stage, or 0, the single command, has ended.

   procedure Finish;
   --  Stop timing, write each stage's breakdown, and release the stages'
   --  accounts. A stage that hasn't ended is timed to now.

end Petal.Timing;
