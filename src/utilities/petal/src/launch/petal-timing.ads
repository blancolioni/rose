with Rose.Capabilities;
with Rose.Words;

package Petal.Timing is

   --  The breakdown by stage of petal's time prefix (ADR 0081; #1837).
   --  While it times, petal makes an account for each stage that it
   --  launches, and is charged to it while it launches the stage, so that
   --  the stage's processes are charged to the account, and the calls
   --  that petal makes for the launch carry it. When what it timed has
   --  ended, petal reads each account and writes a Core.Timings
   --  Stage_Timing for each stage, as a table, and then the time that
   --  other processes spent serving each stage, by the endpoint served.
   --
   --  Petal's profile prefix (ADR 0081, section 7; #2414) uses the same
   --  launches with one account, which has a trace, for the whole line.
   --  When it has ended, petal reads the trace and writes where the time
   --  went as a tree (Petal.Timing.Trees).

   procedure Start (Accounting : Rose.Capabilities.Capability);
   --  Time the stages that are launched until Finish, with accounts from
   --  Accounting, the cap of petal's Processes.Accounting_Service role.
   --  The clock is open.

   type Profile_Start is (Profiling, Busy, Refused);

   function Start_Profile
     (Accounting : Rose.Capabilities.Capability)
      return Profile_Start;
   --  Profile the stages that are launched until Finish, with an account
   --  from Accounting that has a trace, and return Profiling; or Busy if
   --  the kernel can't keep a trace now, because another account has one
   --  or the kernel is short of memory; or Refused if Accounting gives no
   --  account. Petal doesn't profile unless it returns Profiling. The
   --  clock is open.

   function Is_Timing return Boolean;
   --  True between Start, or Start_Profile, and Finish.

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
   --  Stop timing, write each stage's breakdown, or the profile's tree,
   --  and release the accounts. A stage that hasn't ended is timed to now.

private

   function Endpoint_Image (Endpoint : Rose.Words.Word_64) return String;
   --  The interface and operation of Endpoint, such as
   --  "processes.memory.page_fault", or "files.directory interface" for
   --  an interface's own endpoint, or its id if it has no name.

   function Milliseconds_Image
     (Nanoseconds : Rose.Words.Word_64)
      return String;
   --  Nanoseconds in milliseconds, to a tenth: "121.4 ms".

   function Launched_Count return Natural;
   --  The stages that petal launched while profiling, at most 16.

   function Launched_Name (Index : Positive) return String;
   function Launched_Stage (Index : Positive) return Natural;
   --  The command and the stage, or 0 for a single command, of the
   --  Index'th launch.

end Petal.Timing;
