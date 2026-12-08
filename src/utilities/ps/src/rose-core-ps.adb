with Ada.Strings.Unbounded;

with Rose.Capabilities;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Core.Processes;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Objects;

procedure Rose.Core.Ps
  (Standard_Output          : in out
     Rose.Core.Ps_Streams.Standard_Output.Writer;
   Clock_Service            : in out
     Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Session_Observer_Service : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   User_Observer_Service    : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   System_Observer_Service  : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   User                     : Boolean := False)
is
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;
   use type Rose.Words.Word_64;

   package Processes renames Rose.Interfaces.Core.Processes;
   package Units renames Rose.Interfaces.Core.Units;

   Tick      : constant Rose.Words.Word_64 := 10_000_000;
   --  The clock's tick, 10 ms, in nanoseconds.

   Page_Size : constant Rose.Words.Word_64 := 4096;

   Persistent_Flag : constant Rose.Words.Word := 1;
   Receiving_Flag  : constant Rose.Words.Word := 4;
   Calling_Flag    : constant Rose.Words.Word := 8;
   Paging_Flag     : constant Rose.Words.Word := 16;
   --  Processes.Observer.Get_State's flags (Rose.Process_Readings).

   Blocked_State : constant Rose.Words.Word := 4;

   Now : constant Rose.Words.Word_64 := Clock_Service.Realtime;
   --  When ps started, in nanoseconds since 1970, which each process's
   --  age is taken from to give when it started.

   function Bytes (Pages : Rose.Words.Word_64) return Units.Bytes
   is (Units.Bytes (Pages * Page_Size));

   function State_Of
     (State : Rose.Words.Word;
      Flags : Rose.Words.Word)
      return Processes.Process_State;
   --  The kernel's State, with the reason for a blocked process from its
   --  Flags.

   procedure List
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class);
   --  Write a record for each process that Observer sees.

   procedure Put
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Process  : Rose.Objects.Object_Id);
   --  Write Process's record. Raises Invocation_Error if it has ended.

   ----------
   -- List --
   ----------

   procedure List
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class)
   is
      Process : Rose.Objects.Object_Id := Observer.Next_Process (0);
   begin
      while Process /= 0 loop

         --  A process that ends while ps reads it is left out: the
         --  observer refuses it as it does one that doesn't exist, and
         --  the next is still the one after its object id.

         begin
            Put (Observer, Process);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Process := Observer.Next_Process (Process);
      end loop;
   end List;

   ---------
   -- Put --
   ---------

   procedure Put
     (Observer : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Process  : Rose.Objects.Object_Id)
   is
      Name : constant String := Observer.Process_Name (Process);
      State, Priority, Flags, Faults : Rose.Words.Word;
      CPU_Ticks, Age_Ticks           : Rose.Words.Word_64;
      Invocations, Received          : Rose.Words.Word_64;
      Resident, Reserved             : Rose.Words.Word_64;
      Bank, Parent_Bank              : Rose.Words.Word;
   begin
      Observer.Get_State (Process, State, Priority, Flags, Faults);
      Observer.Get_Times (Process, CPU_Ticks, Age_Ticks);
      Observer.Get_Messages (Process, Invocations, Received);
      Observer.Get_Pages (Process, Resident, Reserved);
      Observer.Get_Banks (Process, Bank, Parent_Bank);

      Standard_Output.Put
        (Processes.Process_Info'
           (Process     => Rose.Words.Word_64 (Process),
            Name        =>
              Ada.Strings.Unbounded.To_Unbounded_String (Name),
            State       => State_Of (State, Flags),
            Priority    => Natural (Priority),
            Cpu_Time    => Units.Duration (CPU_Ticks * Tick),
            Invocations => Invocations,
            Received    => Received,
            Faults      => Rose.Words.Word_64 (Faults),
            Resident    => Bytes (Resident),
            Reserved    => Bytes (Reserved),
            Bank        => Natural (Bank),
            Parent_Bank => Natural (Parent_Bank),
            Started     =>
              Units.Time
                (if Age_Ticks * Tick < Now then Now - Age_Ticks * Tick
                 else 0),
            Persistent  => (Flags and Persistent_Flag) /= 0));
   end Put;

   --------------
   -- State_Of --
   --------------

   function State_Of
     (State : Rose.Words.Word;
      Flags : Rose.Words.Word)
      return Processes.Process_State
   is
   begin
      case State is
         when 1 =>
            return Processes.Starting;
         when 2 =>
            return Processes.Ready;
         when 3 =>
            return Processes.Running;
         when Blocked_State =>
            if (Flags and Paging_Flag) /= 0 then
               return Processes.Paging;
            elsif (Flags and Calling_Flag) /= 0 then
               return Processes.Calling;
            elsif (Flags and Receiving_Flag) /= 0 then
               return Processes.Receiving;
            else
               return Processes.Blocked;
            end if;
         when 5 =>
            return Processes.Interrupted;
         when 6 =>
            return Processes.Faulted;
         when 7 =>
            return Processes.Killed;
         when others =>
            return Processes.Blocked;
      end case;
   end State_Of;

begin

   --  The system observer is optional: petal gives it only under "sudo
   --  observe", and the null cap otherwise (ADR 0021, section 3). It sees
   --  everything, the user's sees every session of the user's, and the
   --  session's, which is the default, sees petal and its commands (ADR
   --  0054, section 2).

   if System_Observer_Service.Observer_Cap
     /= Rose.Capabilities.Null_Capability
   then
      List (System_Observer_Service);
   elsif User then
      List (User_Observer_Service);
   else
      List (Session_Observer_Service);
   end if;
end Rose.Core.Ps;
