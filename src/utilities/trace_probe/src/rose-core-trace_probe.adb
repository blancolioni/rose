with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Objects;

procedure Rose.Core.Trace_Probe
  (Session_Observer_Service : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   Session_Tracer_Service   : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
   System_Tracer_Service    : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class)
is
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;

   Idle_Oid : constant Rose.Objects.Object_Id := 1;
   --  The kernel's idle process, which is in no session.

   Test_Flags : constant Rose.Words.Word := 3;
   --  Calls and replies (Rose.Trace_Flags).

   Own : Rose.Objects.Object_Id := 0;
   --  Trace_probe's own process, which the session's observer finds.

   procedure Check (Name : String; Ok : Boolean);
   --  Write the check Name, and ok or FAIL.

   function Find_Own return Rose.Objects.Object_Id;
   --  The process that the session's observer names trace_probe, or 0.

   function Refused
     (Tracer  : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Process : Rose.Objects.Object_Id)
      return Boolean;
   --  Tracer refuses to read Process's flags.

   function Flags_Are
     (Tracer  : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word)
      return Boolean;
   --  Tracer reads Process's flags as Flags.

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Ada.Text_IO.Put_Line
        ("trace_probe: " & Name & ": " & (if Ok then "ok" else "FAIL"));
   end Check;

   --------------
   -- Find_Own --
   --------------

   function Find_Own return Rose.Objects.Object_Id is
      Process : Rose.Objects.Object_Id :=
                  Session_Observer_Service.Next_Process (0);
   begin
      while Process /= 0 loop
         begin
            if Session_Observer_Service.Process_Name (Process)
              = "trace_probe"
            then
               return Process;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
         Process := Session_Observer_Service.Next_Process (Process);
      end loop;
      return 0;
   end Find_Own;

   ---------------
   -- Flags_Are --
   ---------------

   function Flags_Are
     (Tracer  : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word)
      return Boolean
   is
   begin
      return Tracer.Get_Trace (Process) = Flags;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Flags_Are;

   -------------
   -- Refused --
   -------------

   function Refused
     (Tracer  : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Process : Rose.Objects.Object_Id)
      return Boolean
   is
   begin
      --  In a block, so that this function's handler takes the
      --  refusal: one raised in the declarations would pass it by.

      declare
         Flags : constant Rose.Words.Word := Tracer.Get_Trace (Process);
         pragma Unreferenced (Flags);
      begin
         return False;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return True;
   end Refused;

begin
   Own := Find_Own;
   Check ("the session's observer finds trace_probe", Own /= 0);
   if Own = 0 then
      return;
   end if;

   Check ("the session's tracer is given",
          Session_Tracer_Service.Tracer_Cap
          /= Rose.Capabilities.Null_Capability);
   Check ("own flags start clear",
          Flags_Are (Session_Tracer_Service, Own, 0));

   begin
      Session_Tracer_Service.Set_Trace (Own, Test_Flags);
      Check ("the session's tracer sets own flags",
             Flags_Are (Session_Tracer_Service, Own, Test_Flags));
      Session_Tracer_Service.Set_Trace (Own, 0);
      Check ("and clears them", Flags_Are (Session_Tracer_Service, Own, 0));
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Check ("the session's tracer sets own flags", False);
   end;

   Check ("the session's tracer refuses idle",
          Refused (Session_Tracer_Service, Idle_Oid));

   if System_Tracer_Service.Tracer_Cap
     = Rose.Capabilities.Null_Capability
   then
      Check ("no system tracer", True);
   else
      Check ("the system tracer reads idle's flags",
             Flags_Are (System_Tracer_Service, Idle_Oid, 0));
      begin
         System_Tracer_Service.Set_Trace (Own, Test_Flags);
         Check ("the system tracer sets own flags",
                Flags_Are (Session_Tracer_Service, Own, Test_Flags));
         System_Tracer_Service.Set_Trace (Own, 0);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Check ("the system tracer sets own flags", False);
      end;
   end if;

   Check ("done", True);
end Rose.Core.Trace_Probe;
