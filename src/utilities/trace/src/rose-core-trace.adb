with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Objects;
with Rose.Trace_Flags;
with Rose.Words;

with Rose.Interfaces.Objects;

procedure Rose.Core.Trace
  (Session_Observer_Service : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   User_Observer_Service    : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   System_Observer_Service  : in out
     Rose.Interfaces.Processes.Observer.Observer_Object'Class;
   Session_Tracer_Service   : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
   User_Tracer_Service      : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
   System_Tracer_Service    : in out
     Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
   Process                  : String;
   Flags                    : Rose.Command_Line.String_List;
   User                     : Boolean := False)
is
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;

   Flag_List : constant String :=
                 "calls, replies, page-faults, port-io, events and children";

   Setting   : constant Boolean := Rose.Command_Line.Length (Flags) > 0;
   --  True if trace sets the flags; otherwise it only shows them.

   New_Flags : Rose.Words.Word := 0;
   --  The flags that trace sets, if Setting.

   function Flag_Of (Name : String) return Rose.Words.Word;
   --  The bit that Name gives (Rose.Trace_Flags), or 0 if it names none.

   function Is_Object_Id (Text : String) return Boolean
   is (Text'Length in 1 .. 19
       and then (for all Ch of Text => Ch in '0' .. '9'));
   --  True if Text is a number, which is taken as an object id. Nineteen
   --  digits are always less than 2 ** 64.

   function Names_Of (Value : Rose.Words.Word) return String;
   --  The names of the flags in Value, separated by spaces, or "none".

   function Object_Id_Of (Text : String) return Rose.Objects.Object_Id
     with Pre => Is_Object_Id (Text);
   --  The object id that Text gives in decimal.

   procedure Parse_Flags;
   --  Set New_Flags from Flags. Fails for a word that isn't a flag, or
   --  for off with other words.

   procedure Trace_Process
     (Tracer : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Target : Rose.Objects.Object_Id;
      Name   : String);
   --  Set Target's flags if Setting, and write its name, its object id
   --  and its flags. Raises Invocation_Error if Tracer refuses Target.

   procedure Trace_With
     (Tracer        : in out
        Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Observer      : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Have_Observer : Boolean;
      Name_Needs    : String);
   --  Trace each process that Process names through Tracer, finding the
   --  processes and their names with Observer if Have_Observer. Fails if
   --  there is none, or if Process is a name and there is no observer, when
   --  Name_Needs is what the user has to give for one.

   -------------
   -- Flag_Of --
   -------------

   function Flag_Of (Name : String) return Rose.Words.Word is
   begin
      if Name = "calls" then
         return Rose.Trace_Flags.Calls;
      elsif Name = "replies" then
         return Rose.Trace_Flags.Replies;
      elsif Name = "page-faults" then
         return Rose.Trace_Flags.Page_Faults;
      elsif Name = "port-io" then
         return Rose.Trace_Flags.Port_IO;
      elsif Name = "events" then
         return Rose.Trace_Flags.Events;
      elsif Name = "children" then
         return Rose.Trace_Flags.Children;
      else
         return 0;
      end if;
   end Flag_Of;

   --------------
   -- Names_Of --
   --------------

   function Names_Of (Value : Rose.Words.Word) return String is

      function Add (Bit : Rose.Words.Word; Name : String) return String
      is (if (Value and Bit) /= 0 then " " & Name else "");

      Names : constant String :=
                Add (Rose.Trace_Flags.Calls, "calls")
                & Add (Rose.Trace_Flags.Replies, "replies")
                & Add (Rose.Trace_Flags.Page_Faults, "page-faults")
                & Add (Rose.Trace_Flags.Port_IO, "port-io")
                & Add (Rose.Trace_Flags.Events, "events")
                & Add (Rose.Trace_Flags.Children, "children");
   begin
      if Names = "" then
         return "none";
      else
         return Names (Names'First + 1 .. Names'Last);
      end if;
   end Names_Of;

   ------------------
   -- Object_Id_Of --
   ------------------

   function Object_Id_Of (Text : String) return Rose.Objects.Object_Id is
      Result : Rose.Objects.Object_Id := 0;
   begin
      for Ch of Text loop
         Result := Result * 10
           + Rose.Objects.Object_Id
               (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      return Result;
   end Object_Id_Of;

   -----------------
   -- Parse_Flags --
   -----------------

   procedure Parse_Flags is
      Count : constant Natural := Rose.Command_Line.Length (Flags);
   begin
      for Index in 1 .. Count loop
         declare
            Name : constant String :=
                     Rose.Command_Line.Element (Flags, Index);
            Bit  : constant Rose.Words.Word := Flag_Of (Name);
         begin
            if Name = "off" then
               if Count > 1 then
                  raise Rose.Command_Line.Command_Failed
                    with "off clears every flag, and takes no others";
               end if;
            elsif Bit = 0 then
               raise Rose.Command_Line.Command_Failed
                 with "no flag '" & Name & "': the flags are " & Flag_List;
            else
               New_Flags := New_Flags or Bit;
            end if;
         end;
      end loop;
   end Parse_Flags;

   -------------------
   -- Trace_Process --
   -------------------

   procedure Trace_Process
     (Tracer : in out Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Target : Rose.Objects.Object_Id;
      Name   : String)
   is
      Id : constant String := Rose.Objects.Object_Id'Image (Target);
   begin
      if Setting then
         Tracer.Set_Trace (Target, New_Flags);
      end if;

      declare
         Current : constant Rose.Words.Word := Tracer.Get_Trace (Target);
      begin
         Ada.Text_IO.Put_Line
           ((if Name = "" then Id (Id'First + 1 .. Id'Last)
             else Name & Id)
            & ": " & Names_Of (Current));
      end;
   end Trace_Process;

   ----------------
   -- Trace_With --
   ----------------

   procedure Trace_With
     (Tracer        : in out
        Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;
      Observer      : in out
        Rose.Interfaces.Processes.Observer.Observer_Object'Class;
      Have_Observer : Boolean;
      Name_Needs    : String)
   is
      Found : Boolean := False;
   begin
      if Is_Object_Id (Process) then
         declare
            Target : constant Rose.Objects.Object_Id :=
                       Object_Id_Of (Process);

            function Name return String;

            ----------
            -- Name --
            ----------

            function Name return String is
            begin
               if Have_Observer then
                  return Observer.Process_Name (Target);
               else
                  return "";
               end if;
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  return "";
            end Name;

         begin
            Trace_Process (Tracer, Target, Name);
            Found := True;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      elsif not Have_Observer then
         raise Rose.Command_Line.Command_Failed
           with "finding '" & Process & "' by name needs " & Name_Needs
           & "; an object id needs only the tracer";
      else
         declare
            Target : Rose.Objects.Object_Id := Observer.Next_Process (0);
         begin
            while Target /= 0 loop

               --  As in inspect, a process that ends while trace reads it
               --  is left out, and the next is still the one after its
               --  object id.

               begin
                  if Observer.Process_Name (Target) = Process then
                     Trace_Process (Tracer, Target, Process);
                     Found := True;
                  end if;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;
               Target := Observer.Next_Process (Target);
            end loop;
         end;
      end if;

      if not Found then
         raise Rose.Command_Line.Command_Failed
           with "no process '" & Process & "' that trace can see";
      end if;
   end Trace_With;

begin
   Parse_Flags;

   --  The tracers are chosen as inspect chooses its observers (ADR 0083,
   --  section 4): the system tracer under "sudo debug", which petal gives
   --  only then, and the null cap otherwise (ADR 0021, section 3); the
   --  user's with -u; and the session's by default. Each scope's names
   --  come from the observer of the same scope. The system observer is
   --  given only under "sudo observe", so a system process is named under
   --  "sudo observe,debug": naming it is observing it.

   if System_Tracer_Service.Tracer_Cap
     /= Rose.Capabilities.Null_Capability
   then
      Trace_With
        (System_Tracer_Service, System_Observer_Service,
         Have_Observer =>
           System_Observer_Service.Observer_Cap
             /= Rose.Capabilities.Null_Capability,
         Name_Needs    => "sudo observe,debug");
   elsif User then
      Trace_With (User_Tracer_Service, User_Observer_Service,
                  Have_Observer => True, Name_Needs => "");
   else
      Trace_With (Session_Tracer_Service, Session_Observer_Service,
                  Have_Observer => True, Name_Needs => "");
   end if;
end Rose.Core.Trace;
