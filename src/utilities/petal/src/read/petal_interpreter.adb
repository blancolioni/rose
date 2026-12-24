with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Ada_Text_IO;

with Rose.Interfaces.Commands.Interpreter.Server;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;

with Petal.Command_Launch;
with Petal.Command_Lines;
with Petal.Completion_Words;
with Petal.Name_Case;
with Petal.Read;
with Petal.Serving;
with Petal.Session;

package body Petal_Interpreter is

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Interpreter_Server renames
     Rose.Interfaces.Commands.Interpreter.Server;
   package Writers renames Rose.Interfaces.Streams.Writer;

   Context  : Rose.Server.Server_Context renames Petal.Serving.Context;
   Attached : Boolean := False;
   --  The two objects are attached to Context.
   Serving  : Boolean := False;
   --  Create_Server was called: Start_Server runs the lines.

   --  A line runs in petal's main task, while the server task answers
   --  calls (#1969). Execute posts the line and defers its call, which
   --  the server task runs again when the line is done, and which then
   --  returns the line's result. One line runs at a time: an Execute
   --  that comes while one is posted or running waits for it.

   type Line_State is (Idle, Posted, Running, Done);

   protected Lines is

      function State return Line_State;

      function Owner return Boolean;
      --  Whether the line is the restricted object's.

      procedure Post
        (Line       : String;
         Write      : Rose.Capabilities.Capability;
         Restricted : Boolean;
         Logout     : Boolean);
      --  Idle: post Line, which writes to Write.

      procedure Take
        (Line       : out Ada.Strings.Unbounded.Unbounded_String;
         Write      : out Rose.Capabilities.Capability;
         Restricted : out Boolean;
         Logout     : out Boolean;
         Taken      : out Boolean);
      --  Posted: take the line, to run it.

      procedure Finish
        (Result : Interpreters.Execute_Result;
         Raised : Boolean);
      --  Running: the line is done, with Result, or with an exception.

      procedure Collect
        (Result : out Interpreters.Execute_Result;
         Raised : out Boolean;
         Write  : out Rose.Capabilities.Capability);
      --  Done: take the result, and go back to Idle.

   private
      Current     : Line_State := Idle;
      Text        : Ada.Strings.Unbounded.Unbounded_String;
      Write_Cap   : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
      Is_Owner    : Boolean := False;
      Is_Logout   : Boolean := False;
      Line_Result : Interpreters.Execute_Result := Interpreters.Done;
      Line_Raised : Boolean := False;
   end Lines;

   procedure Drop_Done_Line;
   --  After the deferred calls have run again: a line that is still done
   --  has no call to answer, as when its caller wasn't restored, or its
   --  call found no room to wait. Let it go, so that the next one runs.

   procedure Run_Line;
   --  Run the posted line, if there is one, with petal's standard output
   --  and error sent to its writer.

   procedure Run_Lines (While_Jobs : Boolean);
   --  Run the lines that come, until no job is left if While_Jobs, and
   --  for good otherwise. While_Jobs, collect the jobs that end too.

   --  The candidates of the last Complete (#791), in order, each once,
   --  with what goes after each: a space, a '/' or a '=', or nothing if
   --  Suffix is NUL. A Folded candidate is a name that starts with the
   --  word only if case is ignored (#2030).

   Max_Candidates     : constant := 256;
   Max_Candidate_Text : constant := 8192;

   type Candidate_Entry is
      record
         First  : Positive := 1;
         Last   : Natural := 0;
         Suffix : Character := Character'Val (0);
         Folded : Boolean := False;
      end record;

   Candidates      : array (1 .. Max_Candidates) of Candidate_Entry;
   Candidate_Count : Natural := 0;
   Candidate_Text  : String (1 .. Max_Candidate_Text);
   Text_Last       : Natural := 0;
   Start           : Natural := 0;

   procedure Add_Candidate
     (Name   : String;
      Suffix : Character;
      Folded : Boolean := False);
   --  Add Name to the candidates, in its place, unless it is one of them
   --  already or there is no room.

   procedure Drop_Folded_Candidates;
   --  If a candidate starts with the word as it was typed, drop those
   --  that start with it only if case is ignored: a name in another
   --  case is offered only when nothing matches the case typed (#2030).

   function Candidate_Name (Index : Positive) return String
   is (Candidate_Text (Candidates (Index).First .. Candidates (Index).Last));

   type Shell_Interpreter (Restricted : Boolean) is
     limited new Interpreter_Server.Interpreter_Interface with
      record
         Ended : Boolean := False;
         --  End_Of_Input was called: the next line logs out.
      end record;
   --  Restricted: the object for commands with the Interpreter_Service
   --  role (#1720), which runs only background lines, takes logout as
   --  sign-out, and ignores End_Of_Input.

   overriding function Interpreter_Cap
     (Item : in out Shell_Interpreter)
      return Rose.Capabilities.Capability
   is (Interpreter_Server.Cap_Of (Context, Item));

   overriding function Execute
     (Item   : in out Shell_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result;
   --  Run Line, with petal's standard output and error, and so the
   --  command's, sent to Output. "logout", or any line after End_Of_Input,
   --  ends the session instead. Restricted, Line fails unless it runs in
   --  the background, and "logout" and "sign-out" sign out. The line runs
   --  in the main task, and the call is answered when it is done.

   overriding function Prompt
     (Item : in out Shell_Interpreter)
      return String;
   --  Report the jobs that ended since the last line (#142), and give
   --  petal's prompt.

   overriding function Complete
     (Item   : in out Shell_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural;
   --  The candidates for the word before Cursor (#791): a command's name,
   --  petal's own or the registry's; an option of the command, after
   --  "--"; a named directory, after "//"; or else an entry of the
   --  directory that the word's path names, or of the current one.

   overriding function Completion_Start
     (Item : in out Shell_Interpreter)
      return Natural
   is (Start);

   overriding function Candidate
     (Item  : in out Shell_Interpreter;
      Index : Positive)
      return String
   is (if Index <= Candidate_Count then Candidate_Name (Index) else "");

   overriding function Candidate_Suffix
     (Item  : in out Shell_Interpreter;
      Index : Positive)
      return String
   is (if Index > Candidate_Count
         or else Candidates (Index).Suffix = Character'Val (0)
       then ""
       else (1 => Candidates (Index).Suffix));

   overriding procedure Discard (Item : in out Shell_Interpreter) is null;
   --  A command line is never more than one line.

   overriding procedure End_Of_Input (Item : in out Shell_Interpreter);

   procedure Flush_Output;
   --  Send what petal has written to where it is going now.

   procedure Attach_Objects;
   --  Attach the two objects to Context, and serve the jobs' ends there,
   --  unless that is done already.

   The_Interpreter         : aliased Shell_Interpreter (Restricted => False);
   The_Command_Interpreter : aliased Shell_Interpreter (Restricted => True);

   -------------------
   -- Add_Candidate --
   -------------------

   procedure Add_Candidate
     (Name   : String;
      Suffix : Character;
      Folded : Boolean := False)
   is
      Place : Positive := Candidate_Count + 1;
   begin
      if Name = "" then
         return;
      end if;

      for Index in 1 .. Candidate_Count loop
         declare
            Other : constant String := Candidate_Name (Index);
         begin
            if Other = Name then
               return;
            elsif Name < Other then
               Place := Index;
               exit;
            end if;
         end;
      end loop;

      if Candidate_Count = Max_Candidates
        or else Text_Last + Name'Length > Max_Candidate_Text
      then
         return;
      end if;

      Candidates (Place + 1 .. Candidate_Count + 1) :=
        Candidates (Place .. Candidate_Count);
      Candidates (Place) :=
        (Text_Last + 1, Text_Last + Name'Length, Suffix, Folded);
      Candidate_Text (Text_Last + 1 .. Text_Last + Name'Length) := Name;
      Text_Last := Text_Last + Name'Length;
      Candidate_Count := Candidate_Count + 1;
   end Add_Candidate;

   --------------------
   -- Attach_Objects --
   --------------------

   procedure Attach_Objects is
   begin
      if not Attached then
         Interpreter_Server.Attach (Context, The_Interpreter'Access);
         Interpreter_Server.Attach (Context, The_Command_Interpreter'Access);
         Petal.Serving.Wake_On (Interpreters.Execute_Endpoint);
         Petal.Serving.Wake_On (Interpreters.Prompt_Endpoint);
         Petal.Serving.Wake_On (Interpreters.Complete_Endpoint);
         Petal.Serving.Set_After_Wake (Drop_Done_Line'Access);
         Petal.Serving.Start;
         Attached := True;
      end if;
   end Attach_Objects;

   -----------------------------
   -- Command_Interpreter_Cap --
   -----------------------------

   function Command_Interpreter_Cap return Rose.Capabilities.Capability is
   begin
      Attach_Objects;
      return The_Command_Interpreter.Interpreter_Cap;
   end Command_Interpreter_Cap;

   --------------
   -- Complete --
   --------------

   overriding function Complete
     (Item   : in out Shell_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is
      pragma Unreferenced (Item);
      use Petal.Completion_Words;

      Text   : constant String (1 .. Line'Length) := Line;
      --  Line is in the message, which petal's own calls reuse.
      Word   : constant Completion_Word := Find_Word (Text, Cursor);
      Prefix : constant String :=
                 Text (Word.Prefix.First .. Word.Prefix.Last);

      function Starts_With_Prefix (Name : String) return Boolean
      is (Name'Length >= Prefix'Length
          and then Name (Name'First .. Name'First + Prefix'Length - 1)
                     = Prefix);

      View_Mark : constant Natural :=
                    Ada.Strings.Fixed.Index (Prefix, ";");
      --  Where the ";" of NAME;KIND is in Prefix, or 0: after it, Tab
      --  completes the kind that NAME is viewed as (#2027).

      procedure Add_Command (Name : String);
      procedure Add_Entry (Name : String; Is_Directory : Boolean);
      procedure Add_Option (Name : String; Takes_Value : Boolean);
      procedure Add_Root (Name : String);
      procedure Add_View_Kind (Kind_Name : String);

      -----------------
      -- Add_Command --
      -----------------

      procedure Add_Command (Name : String) is
      begin
         Add_Candidate (Name, ' ');
      end Add_Command;

      ---------------
      -- Add_Entry --
      ---------------

      procedure Add_Entry (Name : String; Is_Directory : Boolean) is
         Suffix : constant Character := (if Is_Directory then '/' else ' ');
      begin
         if Starts_With_Prefix (Name) then
            Add_Candidate (Name, Suffix);
         elsif Petal.Name_Case.Starts_Ignoring_Case (Name, Prefix) then
            Add_Candidate (Name, Suffix, Folded => True);
         end if;
      end Add_Entry;

      ----------------
      -- Add_Option --
      ----------------

      procedure Add_Option (Name : String; Takes_Value : Boolean) is
      begin
         Add_Candidate (Name, (if Takes_Value then '=' else ' '));
      end Add_Option;

      --------------
      -- Add_Root --
      --------------

      procedure Add_Root (Name : String) is
      begin
         if Starts_With_Prefix (Name) then
            Add_Candidate (Name, '/');
         elsif Petal.Name_Case.Starts_Ignoring_Case (Name, Prefix) then
            Add_Candidate (Name, '/', Folded => True);
         end if;
      end Add_Root;

      -------------------
      -- Add_View_Kind --
      -------------------

      procedure Add_View_Kind (Kind_Name : String) is
         Typed : constant String := Prefix (View_Mark + 1 .. Prefix'Last);

         function Lower (Ch : Character) return Character
         is (if Ch in 'A' .. 'Z'
             then Character'Val (Character'Pos (Ch) + 32)
             else Ch);

      begin

         --  A kind is read without regard to case, as petal reads it in
         --  a path, and completes as Rose spells it.

         if Kind_Name'Length < Typed'Length then
            return;
         end if;
         for I in 0 .. Typed'Length - 1 loop
            if Lower (Kind_Name (Kind_Name'First + I))
              /= Lower (Typed (Typed'First + I))
            then
               return;
            end if;
         end loop;

         Add_Candidate (Prefix (Prefix'First .. View_Mark) & Kind_Name, '/');
      end Add_View_Kind;

   begin
      if Petal.Serving.Defer_If_Working then
         return 0;
      end if;

      Candidate_Count := 0;
      Text_Last := 0;
      Start := Word.Start;

      case Word.Kind is
         when No_Word =>
            null;
         when Command_Word =>
            Petal.Command_Launch.List_Commands (Prefix, Add_Command'Access);
         when Option_Word =>
            Petal.Command_Launch.List_Options
              (Text (Word.Command.First .. Word.Command.Last),
               Prefix, Add_Option'Access);
         when Root_Word =>
            Petal.Session.List_Roots (Add_Root'Access);
         when Path_Word =>
            if View_Mark = 0 then
               Petal.Session.List_Directory
                 (Text (Word.Directory.First .. Word.Directory.Last),
                  Add_Entry'Access);
            else
               Petal.Session.List_View_Kinds
                 (Text (Word.Directory.First .. Word.Directory.Last),
                  Prefix (Prefix'First .. View_Mark - 1),
                  Add_View_Kind'Access);
            end if;
      end case;

      Drop_Folded_Candidates;
      return Candidate_Count;
   end Complete;

   -------------------
   -- Create_Server --
   -------------------

   function Create_Server return Rose.Capabilities.Capability is
   begin
      Attach_Objects;
      Serving := True;
      return The_Interpreter.Interpreter_Cap;
   end Create_Server;

   --------------------
   -- Drop_Done_Line --
   --------------------

   procedure Drop_Done_Line is
      Unused_Result : Interpreters.Execute_Result;
      Unused_Raised : Boolean;
      Write         : Rose.Capabilities.Capability;
   begin
      if Lines.State = Done then
         Lines.Collect (Unused_Result, Unused_Raised, Write);
         Rose.System_Calls.Delete_Cap (Write);
         Rose.Server.Unblock_Endpoint
           (Context, Interpreters.Execute_Endpoint);
      end if;
   end Drop_Done_Line;

   ----------------------------
   -- Drop_Folded_Candidates --
   ----------------------------

   procedure Drop_Folded_Candidates is
      Kept : Natural := 0;
   begin
      if (for all Index in 1 .. Candidate_Count =>
            Candidates (Index).Folded)
      then
         return;
      end if;

      for Index in 1 .. Candidate_Count loop
         if not Candidates (Index).Folded then
            Kept := Kept + 1;
            Candidates (Kept) := Candidates (Index);
         end if;
      end loop;
      Candidate_Count := Kept;
   end Drop_Folded_Candidates;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Shell_Interpreter) is
   begin
      --  Only the front end's input ends the session: a command's
      --  End_Of_Input isn't the user's.

      if not Item.Restricted then
         Item.Ended := True;
      end if;
   end End_Of_Input;

   -------------
   -- Execute --
   -------------

   overriding function Execute
     (Item   : in out Shell_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result
   is
      Client : Writers.Client.Writer_Client renames
                 Writers.Client.Writer_Client (Output);
   begin
      case Lines.State is
         when Idle =>
            declare
               Text    : constant String := Line;
               --  Line is in the message, which petal's own calls can
               --  reuse.
               Trimmed : constant String :=
                           Ada.Strings.Fixed.Trim (Text, Ada.Strings.Both);
            begin
               Lines.Post
                 (Line       => Text,
                  Write      => Client.Get_Write_Cap,
                  Restricted => Item.Restricted,
                  Logout     => Item.Ended or else Trimmed = "logout");
            end;
            Petal.Serving.Notify;

         when Done =>

            --  The call that posted the line is run again: answer it, and
            --  let the writer go, as a command that runs on in the
            --  background has its own cap.

            if Lines.Owner = Item.Restricted then
               declare
                  Result : Interpreters.Execute_Result;
                  Raised : Boolean;
                  Write  : Rose.Capabilities.Capability;
               begin
                  Lines.Collect (Result, Raised, Write);
                  Rose.System_Calls.Delete_Cap (Write);
                  Client.Close;
                  if Raised then
                     raise Program_Error;
                  end if;
                  return Result;
               end;
            end if;

         when Posted | Running =>
            null;
      end case;

      Petal.Serving.Defer;
      return Interpreters.Done;
   end Execute;

   ------------------
   -- Flush_Output --
   ------------------

   procedure Flush_Output is
   begin
      Ada_Text_IO.Flush (Ada_Text_IO.Standard_Output);
      Ada_Text_IO.Flush (Ada_Text_IO.Standard_Error);
   end Flush_Output;

   ------------
   -- Prompt --
   ------------

   overriding function Prompt
     (Item : in out Shell_Interpreter)
      return String
   is
      pragma Unreferenced (Item);
   begin
      if Petal.Serving.Defer_If_Working then
         return "";
      end if;
      Petal.Command_Launch.Collect_Jobs;
      Flush_Output;
      return "petal> ";
   end Prompt;

   -----------
   -- Lines --
   -----------

   protected body Lines is

      -------------
      -- Collect --
      -------------

      procedure Collect
        (Result : out Interpreters.Execute_Result;
         Raised : out Boolean;
         Write  : out Rose.Capabilities.Capability)
      is
      begin
         Result := Line_Result;
         Raised := Line_Raised;
         Write := Write_Cap;
         Write_Cap := Rose.Capabilities.Null_Capability;
         Text := Ada.Strings.Unbounded.Null_Unbounded_String;
         Current := Idle;
      end Collect;

      ------------
      -- Finish --
      ------------

      procedure Finish
        (Result : Interpreters.Execute_Result;
         Raised : Boolean)
      is
      begin
         Line_Result := Result;
         Line_Raised := Raised;
         Current := Done;
      end Finish;

      -----------
      -- Owner --
      -----------

      function Owner return Boolean is (Is_Owner);

      ----------
      -- Post --
      ----------

      procedure Post
        (Line       : String;
         Write      : Rose.Capabilities.Capability;
         Restricted : Boolean;
         Logout     : Boolean)
      is
      begin
         Text := Ada.Strings.Unbounded.To_Unbounded_String (Line);
         Write_Cap := Write;
         Is_Owner := Restricted;
         Is_Logout := Logout;
         Current := Posted;
      end Post;

      -----------
      -- State --
      -----------

      function State return Line_State is (Current);

      ----------
      -- Take --
      ----------

      procedure Take
        (Line       : out Ada.Strings.Unbounded.Unbounded_String;
         Write      : out Rose.Capabilities.Capability;
         Restricted : out Boolean;
         Logout     : out Boolean;
         Taken      : out Boolean)
      is
      begin
         Taken := Current = Posted;
         Line := Text;
         Write := Write_Cap;
         Restricted := Is_Owner;
         Logout := Is_Logout;
         if Taken then
            Current := Running;
         end if;
      end Take;

   end Lines;

   --------------
   -- Run_Line --
   --------------

   procedure Run_Line is
      Line       : Ada.Strings.Unbounded.Unbounded_String;
      Write      : Rose.Capabilities.Capability;
      Restricted : Boolean;
      Logout     : Boolean;
      Taken      : Boolean;
      Result     : Interpreters.Execute_Result := Interpreters.Done;
      Raised     : Boolean := False;
      Saved_Out  : constant Rose.Capabilities.Capability :=
                     Rose.Standard_Streams.Standard_Output;
      Saved_Err  : constant Rose.Capabilities.Capability :=
                     Rose.Standard_Streams.Standard_Error;
   begin
      Lines.Take (Line, Write, Restricted, Logout, Taken);
      if not Taken then
         return;
      end if;

      Flush_Output;
      Rose.Standard_Streams.Set_Standard_Output (Write);
      Rose.Standard_Streams.Set_Standard_Error (Write);

      declare
         Text    : constant String := Ada.Strings.Unbounded.To_String (Line);
         Trimmed : constant String :=
                     Ada.Strings.Fixed.Trim (Text, Ada.Strings.Both);
      begin

         --  A command, such as a toolbar button, runs a line only in the
         --  background, so that it never reads the console beside the
         --  front end; and its logout ends the session signed in at the
         --  console, as sign-out does, because the front end, waiting for
         --  a key, can't be told that its session is over (#1720).

         if Restricted
           and then (Trimmed = "logout" or else Trimmed = "sign-out")
         then
            Petal.Read.Execute ("sign-out");
         elsif Restricted
           and then Trimmed /= ""
           and then not Petal.Command_Lines.Runs_In_Background (Trimmed)
         then
            Ada_Text_IO.Put_Line
              ("petal: a command can run a line only in the background: "
               & Trimmed);
            Result := Interpreters.Failed;
         elsif not Restricted and then Logout then
            Ada_Text_IO.Put_Line ("logout");
            Result := Interpreters.Finished;
         else
            Petal.Read.Execute (Text);

            --  Only an interrupted line is told apart: a line that fails
            --  returns Done, so that a script goes on after it, as it
            --  always has (#1076).

            if Petal.Read.Interrupted then
               Result := Interpreters.Interrupted;
            end if;
         end if;

      exception
         when others =>
            Raised := True;
      end;

      --  Send petal's output where it went before.

      Flush_Output;
      Rose.Standard_Streams.Set_Standard_Output (Saved_Out);
      Rose.Standard_Streams.Set_Standard_Error (Saved_Err);
      Lines.Finish (Result, Raised);
   end Run_Line;

   ---------------
   -- Run_Lines --
   ---------------

   procedure Run_Lines (While_Jobs : Boolean) is
   begin
      Petal.Serving.Start;
      loop
         Run_Line;

         --  A job's end is kept by the server task until Collect_Jobs
         --  collects it, which reports it, as a prompt would.

         if While_Jobs then
            Petal.Command_Launch.Collect_Jobs;
            Flush_Output;
         end if;

         --  The calls that waited while petal ran the line run now: the
         --  line's own Execute is answered, and the next one is posted.

         Petal.Serving.Release;
         exit when While_Jobs
           and then not Petal.Command_Launch.Has_Jobs
           and then Lines.State /= Posted;
         if Lines.State /= Posted then
            Petal.Serving.Wait;
         end if;
         Petal.Serving.Hold;
      end loop;
      Petal.Serving.Hold;
   end Run_Lines;

   ----------------------
   -- Serve_While_Jobs --
   ----------------------

   procedure Serve_While_Jobs is
   begin
      if Attached then
         Run_Lines (While_Jobs => True);
      end if;
   end Serve_While_Jobs;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      if Serving then
         Run_Lines (While_Jobs => False);
      end if;
   end Start_Server;

end Petal_Interpreter;
