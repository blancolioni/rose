with Ada.Strings.Fixed;

with Ada_Text_IO;

with Rose.Interfaces.Commands.Interpreter.Server;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Server;
with Rose.Standard_Streams;

with Petal.Command_Launch;
with Petal.Command_Lines;
with Petal.Completion_Words;
with Petal.Read;
with Petal.Session;

package body Petal_Interpreter is

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Interpreter_Server renames
     Rose.Interfaces.Commands.Interpreter.Server;
   package Writers renames Rose.Interfaces.Streams.Writer;

   Context  : aliased Rose.Server.Server_Context;
   Attached : Boolean := False;
   --  The two objects are attached to Context.
   Serving  : Boolean := False;
   --  Create_Server was called: Start_Server serves Context.

   --  The candidates of the last Complete (#791), in order, each once,
   --  with what goes after each: a space, a '/' or a '=', or nothing if
   --  Suffix is NUL.

   Max_Candidates     : constant := 256;
   Max_Candidate_Text : constant := 8192;

   type Candidate_Entry is
      record
         First  : Positive := 1;
         Last   : Natural := 0;
         Suffix : Character := Character'Val (0);
      end record;

   Candidates      : array (1 .. Max_Candidates) of Candidate_Entry;
   Candidate_Count : Natural := 0;
   Candidate_Text  : String (1 .. Max_Candidate_Text);
   Text_Last       : Natural := 0;
   Start           : Natural := 0;

   procedure Add_Candidate
     (Name   : String;
      Suffix : Character);
   --  Add Name to the candidates, in its place, unless it is one of them
   --  already or there is no room.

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
   --  the background, and "logout" and "sign-out" sign out.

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
      Suffix : Character)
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
      Candidates (Place) := (Text_Last + 1, Text_Last + Name'Length, Suffix);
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
         Petal.Command_Launch.Serve_Job_Ends (Context'Access);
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
      begin
         if Starts_With_Prefix (Name) then
            Add_Candidate (Name, (if Is_Directory then '/' else ' '));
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
      Text      : constant String := Line;
      --  Line is in the message, which petal's own calls can reuse.
      Client    : Writers.Client.Writer_Client renames
                    Writers.Client.Writer_Client (Output);
      Saved_Out : constant Rose.Capabilities.Capability :=
                    Rose.Standard_Streams.Standard_Output;
      Saved_Err : constant Rose.Capabilities.Capability :=
                    Rose.Standard_Streams.Standard_Error;
      Trimmed   : constant String :=
                    Ada.Strings.Fixed.Trim (Text, Ada.Strings.Both);
      Logout    : constant Boolean :=
                    Item.Ended or else Trimmed = "logout";

      procedure Restore;
      --  Send petal's output where it went before, and let the writer
      --  go: a command that runs on, in the background, has its own cap.

      -------------
      -- Restore --
      -------------

      procedure Restore is
      begin
         Flush_Output;
         Rose.Standard_Streams.Set_Standard_Output (Saved_Out);
         Rose.Standard_Streams.Set_Standard_Error (Saved_Err);
         Client.Close;
      end Restore;

   begin
      Flush_Output;

      declare
         Write : constant Rose.Capabilities.Capability :=
                   Client.Get_Write_Cap;
      begin
         Rose.Standard_Streams.Set_Standard_Output (Write);
         Rose.Standard_Streams.Set_Standard_Error (Write);
      end;

      --  A command, such as a toolbar button, runs a line only in the
      --  background, so that it never reads the console beside the front
      --  end; and its logout ends the session signed in at the console,
      --  as sign-out does, because the front end, waiting for a key,
      --  can't be told that its session is over (#1720).

      if Item.Restricted then
         if Trimmed = "logout" or else Trimmed = "sign-out" then
            Petal.Read.Execute ("sign-out");
            Restore;
            return Interpreters.Done;
         elsif Trimmed /= ""
           and then not Petal.Command_Lines.Runs_In_Background (Trimmed)
         then
            Ada_Text_IO.Put_Line
              ("petal: a command can run a line only in the background: "
               & Trimmed);
            Restore;
            return Interpreters.Failed;
         end if;
      elsif Logout then
         Ada_Text_IO.Put_Line ("logout");
         Restore;
         return Interpreters.Finished;
      end if;

      Petal.Read.Execute (Text);
      Restore;

      --  Only an interrupted line is told apart: a line that fails
      --  returns Done, so that a script goes on after it, as it always
      --  has (#1076).

      return (if Petal.Read.Interrupted then Interpreters.Interrupted
              else Interpreters.Done);

   exception
      when others =>
         Restore;
         raise;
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
      Petal.Command_Launch.Collect_Jobs;
      Flush_Output;
      return "petal> ";
   end Prompt;

   ----------------------
   -- Serve_While_Jobs --
   ----------------------

   procedure Serve_While_Jobs is
   begin
      if not Attached then
         return;
      end if;

      --  A job's end is held by the server loop's handler until
      --  Collect_Jobs collects it, which reports it, as a prompt would.

      while Petal.Command_Launch.Has_Jobs loop
         Rose.Server.Receive_Message (Context);
         Petal.Command_Launch.Collect_Jobs;
         Flush_Output;
      end loop;
   end Serve_While_Jobs;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      if Serving then
         Rose.Server.Start_Server (Context);
      end if;
   end Start_Server;

end Petal_Interpreter;
