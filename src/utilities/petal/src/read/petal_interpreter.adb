with Ada.Strings.Fixed;

with Ada_Text_IO;

with Rose.Interfaces.Commands.Interpreter.Server;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Server;
with Rose.Standard_Streams;

with Petal.Command_Launch;
with Petal.Read;

package body Petal_Interpreter is

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Interpreter_Server renames
     Rose.Interfaces.Commands.Interpreter.Server;
   package Writers renames Rose.Interfaces.Streams.Writer;

   Context : aliased Rose.Server.Server_Context;
   Created : Boolean := False;

   type Shell_Interpreter is
     limited new Interpreter_Server.Interpreter_Interface with
      record
         Ended : Boolean := False;
         --  End_Of_Input was called: the next line logs out.
      end record;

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
   --  ends the session instead.

   overriding function Prompt
     (Item : in out Shell_Interpreter)
      return String;
   --  Report the jobs that ended since the last line (#142), and give
   --  petal's prompt.

   overriding function Complete
     (Item   : in out Shell_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is (0);
   --  Nothing completes yet (#791).

   overriding function Completion_Start
     (Item : in out Shell_Interpreter)
      return Natural
   is (0);

   overriding function Candidate
     (Item  : in out Shell_Interpreter;
      Index : Positive)
      return String
   is ("");

   overriding function Candidate_Suffix
     (Item  : in out Shell_Interpreter;
      Index : Positive)
      return String
   is ("");

   overriding procedure Discard (Item : in out Shell_Interpreter) is null;
   --  A command line is never more than one line.

   overriding procedure End_Of_Input (Item : in out Shell_Interpreter);

   procedure Flush_Output;
   --  Send what petal has written to where it is going now.

   The_Interpreter : aliased Shell_Interpreter;

   -------------------
   -- Create_Server --
   -------------------

   function Create_Server return Rose.Capabilities.Capability is
   begin
      Interpreter_Server.Attach (Context, The_Interpreter'Access);
      Petal.Command_Launch.Serve_Job_Ends (Context'Access);
      Created := True;
      return The_Interpreter.Interpreter_Cap;
   end Create_Server;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Shell_Interpreter) is
   begin
      Item.Ended := True;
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
      Logout    : constant Boolean :=
                    Item.Ended
                    or else Ada.Strings.Fixed.Trim
                      (Text, Ada.Strings.Both) = "logout";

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

      if Logout then
         Ada_Text_IO.Put_Line ("logout");
         Restore;
         return Interpreters.Finished;
      end if;

      Petal.Read.Execute (Text);
      Restore;
      return Interpreters.Done;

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

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      if Created then
         Rose.Server.Start_Server (Context);
      end if;
   end Start_Server;

end Petal_Interpreter;
