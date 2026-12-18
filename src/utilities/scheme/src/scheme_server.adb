with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Strings.Unbounded;
with Ada.Wide_Wide_Text_IO;

with Raven;

with Rose.Command_Line;
with Rose.Interfaces.Commands.Interpreter.Server;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Interfaces.Streams.Writer;
with Rose.Script_Runners;
with Rose.Server;
with Rose.Signals;
with Rose.Standard_Streams;
with Rose.System_Calls;

with Scheme_Forms;

package body Scheme_Server is

   use Ada.Strings.Unbounded;

   package Text renames Ada.Wide_Wide_Text_IO;
   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Interpreter_Server renames
     Rose.Interfaces.Commands.Interpreter.Server;
   package Writers renames Rose.Interfaces.Streams.Writer;

   package Form_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   package Name_Sets is
     new Ada.Containers.Indefinite_Ordered_Sets (String);

   function Decode (S : String) return Wide_Wide_String
     renames Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Decode;

   function Encode
     (Item       : Wide_Wide_String;
      Output_BOM : Boolean := False)
      return String
     renames Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Encode;

   Standard_Libraries : constant String :=
     "(import (scheme base) (scheme write) (scheme cxr) (scheme inexact)"
     & " (scheme lazy))";
   --  What a program at the prompt has from the start.

   LF : constant Wide_Wide_Character := Wide_Wide_Character'Val (10);

   Quiet_Mode : Boolean := False;
   Limit      : Natural := 0;
   --  Start's Quiet and Step_Limit.

   --  The machine's host: what a form writes, and what goes wrong, goes
   --  to the writer that Execute was given, except that with QUIET what
   --  goes wrong goes to standard error; read-char reads standard input.
   --  It is also how the loop knows whether a form's output ended in the
   --  middle of a line, which the next prompt mustn't follow on, and
   --  whether a line reported an error.

   Buffer_Size : constant := 1024;
   --  What the host writes at once: a call carries at most 4096 bytes
   --  (#1347), and a character is at most four of them.

   type Console_Host is new Raven.IO_Interface with
      record
         Writer       : access Writers.Writer_Object'Class;
         Buffer       : String (1 .. Buffer_Size);
         Last         : Natural := 0;
         Line_Started : Boolean := False;
         Errors       : Boolean := False;
      end record;

   overriding procedure Put
     (This : in out Console_Host;
      Ch   : Wide_Wide_Character);

   overriding procedure Put_Error
     (This : in out Console_Host;
      Ch   : Wide_Wide_Character);

   overriding procedure Get
     (This      : in out Console_Host;
      Ch        : out Wide_Wide_Character;
      Available : out Boolean);

   procedure Flush (This : in out Console_Host'Class);
   --  Write what is buffered for the writer.

   procedure Write
     (This : in out Console_Host'Class;
      Ch   : Wide_Wide_Character);
   --  Buffer Ch for the writer, and write the buffer at the end of a
   --  line, or when it is full.

   Host : aliased Console_Host;

   VM : Raven.Raven_VM;
   --  The machine, which Start makes.

   Forms : Form_Vectors.Vector;
   --  Every form typed, in order, as text, whether it worked or not. It
   --  is this command's own state: a newer scheme that takes over from
   --  this one would replay them in a new machine (#1555).

   Pending : Unbounded_String;
   --  What has been typed that doesn't yet end a form.

   Fold_Case : Boolean := False;
   --  Whether #!fold-case was typed, and #!no-fold-case not since. Each
   --  form is read by itself, so a directive is in force only in its own
   --  text: the loop keeps it, as a port does in R7RS (section 2.1), and
   --  puts it in front of each form it applies to.

   Context : aliased Rose.Server.Server_Context;
   Created : Boolean := False;

   procedure Note_Interrupt is null;
   --  The handler for Interrupt, which says only that scheme handles it,
   --  so that Ctrl-C stops a line and not scheme (#1579). The line stops
   --  where the call it waits in fails with Interrupted, or where the
   --  machine asks, with Interrupt_Taken.

   function Interrupt_Taken return Boolean
   is (Rose.System_Calls.Take_Interrupt);
   --  The machine's check (Raven.Set_Interrupt_Check): whether Ctrl-C has
   --  come since it last asked, for a form that makes no calls.

   type Scheme_Interpreter is
     limited new Interpreter_Server.Interpreter_Interface with
      record
         Ended      : Boolean := False;
         Start      : Natural := 0;
         Candidates : Form_Vectors.Vector;
      end record;
   --  The loop as an interpreter. After End_Of_Input, Execute returns
   --  Finished. Complete keeps the names that match, in order, and where
   --  the name being completed starts.

   overriding function Interpreter_Cap
     (Item : in out Scheme_Interpreter)
      return Rose.Capabilities.Capability
   is (Interpreter_Server.Cap_Of (Context, Item));

   overriding function Execute
     (Item   : in out Scheme_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result;

   overriding function Prompt
     (Item : in out Scheme_Interpreter)
      return String
   is (if Length (Pending) = 0 then "> " else ". ");

   overriding function Complete
     (Item   : in out Scheme_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural;

   overriding function Completion_Start
     (Item : in out Scheme_Interpreter)
      return Natural
   is (Item.Start);

   overriding function Candidate
     (Item  : in out Scheme_Interpreter;
      Index : Positive)
      return String
   is (Item.Candidates (Index));

   overriding function Candidate_Suffix
     (Item  : in out Scheme_Interpreter;
      Index : Positive)
      return String
   is (" ");

   overriding procedure Discard (Item : in out Scheme_Interpreter);

   overriding procedure End_Of_Input (Item : in out Scheme_Interpreter);

   The_Interpreter : aliased Scheme_Interpreter;

   procedure End_Line;
   --  Start a new line, if what was written last didn't end one.

   procedure Evaluate (Form : String);
   --  Evaluate Form, and write its value, or what went wrong.

   procedure Evaluate_Pending;
   --  Evaluate each form that Pending ends, and keep what follows the last
   --  of them.

   procedure Fail (Message : String) with No_Return;

   function Is_Delimiter (Ch : Character) return Boolean
   is (Ch in ' ' | ASCII.HT | '(' | ')' | '[' | ']' | '"' | ';'
            | ''' | '`' | ',' | '|' | '#');
   --  Whether Ch ends a name, for completion.

   procedure Report (Message : String);
   --  Write Message as an error.

   --------------
   -- Complete --
   --------------

   overriding function Complete
     (Item   : in out Scheme_Interpreter;
      Line   : String;
      Cursor : Natural)
      return Natural
   is
      Start : Natural := Natural'Min (Cursor, Line'Length);
      Found : Name_Sets.Set;
   begin
      while Start > 0
        and then not Is_Delimiter (Line (Line'First + Start - 1))
      loop
         Start := Start - 1;
      end loop;

      Item.Start := Start;
      Item.Candidates.Clear;

      declare
         Prefix : constant String :=
                    Line (Line'First + Start .. Line'First + Cursor - 1);

         procedure Add (Name : String);

         ---------
         -- Add --
         ---------

         procedure Add (Name : String) is
         begin
            if Name'Length >= Prefix'Length
              and then Name (Name'First .. Name'First + Prefix'Length - 1)
                         = Prefix
            then
               Found.Include (Name);
            end if;
         end Add;

      begin

         --  Every name the top level can write starts with nothing, and a
         --  list of hundreds helps no one.

         if Prefix'Length = 0 then
            return 0;
         end if;

         VM.Iterate_Names (Add'Access);
      end;

      for Name of Found loop
         Item.Candidates.Append (Name);
      end loop;
      return Natural (Item.Candidates.Length);
   end Complete;

   -------------------
   -- Create_Server --
   -------------------

   function Create_Server return Rose.Capabilities.Capability is
   begin
      Rose.Server.Set_Signal_Handler
        (Context, Rose.Signals.Interrupt_Signal, Note_Interrupt'Access);
      VM.Set_Interrupt_Check (Interrupt_Taken'Access);
      Interpreter_Server.Attach (Context, The_Interpreter'Access);
      Created := True;
      return The_Interpreter.Interpreter_Cap;
   end Create_Server;

   -------------
   -- Discard --
   -------------

   overriding procedure Discard (Item : in out Scheme_Interpreter) is
      pragma Unreferenced (Item);
   begin
      Pending := Null_Unbounded_String;
   end Discard;

   --------------
   -- End_Line --
   --------------

   procedure End_Line is
   begin
      if Host.Line_Started then
         Host.Put (LF);
      end if;
   end End_Line;

   ------------------
   -- End_Of_Input --
   ------------------

   overriding procedure End_Of_Input (Item : in out Scheme_Interpreter) is
   begin
      Item.Ended := True;
   end End_Of_Input;

   --------------
   -- Evaluate --
   --------------

   procedure Evaluate (Form : String) is
      use type Raven.Value_Kind;
   begin
      Forms.Append (Form);
      if Form = "#!fold-case" then
         Fold_Case := True;
         return;
      elsif Form = "#!no-fold-case" then
         Fold_Case := False;
         return;
      end if;

      VM.Evaluate (if Fold_Case then "#!fold-case " & Form else Form);
      if not Quiet_Mode and then VM.Kind (1) /= Raven.Nil_Kind then
         End_Line;
         for Ch of Decode (VM.Show_Slot (1)) loop
            Host.Put (Ch);
         end loop;
         Host.Put (LF);
      end if;
   exception
      when Raven.Step_Limit_Exceeded =>
         Report ("stopped after" & Limit'Image & " steps");
      when Raven.Interrupted | Rose.Interfaces.Objects.Interrupted =>
         raise;
      when E : others =>
         declare
            Name    : constant String := Ada.Exceptions.Exception_Name (E);
            Message : constant String :=
                        Ada.Exceptions.Exception_Message (E);
         begin
            if Name = "RAVEN.TARGET.UNDEFINED_SYMBOL" then
               Report ("undefined: " & Message);
            elsif Message = "" then
               Report (Name);
            else
               Report (Message);
            end if;
         end;
   end Evaluate;

   ----------------------
   -- Evaluate_Pending --
   ----------------------

   procedure Evaluate_Pending is
      Typed : constant String := To_String (Pending);
      From  : Positive := Typed'First;
      First : Positive;
      Last  : Natural;
      State : Scheme_Forms.Scan_State;
   begin
      loop
         Scheme_Forms.Next_Form (Typed, From, First, Last, State);
         case State is
            when Scheme_Forms.Incomplete =>
               Pending := To_Unbounded_String (Typed (From .. Typed'Last));
               return;
            when Scheme_Forms.Complete =>
               exit when Last < First;
               Evaluate (Typed (First .. Last));
               From := Last + 1;
         end case;
      end loop;
      Pending := Null_Unbounded_String;
   end Evaluate_Pending;

   -------------
   -- Execute --
   -------------

   overriding function Execute
     (Item   : in out Scheme_Interpreter;
      Line   : String;
      Output : in out Writers.Writer_Object'Class)
      return Interpreters.Execute_Result
   is
   begin
      if Item.Ended then
         return Interpreters.Finished;
      end if;

      Host.Writer := Output'Unchecked_Access;
      Host.Errors := False;
      Append (Pending, Line & ASCII.LF);
      Evaluate_Pending;

      --  At the terminal, the prompt starts a line of its own. A program
      --  on standard input writes its lines as it writes them.

      if not Quiet_Mode then
         End_Line;
      end if;
      Flush (Host);
      Host.Writer := null;

      if Length (Pending) > 0 then
         return Interpreters.More;
      elsif Host.Errors then
         return Interpreters.Failed;
      else
         return Interpreters.Done;
      end if;

   exception
      when Raven.Interrupted | Rose.Interfaces.Objects.Interrupted =>

         --  Ctrl-C (#1579): the form that ran stopped, at a call or when
         --  the machine asked. The rest of the line, and what is written
         --  but not yet sent, are dropped, and what was defined stays.
         --  An Interrupt that is still pending is taken, so that the
         --  next line's calls aren't refused.

         if Rose.System_Calls.Take_Interrupt then
            null;
         end if;
         Pending := Null_Unbounded_String;
         Host.Last := 0;
         Host.Line_Started := False;
         Host.Writer := null;
         return Interpreters.Interrupted;
   end Execute;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   -----------
   -- Flush --
   -----------

   procedure Flush (This : in out Console_Host'Class) is
      use Ada.Streams;
      Bytes : Stream_Element_Array (1 .. Stream_Element_Offset (This.Last));
   begin
      if This.Last = 0 or else This.Writer = null then
         return;
      end if;

      for Index in 1 .. This.Last loop
         Bytes (Stream_Element_Offset (Index)) :=
           Character'Pos (This.Buffer (Index));
      end loop;
      This.Last := 0;
      This.Writer.Write (Bytes);
   end Flush;

   ---------
   -- Get --
   ---------

   overriding procedure Get
     (This      : in out Console_Host;
      Ch        : out Wide_Wide_Character;
      Available : out Boolean)
   is
      pragma Unreferenced (This);
   begin
      Text.Get_Immediate (Ch, Available);
   exception
      when Text.End_Error =>
         Ch := ' ';
         Available := False;
   end Get;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This : in out Console_Host;
      Ch   : Wide_Wide_Character)
   is
   begin
      This.Line_Started := Ch /= LF;
      if This.Writer /= null then
         Write (This, Ch);
      elsif Ch = LF then
         Text.New_Line;
      else
         Text.Put (Ch);
      end if;
   end Put;

   ---------------
   -- Put_Error --
   ---------------

   overriding procedure Put_Error
     (This : in out Console_Host;
      Ch   : Wide_Wide_Character)
   is
   begin
      This.Errors := True;
      if This.Writer /= null and then not Quiet_Mode then
         This.Line_Started := Ch /= LF;
         Write (This, Ch);
      else

         --  What the forms wrote before the error comes first.

         Flush (This);
         if Ch = LF then
            Text.New_Line (Text.Standard_Error);
         else
            Text.Put (Text.Standard_Error, Ch);
         end if;
      end if;
   end Put_Error;

   ------------
   -- Report --
   ------------

   procedure Report (Message : String) is
   begin
      End_Line;
      for Ch of Decode ("error: " & Message) loop
         Host.Put_Error (Ch);
      end loop;
      Host.Put_Error (LF);
      Host.Line_Started := False;
   end Report;

   ----------------
   -- Run_Script --
   ----------------

   procedure Run_Script is
      use all type Rose.Script_Runners.Run_Outcome;
      Input  : Rose.Interfaces.Streams.Reader.Client.Reader_Client;
      Output : aliased Rose.Interfaces.Streams.Writer.Client.Writer_Client;
      Result : Rose.Script_Runners.Run_Result;
   begin

      --  The run-time system holds the standard streams as the caps of
      --  their endpoints, and not of their interfaces.

      Input.Open_Cap_Set (Rose.Standard_Streams.Standard_Input);
      Output.Open_Cap_Set (Rose.Standard_Streams.Standard_Output);
      Result :=
        Rose.Script_Runners.Run
          (Input, Output, The_Interpreter,
           (Keep_Going => True, Show_Prompts => False));
      Host.Writer := Output'Unchecked_Access;
      End_Line;
      Flush (Host);
      Host.Writer := null;
      VM.Close_VM;

      case Result.Outcome is
         when Completed | Line_Failed | Line_Interrupted =>
            null;
         when Line_Too_Long =>
            Fail ("line" & Result.Line'Image & " is longer than"
                  & Rose.Script_Runners.Max_Line_Length'Image
                  & " bytes");
         when Unfinished_Form =>
            Fail ("the input ended inside a form");
      end case;
   end Run_Script;

   -----------
   -- Start --
   -----------

   procedure Start
     (Heap       : Positive;
      Step_Limit : Natural;
      Quiet      : Boolean)
   is
   begin
      Quiet_Mode := Quiet;
      Limit := Step_Limit;
      VM := Raven.New_VM (IO => Host'Access, Heap_Size => Heap);
      VM.Evaluate (Standard_Libraries);
      if VM.Forms_Abandoned > 0 then
         Fail ("Raven's Scheme libraries didn't load from "
               & "//library/language-raven");
      end if;

      VM.Set_Step_Limit (Step_Limit);
   end Start;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      if Created then
         Rose.Server.Start_Server (Context);
      end if;
   end Start_Server;

   -----------
   -- Write --
   -----------

   procedure Write
     (This : in out Console_Host'Class;
      Ch   : Wide_Wide_Character)
   is
      Bytes : constant String := Encode ([Ch]);
   begin
      if This.Last + Bytes'Length > Buffer_Size then
         Flush (This);
      end if;
      This.Buffer (This.Last + 1 .. This.Last + Bytes'Length) := Bytes;
      This.Last := This.Last + Bytes'Length;
      if Ch = LF then
         Flush (This);
      end if;
   end Write;

end Scheme_Server;
