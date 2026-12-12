--  The scheme command (#1037): a read-eval-print loop in Raven, the
--  Scheme machine of blancolioni/raven, which src/library/raven builds
--  for the userland run-time system (#1510).
--
--  The machine lives in this process's heap, which Rose's checkpoints
--  keep, so what is defined in a scheme left running survives a restart.

with Ada.Containers.Indefinite_Vectors;
with Ada.Exceptions;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Strings.Unbounded;
with Ada.Wide_Wide_Text_IO;

with Raven;

with Rose.Command_Line;

with Scheme_Forms;

procedure Rose.Core.Scheme
  (Raven_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Heap          : Natural := 1048576;
   Step_Limit    : Natural := 10000000;
   Quiet         : Boolean := False)
is
   pragma Unreferenced (Raven_Library);
   --  The run-time system reaches the role itself, as
   --  //library/language-raven, where Rose's Raven.Paths finds the
   --  Scheme libraries (#1524, ADR 0062). The command declares it so
   --  that petal gives it.

   use Ada.Strings.Unbounded;

   package Text renames Ada.Wide_Wide_Text_IO;

   package Form_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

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

   --  The machine's host: what a form writes goes to standard output,
   --  what goes wrong to standard error, and read-char reads standard
   --  input. It is also how the loop knows whether a form's output
   --  ended in the middle of a line, which the next prompt mustn't
   --  follow on.

   type Console_Host is new Raven.IO_Interface with
      record
         Line_Started : Boolean := False;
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

   Host : aliased Console_Host;

   procedure Fail (Message : String) with No_Return;

   procedure End_Line;
   --  Start a new line, if what was written last didn't end one.

   --------------
   -- End_Line --
   --------------

   procedure End_Line is
   begin
      if Host.Line_Started then
         Text.New_Line;
         Host.Line_Started := False;
      end if;
   end End_Line;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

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
      if Ch = Wide_Wide_Character'Val (10) then
         Text.New_Line;
         This.Line_Started := False;
      else
         Text.Put (Ch);
         This.Line_Started := True;
      end if;
   end Put;

   ---------------
   -- Put_Error --
   ---------------

   overriding procedure Put_Error
     (This : in out Console_Host;
      Ch   : Wide_Wide_Character)
   is
      pragma Unreferenced (This);
   begin
      if Ch = Wide_Wide_Character'Val (10) then
         Text.New_Line (Text.Standard_Error);
      else
         Text.Put (Text.Standard_Error, Ch);
      end if;
   end Put_Error;

begin
   if Heap = 0 then
      Fail ("the heap needs at least one cell");
   end if;

   declare
      VM : Raven.Raven_VM :=
             Raven.New_VM (IO => Host'Unchecked_Access, Heap_Size => Heap);
      --  The machine is closed before this procedure returns, and with
      --  it Host.

      Forms : Form_Vectors.Vector;
      --  Every form typed, in order, as text, whether it worked or not.
      --  It is this command's own state: a newer scheme that takes over
      --  from this one would replay them in a new machine (#1555).

      Pending : Unbounded_String;
      --  What has been typed that doesn't yet end a form.

      Fold_Case : Boolean := False;
      --  Whether #!fold-case was typed, and #!no-fold-case not since.
      --  Each form is read by itself, so a directive is in force only
      --  in its own text: the loop keeps it, as a port does in R7RS
      --  (section 2.1), and puts it in front of each form it applies to.

      procedure Evaluate (Form : String);
      --  Evaluate Form, and write its value, or what went wrong.

      procedure Evaluate_Pending;
      --  Evaluate each form that Pending ends, and keep what follows the
      --  last of them.

      procedure Report (Message : String);
      --  Write Message as an error, on standard error.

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
         if not Quiet and then VM.Kind (1) /= Raven.Nil_Kind then
            End_Line;
            Text.Put_Line (Decode (VM.Show_Slot (1)));
         end if;
      exception
         when Raven.Step_Limit_Exceeded =>
            Report ("stopped after" & Step_Limit'Image & " steps");
         when E : others =>
            declare
               Name    : constant String :=
                           Ada.Exceptions.Exception_Name (E);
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

      ------------
      -- Report --
      ------------

      procedure Report (Message : String) is
      begin
         End_Line;
         Text.Put_Line (Text.Standard_Error, Decode ("error: " & Message));
      end Report;

   begin
      VM.Evaluate (Standard_Libraries);
      if VM.Forms_Abandoned > 0 then
         Fail ("Raven's Scheme libraries didn't load from "
               & "//library/language-raven");
      end if;

      VM.Set_Step_Limit (Step_Limit);

      if not Quiet then
         Text.Put_Line
           (Decode (Raven.Version_String & ", heap of" & Heap'Image
                    & " cells"));
      end if;

      loop
         if not Quiet then
            End_Line;
            Text.Put (if Length (Pending) = 0 then "> " else ". ");
            Text.Flush;
         end if;

         begin
            Append (Pending, Encode (Text.Get_Line) & ASCII.LF);
         exception
            when Text.End_Error =>
               exit;
         end;

         Evaluate_Pending;
      end loop;

      End_Line;
      VM.Close_VM;
   end;
end Rose.Core.Scheme;
