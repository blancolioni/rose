with System.Storage_Elements;

with Rose.Console_IO;
with Rose.Invocation;
with Rose.Launch_Calls;
with Rose.Limits;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Replaceable;
with Rose.Interfaces.Processes.Replacement.Client;
with Rose.Interfaces.Processes.Replacer.Client;

with Restore.Checkpoints;
with Restore.Timer;

package body Restore.Replacing is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   Name_Length  : constant := 16;
   Max_Programs : constant := 64;

   type Program_Record is
      record
         Name   : String (1 .. Name_Length) := (others => ' ');
         Last   : Natural := 0;
         Launch : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      end record;

   Programs      : array (1 .. Max_Programs) of Program_Record;
   Program_Count : Natural := 0;

   Metadata_Text : String (1 .. Rose.Limits.Max_Command_Metadata)
     with Alignment => Rose.Limits.Page_Size;
   --  A command's metadata, which says where Previous goes. Exec writes
   --  it here: it is the buffer of the Metadata call (Read_Metadata).

   procedure Read_Metadata
     (Launch : Rose.Capabilities.Capability;
      Last   : out Natural);
   --  Read into Metadata_Text the metadata of the command that Launch
   --  launches, as much as exec serves. Restore's invocation buffer,
   --  which the generated client reads it through, is a page, and idle
   --  writes the "previous cap" line near the end of the metadata, past
   --  4096 bytes for trellis (#1904).

   Completed : constant Rose.Words.Word := 0;
   --  The first word of the reply to a launch call whose command
   --  completed

   type Outcome is
     (Replaced, No_Metadata, No_Replacer, No_Room, No_Replacement,
      Not_Ready, Launch_Failed, Not_Taken_Over);
   --  Replaced, or the step at which a replacement stopped

   Ready_Wait_Milliseconds : constant := 2;
   Ready_Waits             : constant := 1_000;
   --  How long to wait between asking whether the old version is between
   --  calls, and how many times: about two seconds in all

   Room_Wait_Milliseconds : constant :=
                              Rose.Limits.Replacement_Room_Wait_Milliseconds;
   Room_Waits             : constant := Rose.Limits.Replacement_Room_Waits;
   --  How long to wait between asking mem again to start a replacement
   --  that it refused until a checkpoint has made room for the handover
   --  (#2122), and how many times

   Waited_For_Room : Boolean := False;
   --  This update has said that it waits for a checkpoint

   Last_Error : Integer := 0;
   --  The position of the invocation error at which the last replacement
   --  stopped, if a call failed

   function Has_Previous (Text : String) return Boolean;
   --  True if the command whose metadata is Text has a Previous argument:
   --  a "previous cap N" line

   function Launch_Of (Name : String) return Rose.Capabilities.Capability;
   --  The new Launch interface of the program Name, or null if it wasn't
   --  installed again

   function Replace
     (Control    : Rose.Capabilities.Capability;
      New_Launch : Rose.Capabilities.Capability)
      return Outcome;
   --  Replace the server whose Replaceable is Control with a process of
   --  the program whose Launch interface is New_Launch, as ADR 0032
   --  section 1 describes

   -----------------
   -- Add_Program --
   -----------------

   procedure Add_Program
     (Name   : String;
      Launch : Rose.Capabilities.Capability)
   is
   begin
      if Program_Count < Max_Programs
        and then Name'Length <= Name_Length
        and then Launch /= Rose.Capabilities.Null_Capability
      then
         Program_Count := Program_Count + 1;
         Programs (Program_Count).Name (1 .. Name'Length) := Name;
         Programs (Program_Count).Last := Name'Length;
         Programs (Program_Count).Launch := Launch;
      end if;
   end Add_Program;

   ------------------
   -- Has_Previous --
   ------------------

   function Has_Previous (Text : String) return Boolean is
      Key : constant String := "previous cap ";
   begin
      for Start in Text'First .. Text'Last - Key'Length + 1 loop
         if Text (Start .. Start + Key'Length - 1) = Key
           and then (Start = Text'First
                     or else Text (Start - 1) = Character'Val (10))
         then
            return True;
         end if;
      end loop;
      return False;
   end Has_Previous;

   ---------------
   -- Launch_Of --
   ---------------

   function Launch_Of (Name : String) return Rose.Capabilities.Capability is
   begin
      for Item of Programs (1 .. Program_Count) loop
         if Item.Name (1 .. Item.Last) = Name then
            return Item.Launch;
         end if;
      end loop;
      return Rose.Capabilities.Null_Capability;
   end Launch_Of;

   -------------------
   -- Read_Metadata --
   -------------------

   procedure Read_Metadata
     (Launch : Rose.Capabilities.Capability;
      Last   : out Natural)
   is

      procedure Ask (Length : Positive);
      --  Ask for the metadata, lending the first Length bytes of
      --  Metadata_Text, and set Last to as many as exec wrote.

      ---------
      -- Ask --
      ---------

      procedure Ask (Length : Positive) is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin

         --  Touch the pages lent, as Rose.System_Calls.Receive_Buffer
         --  does its own, so that the kernel finds them mapped.

         Metadata_Text (1 .. Length) := (others => ' ');

         Rose.System_Calls.Initialize_Send (Params, Launch);
         Rose.System_Calls.Receive_Words (Params, 1);
         Params.Control.Flags (Rose.Invocation.Send_Buffer) := True;
         Params.Control.Flags (Rose.Invocation.Writable_Buffer) := True;
         Params.Buffer_Address := Metadata_Text'Address;
         Params.Buffer_Length :=
           System.Storage_Elements.Storage_Count (Length);
         Rose.System_Calls.Invoke_Capability (Params);

         if Params.Control.Flags (Rose.Invocation.Error) then
            Last := 0;
         else
            Last := Natural'Min
              (Natural (Rose.System_Calls.Get_Word_32 (Params, 0)), Length);
         end if;
      end Ask;

   begin
      Last := 0;
      if Launch = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  One page first, and all of Metadata_Text only if exec fills it:
      --  each page lent takes one of exec's shared page slots, and only a
      --  command with a long description, such as trellis, needs more.

      Ask (Rose.Limits.Page_Size);
      if Last = Rose.Limits.Page_Size then
         Ask (Metadata_Text'Length);
      end if;
   end Read_Metadata;

   -------------
   -- Replace --
   -------------

   function Replace
     (Control    : Rose.Capabilities.Capability;
      New_Launch : Rose.Capabilities.Capability)
      return Outcome
   is
      package Replacements renames Rose.Interfaces.Processes.Replacement
        .Client;
      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Replacer : Rose.Interfaces.Processes.Replacer.Client.Replacer_Client;
      Last     : Natural;
      Endpoint : Rose.Capabilities.Capability;
      Params   : aliased Rose.Invocation.Invocation_Record;

      function Completes return Boolean
      is (not Params.Control.Flags (Rose.Invocation.Error)
          and then Params.Control.Flags (Rose.Invocation.Send_Words)
          and then Params.Data (0) = Completed);
      --  The launch call in Params completed

      function Wait_Until_Ready
        (Replacement : Replacements.Replacement_Client)
         return Boolean;
      --  Ask Replacement until the old version is between calls, up to
      --  a limit. Between the questions, wait on the timer: the old
      --  version runs at a lower priority than this server and mem, so
      --  asking again at once leaves it no time to get back to its
      --  receive, and the replacement failed (as in #1544).

      ----------------------
      -- Wait_Until_Ready --
      ----------------------

      function Wait_Until_Ready
        (Replacement : Replacements.Replacement_Client)
         return Boolean
      is
      begin
         if Restore.Timer.Has_Timer then
            for Attempt in 1 .. Ready_Waits loop
               if Replacements.Ready (Replacement) then
                  return True;
               end if;
               Restore.Timer.Wait (Ready_Wait_Milliseconds);
            end loop;
         else
            for Attempt in 1 .. 2_000 loop
               if Replacements.Ready (Replacement) then
                  return True;
               end if;
            end loop;
         end if;
         return Replacements.Ready (Replacement);
      end Wait_Until_Ready;

   begin
      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, New_Launch);
      Read_Metadata
        (Rose.Interfaces.Processes.Launch.Client.Get_Metadata_Cap (Launcher),
         Last);
      if not Has_Previous (Metadata_Text (1 .. Last)) then
         return No_Metadata;
      end if;

      Rose.Interfaces.Processes.Replacer.Client.Open (Replacer, Replacer_Cap);
      if Rose.Interfaces.Processes.Replacer.Client
        .Get_Replace_Process_Cap (Replacer)
        = Rose.Capabilities.Null_Capability
      then
         return No_Replacer;
      end if;

      declare
         use type Rose.Invocation.Invocation_Error;

         function Start_Replacement return Replacements.Replacement_Client;
         --  Ask mem to start the replacement. Mem refuses with
         --  Request_Would_Block until a checkpoint has made room for the
         --  handover, which the kernel won't checkpoint (#2122): wait on
         --  the timer, which lets the checkpoint run, and ask again, up
         --  to Room_Waits times.

         -----------------------
         -- Start_Replacement --
         -----------------------

         function Start_Replacement return Replacements.Replacement_Client
         is
            package Replacer_Client renames
              Rose.Interfaces.Processes.Replacer.Client;
         begin
            for Attempt in 1 .. Room_Waits loop
               declare
                  Result : constant Replacements.Replacement_Client :=
                    Replacer_Client.Replace_Process (Replacer, Control);
               begin
                  if not Replacer_Client.Has_Error
                    or else Replacer_Client.Get_Last_Error
                      /= Rose.Invocation.Request_Would_Block
                    or else not Restore.Timer.Has_Timer
                  then
                     return Result;
                  end if;
               end;

               if not Waited_For_Room then
                  Rose.Console_IO.Put_Line
                    ("restore: waiting for a checkpoint to make room for"
                     & " the handovers");
                  Waited_For_Room := True;
               end if;
               Restore.Timer.Wait (Room_Wait_Milliseconds);
            end loop;
            return Replacer_Client.Replace_Process (Replacer, Control);
         end Start_Replacement;

         Replacement : constant Replacements.Replacement_Client :=
           Start_Replacement;
         Committed   : Boolean;
      begin
         if Rose.Interfaces.Processes.Replacer.Client.Has_Error then
            Last_Error :=
              Rose.Invocation.Invocation_Error'Pos
                (Rose.Interfaces.Processes.Replacer.Client.Get_Last_Error);
            if Rose.Interfaces.Processes.Replacer.Client.Get_Last_Error
              = Rose.Invocation.Request_Would_Block
            then
               return No_Room;
            end if;
            return No_Replacement;
         elsif Replacements.Get_Interface_Cap (Replacement)
           = Rose.Capabilities.Null_Capability
         then
            return No_Replacement;
         end if;

         --  The old version has to be between calls (section 4).

         if not Wait_Until_Ready (Replacement) then
            Replacements.Release (Replacement);
            return Not_Ready;
         end if;

         --  The new version is launched against the bank that mem gives,
         --  a sibling of the old version's (section 6).

         declare
            Sibling : constant Rose.Interfaces.Storage.Bank.Client
              .Bank_Client :=
              Replacements.Bank (Replacement);
         begin
            Endpoint :=
              Rose.Interfaces.Processes.Launch.Client.Launch_Command
                (Launcher,
                 Rose.Interfaces.Storage.Bank.Client
                   .Get_Interface_Cap (Sibling));
         end;

         if Endpoint = Rose.Capabilities.Null_Capability then
            Replacements.Release (Replacement);
            return Launch_Failed;
         end if;

         Replacements.Allow (Replacement, Endpoint);

         --  The launch call: Previous alone, the old version's
         --  Replaceable, by name (ADR 0052). The new version takes every
         --  cap it isn't sent from the old one (#901).

         Rose.System_Calls.Initialize_Send (Params, Endpoint);
         Rose.Launch_Calls.Start;
         Rose.Launch_Calls.Send_Cap (Params, "Previous", Control);
         Rose.Launch_Calls.Send_Names (Params);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Receive_Caps (Params, 4);
         Rose.System_Calls.Invoke_Capability (Params);

         --  The old version has just answered the new version's calls,
         --  and has to be between calls again (#926).

         if Completes and then not Wait_Until_Ready (Replacement) then
            Replacements.Release (Replacement);
            return Not_Ready;
         end if;

         Committed := Completes and then Replacements.Commit (Replacement);
         Replacements.Release (Replacement);
         return (if Committed then Replaced else Not_Taken_Over);
      end;
   end Replace;

   ---------------------
   -- Replace_Servers --
   ---------------------

   procedure Replace_Servers is
      Replaced_Count : Natural := 0;
      Failed_Count   : Natural := 0;
      Name           : String (1 .. Name_Length);
      Last           : Natural;
   begin
      if Replacer_Cap = Rose.Capabilities.Null_Capability then
         Rose.Console_IO.Put_Line
           ("restore: no Replacer, so the servers are unchanged");
         return;
      end if;

      Rose.Console_IO.Put_Line ("restore: replacing the servers");

      for Index in 1 .. Restore.Checkpoints.Restored_Process_Count loop
         declare
            Control : constant Rose.Capabilities.Capability :=
              Restore.Checkpoints.Find_Endpoint
                (Index, Rose.Interfaces.Processes.Replaceable
                  .Replaceable_Interface);
            New_Launch : Rose.Capabilities.Capability;
         begin
            if Control /= Rose.Capabilities.Null_Capability then
               Restore.Checkpoints.Get_Restored_Name (Index, Name, Last);
               New_Launch := Launch_Of (Name (1 .. Last));

               if New_Launch = Rose.Capabilities.Null_Capability then
                  Rose.Console_IO.Put ("restore: ");
                  Rose.Console_IO.Put (Name (1 .. Last));
                  Rose.Console_IO.Put_Line
                    (" was not installed again, so it is unchanged");
               else
                  declare
                     Result : constant Outcome :=
                       Replace (Control, New_Launch);
                  begin
                     if Result = Replaced then
                        Replaced_Count := Replaced_Count + 1;
                        Rose.Console_IO.Put ("restore: replaced ");
                        Rose.Console_IO.Put_Line (Name (1 .. Last));
                     else
                        Failed_Count := Failed_Count + 1;
                        Rose.Console_IO.Put ("restore: ");
                        Rose.Console_IO.Put (Name (1 .. Last));
                        Rose.Console_IO.Put (" is unchanged: ");
                        case Result is
                           when No_Metadata =>
                              Rose.Console_IO.Put_Line
                                ("its command has no Previous");
                           when No_Replacer =>
                              Rose.Console_IO.Put_Line
                                ("there is no Replacer interface");
                           when No_Room =>
                              Rose.Console_IO.Put_Line
                                ("mem had no room for the handover");
                           when No_Replacement =>
                              Rose.Console_IO.Put
                                ("mem refused to replace it, error ");
                              Rose.Console_IO.Put (Last_Error);
                              Rose.Console_IO.New_Line;
                           when Not_Ready =>
                              Rose.Console_IO.Put_Line
                                ("it never got between calls");
                           when Launch_Failed =>
                              Rose.Console_IO.Put_Line
                                ("its new version did not launch");
                           when Not_Taken_Over =>
                              Rose.Console_IO.Put_Line
                                ("its new version did not take over");
                           when Replaced =>
                              null;
                        end case;
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;

      Rose.Console_IO.Put ("restore: servers replaced: ");
      Rose.Console_IO.Put (Integer (Replaced_Count));
      Rose.Console_IO.Put ("; unchanged: ");
      Rose.Console_IO.Put (Integer (Failed_Count));
      Rose.Console_IO.New_Line;
   end Replace_Servers;

end Restore.Replacing;
