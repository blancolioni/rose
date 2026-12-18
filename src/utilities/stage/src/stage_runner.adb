with System.Storage_Elements;

with Rose.Capabilities.Standard;
with Rose.Invocation;
with Rose.Launch_Manifests;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Streams.Releasable_Writer.Client;

package body Stage_Runner is

   use System.Storage_Elements;

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   Max_Releases : constant := 3;

   Max_Caps : constant := Rose.Launch_Manifests.Max_Caps;
   --  As many caps as a command's launch call can bring.

   Max_Words : constant := Rose.Invocation.Max_Parameter_Words;

   Buffer_Size : constant := 4096;
   --  As big as petal's argument buffer.

   Buffer : Storage_Array (1 .. Buffer_Size)
     with Alignment => 4096;
   --  The copy of the launch call's buffer, which stage lends to the
   --  command, writable, as petal lent it, and which then holds the
   --  command's failure message, if it sent one.

   Buffer_Length : Storage_Count := 0;

   Caps      : Rose.Capabilities.Capability_Array (1 .. Max_Caps) :=
     (others => Rose.Capabilities.Null_Capability);
   Cap_Count : Natural := 0;
   --  The caps of the call that Receive_Call last received.

   Words      : array (0 .. Max_Words - 1) of Rose.Words.Word :=
     (others => 0);
   Word_Count : Natural := 0;

   Not_From_Petal : constant String :=
     "stage runs a command in a pipeline or in the background;"
     & " petal starts it";

   No_Report_Cap : constant String :=
     "stage was asked to report a background job, but given no cap"
     & " to report to";

   procedure Receive_Call
     (Params : aliased in out Rose.Invocation.Invocation_Record);
   --  Receive a call on stage's command endpoint, in all its parts, with
   --  its caps in Caps (1 .. Cap_Count). The parts before the last have
   --  only caps, and are answered with nothing (#234).

   procedure Reply
     (Params  : Rose.Invocation.Invocation_Record;
      Status  : Rose.Words.Word;
      Message : Storage_Array);
   --  Answer the call in Params with Status, and, if Message isn't empty,
   --  write as much of it as fits into the buffer that the call lent
   --  writable, and send its length.

   procedure Reply_Result
     (Params  : Rose.Invocation.Invocation_Record;
      Status  : Rose.Words.Word;
      Message : Storage_Array;
      Closed  : Boolean);
   --  Answer petal's Wait in Params with three words: the command's
   --  Status, the length of Message, written as Reply writes it, or 0,
   --  and 1 if the command's output was Closed, else 0.

   procedure Release
     (Cap      : Rose.Capabilities.Capability;
      Released : out Boolean);
   --  Release the stream end Cap, if it isn't null. Released is False if
   --  Cap was a stream end that was already gone.

   procedure Report_End
     (Report : Rose.Capabilities.Capability;
      Status : Rose.Words.Word;
      Length : Storage_Count;
      Failed : Boolean;
      Closed : Boolean);
   --  Tell petal, through Report, that the command of a background job
   --  has ended with Status, and the message in Buffer (1 .. Length), or
   --  that the call to it failed (#142); and, for a stage of a pipeline,
   --  whether its output was Closed (#1723).

   ------------------
   -- Receive_Call --
   ------------------

   procedure Receive_Call
     (Params : aliased in out Rose.Invocation.Invocation_Record)
   is
   begin
      Cap_Count := 0;
      loop
         Rose.System_Calls.Initialize_Receive
           (Params, Rose.Capabilities.Standard.Command_Endpoint_Cap);
         Rose.System_Calls.Expect_Buffer (Params);
         Rose.System_Calls.Receive_Words (Params, Max_Words);
         Rose.System_Calls.Receive_Caps
           (Params, Rose.Invocation.Max_Capabilities);
         Rose.System_Calls.Invoke_Capability (Params);

         for I in 0 .. Rose.Invocation.Sent_Cap_Count (Params) - 1 loop
            if Cap_Count < Max_Caps then
               Cap_Count := Cap_Count + 1;
               Caps (Cap_Count) :=
                 Params.Caps (Rose.Invocation.Capability_Index (I));
            end if;
         end loop;

         exit when not Params.Control.Flags (Rose.Invocation.Continued);

         declare
            Part_Reply : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Reply
              (Part_Reply, Params.Reply_Cap);
            Rose.System_Calls.Invoke_Capability (Part_Reply);
         end;
      end loop;
   end Receive_Call;

   -------------
   -- Release --
   -------------

   procedure Release
     (Cap      : Rose.Capabilities.Capability;
      Released : out Boolean)
   is
      Writer : Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
   begin
      Released := True;
      if Cap /= Rose.Capabilities.Null_Capability then
         Writer.Open (Cap);
         Writer.Close;
      end if;
   exception

      --  A writer that is already gone has nothing to end: a pipe's
      --  writer goes when its reader is released (ADR 0055, section 1).

      when others =>
         Released := False;
   end Release;

   -----------
   -- Reply --
   -----------

   procedure Reply
     (Params  : Rose.Invocation.Invocation_Record;
      Status  : Rose.Words.Word;
      Message : Storage_Array)
   is
      Answer : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Reply (Answer, Params.Reply_Cap);
      Rose.System_Calls.Send_Word (Answer, Status);
      if Message'Length > 0
        and then Params.Control.Flags (Rose.Invocation.Send_Buffer)
        and then Params.Control.Flags (Rose.Invocation.Writable_Buffer)
      then
         declare
            Length : constant Storage_Count :=
              Storage_Count'Min (Message'Length, Params.Buffer_Length);
            Lent   : Storage_Array (1 .. Length)
              with Import, Address => Params.Buffer_Address;
         begin
            Lent := Message (Message'First .. Message'First + Length - 1);
            Rose.System_Calls.Send_Word (Answer, Rose.Words.Word (Length));
         end;
      end if;
      Rose.System_Calls.Invoke_Capability (Answer);
   end Reply;

   ------------------
   -- Reply_Result --
   ------------------

   procedure Reply_Result
     (Params  : Rose.Invocation.Invocation_Record;
      Status  : Rose.Words.Word;
      Message : Storage_Array;
      Closed  : Boolean)
   is
      Answer : aliased Rose.Invocation.Invocation_Record;
      Length : Storage_Count := 0;
   begin
      Rose.System_Calls.Initialize_Reply (Answer, Params.Reply_Cap);
      Rose.System_Calls.Send_Word (Answer, Status);
      if Message'Length > 0
        and then Params.Control.Flags (Rose.Invocation.Send_Buffer)
        and then Params.Control.Flags (Rose.Invocation.Writable_Buffer)
      then
         Length := Storage_Count'Min (Message'Length, Params.Buffer_Length);
         declare
            Lent : Storage_Array (1 .. Length)
              with Import, Address => Params.Buffer_Address;
         begin
            Lent := Message (Message'First .. Message'First + Length - 1);
         end;
      end if;
      Rose.System_Calls.Send_Word (Answer, Rose.Words.Word (Length));
      Rose.System_Calls.Send_Word
        (Answer, Rose.Words.Word'(if Closed then 1 else 0));
      Rose.System_Calls.Invoke_Capability (Answer);
   end Reply_Result;

   ----------------
   -- Report_End --
   ----------------

   procedure Report_End
     (Report : Rose.Capabilities.Capability;
      Status : Rose.Words.Word;
      Length : Storage_Count;
      Failed : Boolean;
      Closed : Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Report);
      Rose.System_Calls.Send_Word (Params, Status);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Length));
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word'(if Failed then 1 else 0));
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word'(if Closed then 1 else 0));
      if Length > 0 then
         Rose.System_Calls.Send_Buffer
           (Params, Length, Buffer'Address, False);
      end if;

      --  Stage waits in petal's queue until petal collects the job, and
      --  then ends. If petal has gone, so has the job: there is no one to
      --  tell.

      Rose.System_Calls.Invoke_Capability (Params);
   end Report_End;

   ---------
   -- Run --
   ---------

   procedure Run is
      Prepare  : aliased Rose.Invocation.Invocation_Record;
      Start    : aliased Rose.Invocation.Invocation_Record;
      Call     : aliased Rose.Invocation.Invocation_Record;
      Wait     : aliased Rose.Invocation.Invocation_Record;
      Endpoint : Rose.Capabilities.Capability;
      Report   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      --  For a background job, the cap to report the end to (#142).
      First    : Positive := 2;
      --  The first of the caps to release, in Caps.
      Releases : Rose.Capabilities.Capability_Array (1 .. Max_Releases) :=
        (others => Rose.Capabilities.Null_Capability);
      Status   : Rose.Words.Word := 0;
      Length   : Storage_Count := 0;
      Closed   : Boolean := False;
      --  The last cap to release, the pipe's writer, was already gone:
      --  the stage after this one ended first.
   begin
      --  1. The command, and what to release when it ends.

      Receive_Call (Prepare);
      if Cap_Count = 0
        or else Caps (1) = Rose.Capabilities.Null_Capability
      then
         declare
            Text : constant Storage_Array (1 .. Not_From_Petal'Length)
              with Import, Address => Not_From_Petal'Address;
         begin
            Reply (Prepare, 1, Text);
         end;
         return;
      end if;

      Endpoint := Caps (1);

      if Rose.Invocation.Sent_Word_Count (Prepare) >= 1
        and then Prepare.Data (Rose.Invocation.Parameter_Word_Index (0)) /= 0
      then
         if Cap_Count < 2
           or else Caps (2) = Rose.Capabilities.Null_Capability
         then
            declare
               Text : constant Storage_Array (1 .. No_Report_Cap'Length)
                 with Import, Address => No_Report_Cap'Address;
            begin
               Reply (Prepare, 1, Text);
            end;
            return;
         end if;
         Report := Caps (2);
         First := 3;
      end if;

      for I in 1 .. Natural'Min (Cap_Count - First + 1, Max_Releases) loop
         Releases (I) := Caps (First + I - 1);
      end loop;
      Reply (Prepare, 0, Buffer (1 .. 0));

      --  2. The command's launch call, which stage makes in petal's
      --  place.

      Receive_Call (Start);

      Word_Count := Rose.Invocation.Sent_Word_Count (Start);
      for I in 0 .. Word_Count - 1 loop
         Words (I) := Start.Data (Rose.Invocation.Parameter_Word_Index (I));
      end loop;

      if Start.Control.Flags (Rose.Invocation.Send_Buffer) then
         Buffer_Length :=
           Storage_Count'Min (Start.Buffer_Length, Buffer_Size);
         declare
            Received : constant Storage_Array (1 .. Buffer_Length)
              with Import, Address => Start.Buffer_Address;
         begin
            Buffer (1 .. Buffer_Length) := Received;
         end;
      end if;

      Reply (Start, 0, Buffer (1 .. 0));

      Rose.System_Calls.Initialize_Send (Call, Endpoint);
      for I in 0 .. Word_Count - 1 loop
         Rose.System_Calls.Send_Word (Call, Words (I));
      end loop;
      Rose.System_Calls.Send_Caps (Call, Caps (1 .. Cap_Count));
      if Buffer_Length > 0 then
         Rose.System_Calls.Send_Buffer
           (Call, Buffer_Length, Buffer'Address, True);
      end if;
      Rose.System_Calls.Receive_Words (Call, 2);
      Rose.System_Calls.Invoke_Capability (Call);

      if not Call.Control.Flags (Rose.Invocation.Error)
        and then Call.Control.Flags (Rose.Invocation.Send_Words)
      then
         Status := Call.Data (0);
         if Status /= 0
           and then Rose.Invocation.Sent_Word_Count (Call) >= 2
         then
            Length :=
              Storage_Count'Min
                (Storage_Count (Call.Data (1)), Buffer_Length);
         end if;
      end if;

      --  The command has ended, and so has its output.

      for Cap of Releases loop
         if Cap /= Rose.Capabilities.Null_Capability then
            declare
               Released : Boolean;
            begin
               Release (Cap, Released);
               Closed := not Released;
            end;
         end if;
      end loop;

      --  A background job: stage tells petal (#142).

      if Report /= Rose.Capabilities.Null_Capability then
         Report_End
           (Report => Report,
            Status => Status,
            Length => Length,
            Failed => Call.Control.Flags (Rose.Invocation.Error),
            Closed => Closed);
         return;
      end if;

      --  3. Petal waits for the command.

      Receive_Call (Wait);

      if Call.Control.Flags (Rose.Invocation.Error) then
         declare
            Answer : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Reply (Answer, Wait.Reply_Cap);
            Rose.System_Calls.Send_Error (Answer, Call.Control.Error);
            Rose.System_Calls.Invoke_Capability (Answer);
         end;
      else
         Reply_Result (Wait, Status, Buffer (1 .. Length), Closed);
      end if;
   end Run;

end Stage_Runner;
