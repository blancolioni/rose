package body Rose.System_Calls.Reasons is

   -----------------
   -- Send_Reason --
   -----------------

   procedure Send_Reason
     (Params : in out Rose.Invocation.Invocation_Record;
      Reason : String)
   is
      use Rose.Invocation;
      use type Rose.Words.Word;
      Length : constant Natural :=
                 Natural'Min (Reason'Length, Max_Reason_Length);
   begin
      if Length = 0 then
         return;
      end if;

      Params.Data := (others => 0);
      for I in 0 .. Length - 1 loop
         declare
            Index : constant Parameter_Word_Index :=
                      Parameter_Word_Index (I / Word_Bytes);
         begin
            Params.Data (Index) :=
              Params.Data (Index)
              + Rose.Words.Word (Character'Pos (Reason (Reason'First + I)))
              * 2 ** (8 * (I mod Word_Bytes));
         end;
      end loop;

      Params.Control.Flags (Send_Words) := True;
      Params.Control.Last_Sent_Word :=
        Parameter_Word_Index ((Length - 1) / Word_Bytes);
   end Send_Reason;

   ------------------
   -- Error_Reason --
   ------------------

   function Error_Reason
     (Params : Rose.Invocation.Invocation_Record)
      return String
   is
      use Rose.Invocation;
      use type Rose.Words.Word;
      Result : String (1 .. Max_Reason_Length);
      Last   : Natural := 0;
   begin
      if not Params.Control.Flags (Rose.Invocation.Error)
        or else Params.Control.Error /= Exception_Raised
      then
         return "";
      end if;

      for I in 0 .. Sent_Word_Count (Params) * Word_Bytes - 1 loop
         declare
            Byte : constant Rose.Words.Word :=
                     Params.Data (Parameter_Word_Index (I / Word_Bytes))
                     / 2 ** (8 * (I mod Word_Bytes)) mod 256;
         begin
            exit when Byte = 0;
            Last := Last + 1;
            Result (Last) := Character'Val (Byte);
         end;
      end loop;

      return Result (1 .. Last);
   end Error_Reason;

   ---------------------
   -- Failure_Message --
   ---------------------

   function Failure_Message
     (Operation : String;
      Params    : Rose.Invocation.Invocation_Record)
      return String
   is
      Reason : constant String := Error_Reason (Params);
   begin
      return (if Reason = "" then Operation else Operation & ": " & Reason);
   end Failure_Message;

end Rose.System_Calls.Reasons;
