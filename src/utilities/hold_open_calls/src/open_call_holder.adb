with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Open_Hold.Client;

package body Open_Call_Holder is

   use type Rose.Invocation.Invocation_Error;
   use type Rose.Objects.Call_Number;

   Answer_Value : constant := 7;
   --  What Kept is told to answer after the restore.

   Kept_Client : Rose.Interfaces.Open_Hold.Client.Open_Hold_Client;
   Kept_Cap    : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The persistent server's Open_Hold interface, which is bound by
   --  endpoint id before and after the restore (ADR 0075, #2021).
   Kept_Number : Rose.Objects.Call_Number := 0;
   Lost_Number : Rose.Objects.Call_Number := 0;
   Sum_Number  : Rose.Objects.Call_Number := 0;

   Sum_Data     : aliased System.Storage_Elements.Storage_Array (1 .. 6000);
   Sum_Expected : Natural := 0;
   --  The buffer of the open call to Kept's Wait_Sum, which is more than
   --  a page, so it crosses one, and the sum of its bytes (#2120). The
   --  call sends it where it is, not through the invoke buffer, which is
   --  smaller, and which later calls would overwrite while the call is
   --  open.
   Receive_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The servers' calls, and the cap that receives on every endpoint,
   --  which gets the replies.

   procedure Open_Call
     (Cap    : Rose.Capabilities.Capability;
      Number : out Rose.Objects.Call_Number;
      Ok     : out Boolean);
   --  Make an open call to Cap, a Wait cap.

   procedure Open_Sum_Call
     (Cap    : Rose.Capabilities.Capability;
      Number : out Rose.Objects.Call_Number;
      Ok     : out Boolean);
   --  Make an open call to Cap, a Wait_Sum cap, with Sum_Data.

   procedure Receive
     (Is_Reply : out Boolean;
      Number   : out Rose.Objects.Call_Number;
      Error    : out Rose.Invocation.Invocation_Error;
      Value    : out Natural);
   --  Receive on every endpoint. A reply to an open call has its number,
   --  and either an error or the word that the server answered.

   procedure Put (Text : String);
   --  Write Text on standard output, after the program's name.

   function Bind_Answer return Rose.Capabilities.Capability;
   --  Bind Kept_Cap's Wait and Answer, and an id that Open_Hold doesn't
   --  have, and say whether the first two were bound and the third was
   --  null. The result is the Answer cap, or null if it wasn't bound.

   -----------------
   -- Bind_Answer --
   -----------------

   function Bind_Answer return Rose.Capabilities.Capability is
      use type Rose.Capabilities.Capability;
      Not_A_Member : constant Rose.Objects.Endpoint_Id :=
                       16#2021_B14D_0000_00FF#;
      Caps         : Rose.Capabilities.Capability_Array (1 .. 3);
      Error        : Rose.Invocation.Invocation_Error;
   begin
      Rose.System_Calls.Bind
        (Kept_Cap,
         Rose.System_Calls.Endpoint_Id_Array'
           (Rose.Interfaces.Open_Hold.Wait_Endpoint,
            Rose.Interfaces.Open_Hold.Answer_Endpoint,
            Not_A_Member),
         Caps, Error);

      if Error /= Rose.Invocation.OK then
         Put ("FAIL: binding Open_Hold ended with error"
              & Natural'Image (Rose.Invocation.Invocation_Error'Pos (Error)));
         return Rose.Capabilities.Null_Capability;
      elsif Caps (1) = Rose.Capabilities.Null_Capability
        or else Caps (2) = Rose.Capabilities.Null_Capability
        or else Caps (3) /= Rose.Capabilities.Null_Capability
      then
         Put ("FAIL: binding Open_Hold gave the wrong caps");
         return Rose.Capabilities.Null_Capability;
      end if;

      Rose.System_Calls.Delete_Cap (Caps (1));
      return Caps (2);
   end Bind_Answer;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Kept : Rose.Capabilities.Capability;
      Lost : Rose.Capabilities.Capability)
   is
      Lost_Client : Rose.Interfaces.Open_Hold.Client.Open_Hold_Client :=
        Rose.Interfaces.Open_Hold.Client.From_Cap (Lost);
      Kept_Ok     : Boolean;
      Lost_Ok     : Boolean;
      Sum_Ok      : Boolean;
   begin
      for I in Sum_Data'Range loop
         Sum_Data (I) :=
           System.Storage_Elements.Storage_Element (Natural (I) mod 251);
         Sum_Expected := Sum_Expected + Natural (Sum_Data (I));
      end loop;

      Rose.Interfaces.Open_Hold.Client.Open (Kept_Client, Kept);
      Kept_Cap := Kept;
      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap
          (Rose.System_Calls.Create_Endpoint_Capability);

      Open_Call
        (Rose.Interfaces.Open_Hold.Client.Get_Wait_Cap (Kept_Client),
         Kept_Number, Kept_Ok);
      Open_Call
        (Rose.Interfaces.Open_Hold.Client.Get_Wait_Cap (Lost_Client),
         Lost_Number, Lost_Ok);
      Open_Sum_Call
        (Rose.Interfaces.Open_Hold.Client.Get_Wait_Sum_Cap (Kept_Client),
         Sum_Number, Sum_Ok);

      if Kept_Ok and then Lost_Ok and then Sum_Ok then
         Put ("holding three open calls");
      else
         Put ("FAIL: an open call failed");
      end if;

      declare
         use type Rose.Capabilities.Capability;
         Answer : constant Rose.Capabilities.Capability := Bind_Answer;
      begin
         if Answer /= Rose.Capabilities.Null_Capability then
            Put ("bound Open_Hold by endpoint id");
            Rose.System_Calls.Delete_Cap (Answer);
         end if;
      end;
   end Create_Server;

   ---------------
   -- Open_Call --
   ---------------

   procedure Open_Call
     (Cap    : Rose.Capabilities.Capability;
      Number : out Rose.Objects.Call_Number;
      Ok     : out Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Open_Call (Params, Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Number := Rose.System_Calls.Call_Number (Params);
      Ok := not Params.Control.Flags (Rose.Invocation.Error);
   end Open_Call;

   -------------------
   -- Open_Sum_Call --
   -------------------

   procedure Open_Sum_Call
     (Cap    : Rose.Capabilities.Capability;
      Number : out Rose.Objects.Call_Number;
      Ok     : out Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Open_Call (Params, Cap);
      Rose.System_Calls.Send_Buffer
        (Params, Sum_Data'Length, Sum_Data'Address, False);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Number := Rose.System_Calls.Call_Number (Params);
      Ok := not Params.Control.Flags (Rose.Invocation.Error);
   end Open_Sum_Call;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Ada.Text_IO.Put_Line ("hold_open_calls: " & Text);
   end Put;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Is_Reply : out Boolean;
      Number   : out Rose.Objects.Call_Number;
      Error    : out Rose.Invocation.Invocation_Error;
      Value    : out Natural)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Is_Reply := Params.Control.Flags (Rose.Invocation.Reply);
      Number := Rose.System_Calls.Call_Number (Params);
      Error :=
        (if Params.Control.Flags (Rose.Invocation.Error)
         then Params.Control.Error
         else Rose.Invocation.OK);
      Value :=
        (if Is_Reply and then Error = Rose.Invocation.OK
         then Natural (Rose.System_Calls.Get_Word (Params, 0))
         else 0);
   end Receive;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
      Lost_Ended : Boolean := False;
      Is_Reply  : Boolean;
      Number    : Rose.Objects.Call_Number;
      Error     : Rose.Invocation.Invocation_Error;
      Value     : Natural;
   begin

      --  Nothing comes before a restore. The first thing after it is the
      --  reply that ends the call to Lost, which the kernel holds; then
      --  Kept is told to answer, and its reply comes next.

      loop
         Receive (Is_Reply, Number, Error, Value);

         if not Is_Reply then
            null;

         elsif Number = Lost_Number then
            if Error = Rose.Invocation.Restarted then
               Lost_Ended := True;

               --  Kept is answered through an Answer cap bound after the
               --  restore, from the member sets that the checkpoint saved
               --  (ADR 0075).

               declare
                  use type Rose.Capabilities.Capability;
                  Answer : constant Rose.Capabilities.Capability :=
                             Bind_Answer;
                  Params : aliased Rose.Invocation.Invocation_Record;
               begin
                  if Answer = Rose.Capabilities.Null_Capability then
                     Put ("FAIL: restored: Open_Hold wasn't bound");
                  else
                     Rose.System_Calls.Initialize_Send (Params, Answer);
                     Rose.System_Calls.Send_Word
                       (Params, Rose.Words.Word (Answer_Value));
                     Rose.System_Calls.Invoke_Capability (Params);
                     if Params.Control.Flags (Rose.Invocation.Error) then
                        Put ("FAIL: restored: the restored server refused"
                             & " Answer through the bound cap");
                     else
                        Put ("restored: bound Open_Hold by endpoint id,"
                             & " and called its Answer");
                     end if;
                     Rose.System_Calls.Delete_Cap (Answer);
                  end if;
               end;
            else
               Put ("FAIL: restored: the call to the transient server"
                    & " ended with error"
                    & Natural'Image
                      (Rose.Invocation.Invocation_Error'Pos (Error)));
            end if;

         elsif Number = Kept_Number then
            if not Lost_Ended then
               Put ("FAIL: restored: the call to the restored server was"
                    & " answered before the other ended");
            elsif Error /= Rose.Invocation.OK then
               Put ("FAIL: restored: the call to the restored server"
                    & " ended with error"
                    & Natural'Image
                      (Rose.Invocation.Invocation_Error'Pos (Error)));
            elsif Value /= Answer_Value then
               Put ("FAIL: restored: the restored server answered"
                    & Natural'Image (Value));
            else
               Put ("restored: the open call to the restored server was"
                    & " answered, and the one to the transient server"
                    & " ended with Restarted");
            end if;

         elsif Number = Sum_Number then
            if not Lost_Ended then
               Put ("FAIL: restored: the open call with a buffer was"
                    & " answered before the restore");
            elsif Error /= Rose.Invocation.OK then
               Put ("FAIL: restored: the open call with a buffer ended"
                    & " with error"
                    & Natural'Image
                      (Rose.Invocation.Invocation_Error'Pos (Error)));
            elsif Value /= Answer_Value + Sum_Expected then
               Put ("FAIL: restored: the open call with a buffer was"
                    & " answered with" & Natural'Image (Value)
                    & ", not" & Natural'Image (Answer_Value + Sum_Expected));
            else
               Put ("restored: the open call with a buffer was answered"
                    & " with its sum");
            end if;
         end if;
      end loop;
   end Start_Server;

end Open_Call_Holder;
