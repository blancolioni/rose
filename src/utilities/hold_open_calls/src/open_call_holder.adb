with Ada.Text_IO;

with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls.Server;

with Rose.Interfaces.Open_Hold.Client;

package body Open_Call_Holder is

   use type Rose.Invocation.Invocation_Error;
   use type Rose.Objects.Call_Number;

   Answer_Value : constant := 7;
   --  What Kept is told to answer after the restore.

   Kept_Client : Rose.Interfaces.Open_Hold.Client.Open_Hold_Client;
   Kept_Number : Rose.Objects.Call_Number := 0;
   Lost_Number : Rose.Objects.Call_Number := 0;
   Receive_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The servers' calls, and the cap that receives on every endpoint,
   --  which gets the replies.

   procedure Open_Call
     (Cap    : Rose.Capabilities.Capability;
      Number : out Rose.Objects.Call_Number;
      Ok     : out Boolean);
   --  Make an open call to Cap, a Wait cap.

   procedure Receive
     (Is_Reply : out Boolean;
      Number   : out Rose.Objects.Call_Number;
      Error    : out Rose.Invocation.Invocation_Error;
      Value    : out Natural);
   --  Receive on every endpoint. A reply to an open call has its number,
   --  and either an error or the word that the server answered.

   procedure Put (Text : String);
   --  Write Text on standard output, after the program's name.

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
   begin
      Rose.Interfaces.Open_Hold.Client.Open (Kept_Client, Kept);
      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap
          (Rose.System_Calls.Create_Endpoint_Capability);

      Open_Call
        (Rose.Interfaces.Open_Hold.Client.Get_Wait_Cap (Kept_Client),
         Kept_Number, Kept_Ok);
      Open_Call
        (Rose.Interfaces.Open_Hold.Client.Get_Wait_Cap (Lost_Client),
         Lost_Number, Lost_Ok);

      if Kept_Ok and then Lost_Ok then
         Put ("holding two open calls");
      else
         Put ("FAIL: an open call failed");
      end if;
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
               begin
                  Kept_Client.Answer (Answer_Value);
               exception
                  when others =>
                     Put ("FAIL: restored: the restored server refused"
                          & " Answer");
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
         end if;
      end loop;
   end Start_Server;

end Open_Call_Holder;
