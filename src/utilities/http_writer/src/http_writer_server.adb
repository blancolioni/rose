with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;

with Rose.Invocation;
with Rose.Server;
with Rose.System_Calls;

with Rose.Interfaces.Common.Releasable_Removable;
with Rose.Interfaces.Common.Releasable_Removable.Server;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Server;
with Rose.Interfaces.Streams.Transactional_Rewritable;
with Rose.Interfaces.Streams.Transactional_Rewritable.Server;

with Http.Messages;
with Http_Transfer;

package body Http_Writer_Server is

   use Ada.Streams;
   use Ada.Strings.Unbounded;

   package Removable_Server renames
     Rose.Interfaces.Common.Releasable_Removable.Server;
   package Removables renames Rose.Interfaces.Common.Releasable_Removable;
   package Target_Server renames
     Rose.Interfaces.Streams.Transactional_Rewritable.Server;
   package Targets renames
     Rose.Interfaces.Streams.Transactional_Rewritable;
   package Writer_Server renames
     Rose.Interfaces.Streams.Releasable_Writer.Server;
   package Writers renames
     Rose.Interfaces.Streams.Releasable_Writer;

   Exit_Bit : constant := 8;
   --  Releasing the target or the removal raises it, so that the process
   --  ends at its next receive, once the reply to Release has gone.

   Context : aliased Rose.Server.Server_Context;

   Path_Text : Unbounded_String;

   type Phase_Kind is (Idle, Writing, Failed);
   --  Idle: nothing is being written, either before the first Rewrite or
   --  since a commit or a rollback. Writing: a PUT's head has gone, and
   --  writes send its body. Failed: the PUT failed, and every write and
   --  commit fails until the next Rewrite.

   Phase : Phase_Kind := Idle;

   Writer_Attached : Boolean := False;
   --  Whether the writer is attached: Rewrite attaches it, and releasing
   --  it detaches it.

   Exit_Signal : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;

   procedure Exit_Process (Status : Integer);
   pragma Import (C, Exit_Process, "exit");
   pragma No_Return (Exit_Process);
   --  End the process, which destroys its bank (ADR 0015).

   procedure Fail (Message : String)
     with No_Return;
   --  The PUT has failed: close the connection, and raise with Message.

   procedure On_Exit_Signal;
   --  The target or the removal was released: end.

   procedure Signal_Exit;
   --  Close any connection, and raise the exit signal, so that the
   --  process ends once the reply to Release has gone.

   --  The target, which the command commits.

   type Target_Object is
     limited new Target_Server.Transactional_Rewritable_Interface
   with null record;

   overriding function Rewritable_Cap
     (Item : in out Target_Object)
      return Rose.Capabilities.Capability
   is (Target_Server.Cap_Of (Context, Item, Targets.Rewritable_Interface));

   overriding function Transactional_Cap
     (Item : in out Target_Object)
      return Rose.Capabilities.Capability
   is (Target_Server.Cap_Of
         (Context, Item, Targets.Transactional_Interface));

   overriding function Resource_Cap
     (Item : in out Target_Object)
      return Rose.Capabilities.Capability
   is (Target_Server.Cap_Of (Context, Item, Targets.Resource_Interface));

   overriding function Transactional_Rewritable_Cap
     (Item : in out Target_Object)
      return Rose.Capabilities.Capability
   is (Target_Server.Cap_Of (Context, Item));

   overriding function Rewrite
     (Item : in out Target_Object)
      return Writers.Releasable_Writer_Object'Class;
   --  Start a PUT: connect, and send its head. A PUT that wasn't
   --  committed is dropped first.

   overriding procedure Commit (Item : in out Target_Object);
   --  Send the final chunk, and read the response. Fails unless its
   --  status is 2xx.

   overriding procedure Rollback (Item : in out Target_Object);
   --  Drop the PUT, by closing the connection before its final chunk.

   overriding procedure Release (Item : in out Target_Object);
   --  Drop any PUT, and end once the reply has gone.

   The_Target : aliased Target_Object;

   --  The writer that Rewrite returns, which sends the body.

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with null record;

   overriding function Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Context, Item, Writers.Writer_Interface));

   overriding function Resource_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Context, Item, Writers.Resource_Interface));

   overriding function Releasable_Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Context, Item));

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array);
   --  Send Buffer as one chunk of the body.

   overriding procedure Release (Item : in out Writer_Object);
   --  The writer is done with. The PUT goes on until it is committed or
   --  dropped. The generated handler then detaches the writer.

   The_Writer : aliased Writer_Object;

   --  The removal, for a DELETE (ADR 0057, section 8), which the command
   --  is given the Removable interface of: petal releases it.

   type Removal_Object is
     limited new Removable_Server.Releasable_Removable_Interface
   with null record;

   overriding function Removable_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of
         (Context, Item, Removables.Removable_Interface));

   overriding function Resource_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of
         (Context, Item, Removables.Resource_Interface));

   overriding function Releasable_Removable_Cap
     (Item : in out Removal_Object)
      return Rose.Capabilities.Capability
   is (Removable_Server.Cap_Of (Context, Item));

   overriding procedure Remove (Item : in out Removal_Object);
   --  Connect, send a DELETE, and read the response's head. Fails unless
   --  its status is 2xx. The reasons are short (#2184), and name no
   --  program, since remove puts its own words before them.

   overriding procedure Release (Item : in out Removal_Object);
   --  End once the reply has gone. A DELETE that hasn't been sent never
   --  is.

   The_Removal : aliased Removal_Object;

   ------------
   -- Commit --
   ------------

   overriding procedure Commit (Item : in out Target_Object) is
      pragma Unreferenced (Item);
      Response : Http.Messages.Head;
      Ends     : Stream_Element_Offset;
      Count    : Stream_Element_Offset;
   begin
      case Phase is
         when Idle =>
            return;
         when Failed =>
            raise Constraint_Error with "http_writer: the transfer failed";
         when Writing =>
            null;
      end case;

      begin
         Http_Transfer.Send (Http.Messages.Last_Chunk);
         Http_Transfer.Read_Head (Response, Ends, Count);
      exception
         when E : Http_Transfer.Transfer_Error =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when others =>
            Fail ("the connection failed");
      end;

      if Response.Status not in 200 .. 299 then
         Fail ("the server answered" & Natural'Image (Response.Status));
      end if;

      Http_Transfer.Disconnect;
      Phase := Idle;
   end Commit;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Service       : Rose.Capabilities.Capability;
      Host          : String;
      Path          : String;
      Anchors       : Rose.Capabilities.Capability;
      Delete        : Boolean;
      Target        : out Rose.Capabilities.Capability;
      Removable     : out Rose.Capabilities.Capability)
   is
   begin
      Target := Rose.Capabilities.Null_Capability;
      Removable := Rose.Capabilities.Null_Capability;

      if not Http.Messages.Valid_Host (Host) then
         raise Constraint_Error with "http_writer: not a host: " & Host;
      elsif not Http.Messages.Valid_Target (Path) then
         raise Constraint_Error with "http_writer: not a path: " & Path;
      end if;

      Path_Text := To_Unbounded_String (Path);
      Http_Transfer.Initialize (Service, Host, Anchors);

      Rose.Server.Set_Signal_Handler
        (Context, Exit_Bit, On_Exit_Signal'Access);
      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Exit_Signal := Rose.System_Calls.Create_Signal_Cap (Exit_Bit);

      if Delete then
         Removable_Server.Attach (Context, The_Removal'Access);
         Removable := The_Removal.Releasable_Removable_Cap;
      else
         Target_Server.Attach (Context, The_Target'Access);
         Target := The_Target.Transactional_Rewritable_Cap;
      end if;
   end Create_Server;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Phase := Failed;
      Http_Transfer.Disconnect;
      raise Constraint_Error with "http_writer: " & Message;
   end Fail;

   --------------------
   -- On_Exit_Signal --
   --------------------

   procedure On_Exit_Signal is
   begin
      Exit_Process (0);
   end On_Exit_Signal;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Target_Object) is
      pragma Unreferenced (Item);
   begin
      Phase := Idle;
      Signal_Exit;
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Writer_Object) is
      pragma Unreferenced (Item);
   begin
      Writer_Attached := False;
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Removal_Object) is
      pragma Unreferenced (Item);
   begin
      Signal_Exit;
   end Release;

   ------------
   -- Remove --
   ------------

   overriding procedure Remove (Item : in out Removal_Object) is
      pragma Unreferenced (Item);
      Response : Http.Messages.Head;
      Ends     : Stream_Element_Offset;
      Count    : Stream_Element_Offset;
   begin
      begin
         Http_Transfer.Connect;
         Http_Transfer.Send
           (Http.Messages.Delete_Request
              (Http_Transfer.Host_Field, To_String (Path_Text)));
         Http_Transfer.Read_Head (Response, Ends, Count);
      exception
         when E : Http_Transfer.Transfer_Error =>
            Http_Transfer.Disconnect;
            raise Constraint_Error with Ada.Exceptions.Exception_Message (E);
         when others =>
            Http_Transfer.Disconnect;
            raise Constraint_Error with "the connection failed";
      end;

      Http_Transfer.Disconnect;

      if Response.Status not in 200 .. 299 then
         raise Constraint_Error with
           "the server answered" & Natural'Image (Response.Status);
      end if;
   end Remove;

   -------------
   -- Rewrite --
   -------------

   overriding function Rewrite
     (Item : in out Target_Object)
      return Writers.Releasable_Writer_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      Http_Transfer.Disconnect;
      Phase := Idle;

      begin
         Http_Transfer.Connect;
         Http_Transfer.Send
           (Http.Messages.Put_Request
              (Http_Transfer.Host_Field, To_String (Path_Text)));
      exception
         when E : Http_Transfer.Transfer_Error =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when others =>
            Fail ("the connection failed");
      end;

      Phase := Writing;

      if not Writer_Attached then
         Writer_Server.Attach (Context, The_Writer'Access);
         Writer_Attached := True;
      end if;

      return Writers.Client.From_Cap (The_Writer.Releasable_Writer_Cap);
   end Rewrite;

   --------------
   -- Rollback --
   --------------

   overriding procedure Rollback (Item : in out Target_Object) is
      pragma Unreferenced (Item);
   begin
      Http_Transfer.Disconnect;
      Phase := Idle;
   end Rollback;

   -----------------
   -- Signal_Exit --
   -----------------

   procedure Signal_Exit is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Http_Transfer.Disconnect;
      Rose.System_Calls.Initialize_Send (Params, Exit_Signal);
      Rose.System_Calls.Invoke_Capability (Params);
   end Signal_Exit;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      if Phase /= Writing then
         raise Constraint_Error with "http_writer: nothing is being written";
      elsif Buffer'Length = 0 then
         return;
      end if;

      begin
         Http_Transfer.Send (Http.Messages.Chunk_Head (Buffer'Length));
         Http_Transfer.Send (Buffer);
         Http_Transfer.Send (Http.Messages.Chunk_End);
      exception
         when E : Http_Transfer.Transfer_Error =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when others =>
            Fail ("the connection failed");
      end;
   end Write;

end Http_Writer_Server;
