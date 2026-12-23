with System;

with Rose.Capabilities.Standard;
with Rose.Interfaces.Processes.Process;
with Rose.System_Calls.Server;

package body Rose.Server is

   Max_Declared : constant := 64;
   Declared     : array (1 .. Max_Declared) of Rose.Objects.Endpoint_Id;
   Declared_Count : Natural := 0;
   --  The interfaces that Declare_Members has declared, so that each is
   --  declared once: the server package of each interface declares its
   --  ancestors too, and a process that serves several interfaces with a
   --  common ancestor would declare it again for each (rose#2022). An
   --  interface's set is the same whichever package declares it. Once
   --  the list is full, interfaces are declared every time, which does
   --  no harm.

   Failure : Rose.Invocation.Invocation_Error := Rose.Invocation.OK;
   --  Set by Fail while a handler runs. A boot server handles one request
   --  at a time, so one value is enough.

   use type System.Address;

   type Request_Cap is
      record
         Owner      : System.Address;
         Endpoint   : Rose.Objects.Endpoint_Id;
         Identifier : Rose.Objects.Capability_Identifier;
         Capability : Rose.Capabilities.Capability;
      end record;

   Request_Caps  : array (1 .. Max_Request_Caps) of Request_Cap;
   pragma Suppress_Initialization (Request_Caps);
   Request_Count : Natural := 0;
   --  The instance caps that the handlers running now have set, each
   --  marked with its Server_Instance's address, kept until their
   --  replies have gone (#1532). A handler's are above those of the
   --  handler that it runs inside. An entry is always set before it is
   --  read, so Normalize_Scalars needn't fill the table at start-up.

   function Find
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Natural;
   --  The index in Request_Caps of the cap of Instance for Endpoint and
   --  Identifier, or 0.

   procedure Release_Request_Caps (Mark : Natural);
   --  Delete the caps set since Request_Count was Mark, whose reply has
   --  gone, or whose request is blocked and will be handled again.

   procedure Call_Handler
     (Context : in out Server_Context;
      Handler : Invocation_Handler;
      Params  : in out Rose.Invocation.Invocation_Record);
   --  Call Handler with Params. If it calls Fail, and doesn't block the
   --  request, its reply becomes an error reply.

   ---------------------------
   -- Block_Current_Request --
   ---------------------------

   procedure Block_Current_Request
     (Context : in out Server_Context)
   is
   begin
      Context.Block_Reply := True;
   end Block_Current_Request;

   ------------------
   -- Call_Handler --
   ------------------

   procedure Call_Handler
     (Context : in out Server_Context;
      Handler : Invocation_Handler;
      Params  : in out Rose.Invocation.Invocation_Record)
   is
      use type Rose.Invocation.Invocation_Error;

      --  A handler can unblock another request, which runs that
      --  request's handler inside this one, so keep this one's failure.

      Outer : constant Rose.Invocation.Invocation_Error := Failure;
   begin
      Failure := Rose.Invocation.OK;
      Handler (Params);

      if Failure /= Rose.Invocation.OK
        and then not Context.Block_Reply
      then
         declare
            Reply_Cap : constant Rose.Capabilities.Capability := Params.Cap;
         begin
            Rose.System_Calls.Initialize_Reply (Params, Reply_Cap);
            Rose.System_Calls.Send_Error (Params, Failure);
         end;
      end if;

      Failure := Outer;
   end Call_Handler;

   -------------------------------
   -- Create_Anonymous_Endpoint --
   -------------------------------

   procedure Create_Anonymous_Endpoint
     (Endpoint_Id  : Rose.Objects.Endpoint_Id)
   is
   begin
      Rose.System_Calls.Server.Create_Anonymous_Endpoint
        (Rose.System_Calls.Create_Endpoint_Capability, Endpoint_Id);
   end Create_Anonymous_Endpoint;

   ---------------------
   -- Create_Endpoint --
   ---------------------

   function Create_Endpoint
     (Endpoint_Id  : Rose.Objects.Endpoint_Id;
      Identifier   : Rose.Objects.Capability_Identifier := 0)
      return Rose.Capabilities.Capability
   is
   begin
      return Rose.System_Calls.Server.Create_Endpoint
        (Rose.System_Calls.Create_Endpoint_Capability,
         Endpoint_Id, Identifier);
   end Create_Endpoint;

   ---------------------
   -- Declare_Members --
   ---------------------

   procedure Declare_Members
     (Interface_Id : Rose.Objects.Endpoint_Id;
      Members      : Rose.System_Calls.Endpoint_Id_Array)
   is
      use type Rose.Invocation.Invocation_Error;
      use type Rose.Objects.Endpoint_Id;
      First : Positive := Members'First;
      Last  : Natural;
      Error : Rose.Invocation.Invocation_Error;
   begin
      for Index in 1 .. Declared_Count loop
         if Declared (Index) = Interface_Id then
            return;
         end if;
      end loop;

      loop
         Last :=
           Natural'Min
             (Members'Last,
              First + Rose.System_Calls.Max_Declared_Members - 1);
         Rose.System_Calls.Declare_Members
           (Interface_Id, Members (First .. Last), Error);
         exit when Error /= Rose.Invocation.OK
           or else Last >= Members'Last;
         First := Last + 1;
      end loop;

      --  Only an interface that was declared whole is noted, so that one
      --  that failed is tried again the next time.

      if Error = Rose.Invocation.OK and then Declared_Count < Max_Declared
      then
         Declared_Count := Declared_Count + 1;
         Declared (Declared_Count) := Interface_Id;
      end if;
   end Declare_Members;

   ----------
   -- Fail --
   ----------

   procedure Fail
     (Error : Rose.Invocation.Invocation_Error :=
        Rose.Invocation.Request_Error)
   is
   begin
      Failure := Error;
   end Fail;

   ----------
   -- Find --
   ----------

   function Find
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Natural
   is
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Capability_Identifier;
   begin
      for I in reverse 1 .. Request_Count loop

         --  At -O3, GCC unrolls a loop over a table this small in full,
         --  which made every boot server's code about 5 KB bigger.

         pragma Loop_Optimize (No_Unroll);
         if Request_Caps (I).Owner = Instance'Address
           and then Request_Caps (I).Endpoint = Endpoint
           and then Request_Caps (I).Identifier = Identifier
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find;

   ----------------------
   -- Get_Instance_Cap --
   ----------------------

   function Get_Instance_Cap
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      Index : constant Natural := Find (Instance, Endpoint, Identifier);
   begin
      if Index = 0 then
         return Rose.Capabilities.Null_Capability;
      else
         return Request_Caps (Index).Capability;
      end if;
   end Get_Instance_Cap;

   ------------------
   -- Has_Instance --
   ------------------

   function Has_Instance
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean
   is
   begin
      return Find (Instance, Endpoint, Identifier) /= 0;
   end Has_Instance;


   -----------------------
   -- Publish_Interface --
   -----------------------

   procedure Publish_Interface
     (Interface_Cap : Rose.Capabilities.Capability)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      declare
         Publish_Cap : constant Rose.Capabilities.Capability :=
                         Rose.System_Calls.Get_Interface_Cap
                           (Rose.Capabilities.Standard.Process_Interface_Cap,
                            Rose.Interfaces.Processes.Process
                              .Publish_Interface_Index);
      begin
         Rose.System_Calls.Initialize_Send (Params, Publish_Cap);
         Rose.System_Calls.Send_Cap (Params, Interface_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end;
   end Publish_Interface;

   ---------------------
   -- Receive_Message --
   ---------------------

   procedure Receive_Message
     (Context : in out Server_Context)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
      Mark   : constant Natural := Request_Count;
   begin
      if Context.Receive_Cap = Rose.Capabilities.Null_Capability then
         Context.Receive_Cap :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Rose.System_Calls.Create_Endpoint_Capability);
      end if;

      Rose.System_Calls.Initialize_Receive (Params, Context.Receive_Cap);
      Rose.System_Calls.Receive_Words
        (Params, Natural (Rose.Invocation.Parameter_Word_Index'Last) + 1);
      Rose.System_Calls.Receive_Caps
        (Params, Natural (Rose.Invocation.Capability_Index'Last) + 1);

      Rose.System_Calls.Expect_Buffer (Params);
      if Rose.System_Calls.Have_Buffer then
         Rose.System_Calls.Receive_Buffer (Params);
      end if;

      Rose.System_Calls.Invoke_Capability (Params);

      declare
         Handled : Boolean := False;
         Served  : Boolean := False;
      begin
         for I in 1 .. Context.Endpoint_Count loop
            declare
               use type Rose.Objects.Endpoint_Id;
               Rec : Endpoint_Record renames Context.Endpoints (I);
               Saved_Params : constant Rose.Invocation.Invocation_Record :=
                                Params;
            begin
               if Rec.Endpoint = Params.Endpoint then
                  Served := True;
               end if;

               --  A handler with Owns serves only its own objects: two
               --  interfaces that share an endpoint are told apart by
               --  the identifier (#1220).

               if Rec.Endpoint = Params.Endpoint
                 and then (Rec.Owns = null
                           or else Rec.Owns (Params.Identifier))
               then
                  if Rec.Handler /= null then
                     Context.Block_Reply := False;
                     Call_Handler (Context, Rec.Handler, Params);
                     if Context.Block_Reply then
                        Rec.Blocked := True;
                        Rec.Params := Saved_Params;
                     end if;
                  end if;
                  Handled := True;
                  exit;
               end if;
            end;
         end loop;

         if Handled then
            if not Context.Block_Reply
              and then Params.Control.Flags (Rose.Invocation.Reply)
              and then Params.Cap /= Rose.Capabilities.Null_Capability
            then
               Rose.System_Calls.Invoke_Capability (Params);
            end if;
         else

            --  No handler took it, so the reply is the error, and it has
            --  to be sent here: a caller waits for it (#1220).

            Rose.System_Calls.Initialize_Reply (Params, Params.Reply_Cap);
            Rose.System_Calls.Send_Error
              (Params,
               (if Served
                then Rose.Invocation.Invalid_Object
                else Rose.Invocation.Invalid_Endpoint));
            if Params.Cap /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Invoke_Capability (Params);
            end if;
         end if;
      end;

      Release_Request_Caps (Mark);

   end Receive_Message;

   ----------------------
   -- Register_Handler --
   ----------------------

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler)
   is
   begin
      Register_Handler (Context, Endpoint, Handler, null);
   end Register_Handler;

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler;
      Owns     : Owner_Function)
   is
      use type Rose.Capabilities.Capability;
   begin
      --  Register the endpoint with the kernel now, even for an instanced
      --  interface whose caps are made later.  The kernel gives each
      --  endpoint the next free index, so this fixes the indices by the
      --  order in which the server attaches its interfaces, and not by
      --  the order its clients first use them.  Caps hold the index, and
      --  the caps that persistent processes hold are saved in
      --  checkpoints, so after a restore the server's endpoints have to
      --  be where they were.

      if Rose.System_Calls.Create_Endpoint_Capability
        /= Rose.Capabilities.Null_Capability
      then
         Create_Anonymous_Endpoint (Endpoint);
      end if;

      --  Checks are suppressed in the servers, so a full table would
      --  otherwise be written past its end. Servers cannot raise, so the
      --  endpoint is not handled.

      if Context.Endpoint_Count = Max_Handled_Endpoints then
         return;
      end if;

      Context.Endpoint_Count := Context.Endpoint_Count + 1;
      Context.Endpoints (Context.Endpoint_Count) :=
        Endpoint_Record'
          (Endpoint => Endpoint,
           Handler  => Handler,
           Owns     => Owns,
           Blocked  => False,
           Params   => <>);
   end Register_Handler;

   --------------------------
   -- Release_Request_Caps --
   --------------------------

   procedure Release_Request_Caps (Mark : Natural) is
      use type Rose.Capabilities.Capability;
   begin
      for I in Mark + 1 .. Request_Count loop
         pragma Loop_Optimize (No_Unroll);
         if Request_Caps (I).Capability
           /= Rose.Capabilities.Null_Capability
         then
            Rose.System_Calls.Delete_Cap (Request_Caps (I).Capability);
         end if;
      end loop;
      Request_Count := Natural'Min (Request_Count, Mark);
   end Release_Request_Caps;

   ---------------------
   -- Remove_Instance --
   ---------------------

   procedure Remove_Instance
     (Instance   : in out Server_Instance;
      Identifier : Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Instance, Identifier);
   begin
      null;
   end Remove_Instance;

   ----------------------
   -- Set_Instance_Cap --
   ----------------------

   procedure Set_Instance_Cap
     (Instance   : in out Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Cap        : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Request_Count = Max_Request_Caps then
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
         Fail;
         return;
      end if;

      Request_Count := Request_Count + 1;
      Request_Caps (Request_Count) :=
        Request_Cap'
          (Owner      => Instance'Address,
           Endpoint   => Endpoint,
           Identifier => Identifier,
           Capability => Cap);
   end Set_Instance_Cap;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server
     (Context : in out Server_Context)
   is
   begin
      loop
         Receive_Message (Context);
      end loop;
   end Start_Server;

   ----------------------
   -- Unblock_Endpoint --
   ----------------------

   procedure Unblock_Endpoint
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id)
   is
      use type Rose.Capabilities.Capability;
      Handled : Boolean := False;
      Params  : aliased Rose.Invocation.Invocation_Record;
      Mark    : constant Natural := Request_Count;
   begin
      Context.Block_Reply := False;

      for I in 1 .. Context.Endpoint_Count loop
         declare
            use type Rose.Objects.Endpoint_Id;
            Rec : Endpoint_Record renames Context.Endpoints (I);
         begin
            --  Of the handlers that share Endpoint, the one that
            --  blocked a request (#1220).

            if Rec.Endpoint = Endpoint and then Rec.Blocked then
               if Rec.Handler /= null then
                  Params := Rec.Params;
                  Call_Handler (Context, Rec.Handler, Params);
                  if not Context.Block_Reply then
                     Rec.Blocked := False;
                  end if;
               end if;
               Handled := True;
               exit;
            end if;
         end;
      end loop;

      if Handled then
         if not Context.Block_Reply
           and then Params.Control.Flags (Rose.Invocation.Reply)
           and then Params.Cap /= Rose.Capabilities.Null_Capability
         then
            Rose.System_Calls.Invoke_Capability (Params);
         end if;
      end if;

      Release_Request_Caps (Mark);

      --  With no blocked request on Endpoint, there is nothing to do:
      --  Params holds no caller to reply to.

   end Unblock_Endpoint;

end Rose.Server;
