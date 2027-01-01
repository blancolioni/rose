with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;

with System;

with Rose.Capabilities.Standard;
with Rose.Interfaces.Processes.Process;
with Rose.Interfaces.Processes.Restorable;
with Rose.Interfaces.Processes.Signalled;
with Rose.System_Calls.Server;
with Rose.Threads;
with Rose.Words;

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

   Signal_Handlers : array (Signal_Bit) of Signal_Handler :=
                       (others => null);
   --  A process's signals are its own, whichever context receives them.

   procedure Handle_Signal
     (Invocation : in out Rose.Invocation.Invocation_Record);
   --  Call the handler of each bit in Signalled.Signal's first word.

   procedure Add_Handler
     (Context      : in out Server_Context;
      Endpoint     : Rose.Objects.Endpoint_Id;
      Handler      : Invocation_Handler;
      Owns         : Owner_Function;
      With_Context : Context_Handler;
      Context_Owns : Context_Owner_Function);
   --  Register_Handler, with or without Owns, or Register_Context_Handler.

   function Serves
     (Context    : Server_Context;
      Rec        : Endpoint_Record;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  True if the handler of Rec serves the object Identifier.

   procedure Call_Handler
     (Context      : in out Server_Context;
      Handler      : Invocation_Handler;
      With_Context : Context_Handler;
      Params       : in out Rose.Invocation.Invocation_Record);
   --  Call whichever of Handler and With_Context is not null.

   procedure Forget_Orphaned_Calls
     (Context : in out Server_Context;
      Notice  : Rose.Invocation.Invocation_Record);
   --  Forget the deferred calls of Context whose reply caps the restore
   --  notice Notice names, which came with the Restored signal (#1077).
   --  The kernel deleted those caps because their callers weren't
   --  restored, and their buffers are no longer mapped, so answering
   --  them would fault (#1114). The notice comes before any
   --  other message, so no new call has been given one of those numbers.

   --  The calls deferred in every context, in the order they came in
   --  (#1072). They are kept here, and not in their contexts, so that the
   --  calls for an object can be found when it is gone, which
   --  Remove_Instance learns with no context. A server is persistent, so
   --  they are in its checkpoints with the rest of its heap.

   type Arrival is mod 2 ** 64;
   --  Calls are numbered as they are deferred. A call that blocks again
   --  when it is unblocked keeps its number, and so its place.

   type Deferred_Call is
      record
         Context : System.Address;
         Handler : Positive;
         Params  : Rose.Invocation.Invocation_Record;
      end record;
   --  A call deferred in the context at Context (a Server_Context is
   --  limited, so it is passed by reference and stays where it is), by
   --  the handler at Handler in its endpoints, as it was received.

   package Deferred_Maps is
     new Ada.Containers.Ordered_Maps (Arrival, Deferred_Call);

   package Arrival_Vectors is
     new Ada.Containers.Vectors (Positive, Arrival);

   Held_Calls   : Deferred_Maps.Map;
   Next_Arrival : Arrival := 0;

   function Select_Calls
     (Wanted : not null access
        function (Call : Deferred_Call) return Boolean)
      return Arrival_Vectors.Vector;
   --  The numbers of the deferred calls for which Wanted is True, in
   --  order. Handlers run for them can defer, unblock and close calls, so
   --  the map is not walked while they run.

   function Deferred_Count (Context : Server_Context) return Natural;
   --  How many calls are deferred in Context.

   procedure Defer
     (Context : in out Server_Context;
      Handler : Positive;
      Params  : Rose.Invocation.Invocation_Record;
      Kept    : out Boolean);
   --  Keep Params as a call deferred by the handler at Handler, after the
   --  others, unless Context holds its limit of them already. Kept is
   --  True if it was kept.

   procedure Reply_Error
     (Call  : Rose.Invocation.Invocation_Record;
      Error : Rose.Invocation.Invocation_Error);
   --  Answer Call with Error, if it has a reply cap.

   procedure Unblock_Calls
     (Context    : in out Server_Context;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Any_Object : Boolean);
   --  Unblock, or Unblock_Endpoint if Any_Object.

   package Identifier_Sets is
     new Ada.Containers.Ordered_Sets
       (Element_Type => Rose.Objects.Capability_Identifier,
        "<"          => Rose.Objects."<",
        "="          => Rose.Objects."=");

   In_Use     : Identifier_Sets.Set;
   Last_Given : Rose.Objects.Capability_Identifier := 0;

   package Endpoint_Vectors is
     new Ada.Containers.Vectors
       (Index_Type   => Positive,
        Element_Type => Rose.Objects.Endpoint_Id,
        "="          => Rose.Objects."=");

   Registered      : Endpoint_Vectors.Vector;
   Taken_Endpoints : Endpoint_Vectors.Vector;
   --  The endpoints that the process has registered with the kernel, and
   --  those that the old version had, which Register_Endpoints registers
   --  (#1262).

   procedure Note_Endpoint (Endpoint_Id : Rose.Objects.Endpoint_Id);
   --  Add Endpoint_Id to Registered, unless it is there.
   --  The identifiers of the process's objects, which are its own,
   --  whichever context serves them (idle#84). New_Identifier counts on
   --  from the last one it gave out and never gives one out again
   --  (#1228).

   -----------------
   -- Add_Handler --
   -----------------

   procedure Add_Handler
     (Context      : in out Server_Context;
      Endpoint     : Rose.Objects.Endpoint_Id;
      Handler      : Invocation_Handler;
      Owns         : Owner_Function;
      With_Context : Context_Handler;
      Context_Owns : Context_Owner_Function)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Objects.Endpoint_Id;
   begin
      --  Register the endpoint with the kernel now, even for an instanced
      --  interface whose caps are made later, so that it is in the
      --  endpoint table that a checkpoint saves and a handover passes on.
      --  The index the kernel gives it doesn't matter: a restore puts
      --  the table back as it was, and a handover keeps the old
      --  version's indices (ADR 0032, section 6). An endpoint that
      --  another handler has registered already has its index.
      --
      --  The kernel tells a process that registers Restorable.Restored's
      --  endpoint of a restore with the Restored signal (#1077), which
      --  comes on the signal endpoint. Rose.Threads registers both, and
      --  gives the server the notice.

      if Endpoint = Rose.Interfaces.Processes.Restorable.Restored_Endpoint
      then
         Rose.Threads.Handle_Restored;
      elsif Rose.System_Calls.Create_Endpoint_Capability
        /= Rose.Capabilities.Null_Capability
        and then (for all Rec of
                    Context.Endpoints (1 .. Context.Endpoint_Count) =>
                      Rec.Endpoint /= Endpoint)
      then
         Create_Anonymous_Endpoint (Endpoint);
      end if;

      --  Checks are suppressed in the servers, so a full table would
      --  otherwise be written past its end. Servers cannot raise, so the
      --  endpoint is not handled.

      if Context.Endpoint_Count = Max_Handlers then
         return;
      end if;

      Context.Endpoint_Count := Context.Endpoint_Count + 1;
      Context.Endpoints (Context.Endpoint_Count) :=
        Endpoint_Record'
          (Endpoint     => Endpoint,
           Handler      => Handler,
           Owns         => Owns,
           With_Context => With_Context,
           Context_Owns => Context_Owns);
   end Add_Handler;

   ---------------
   -- Add_Table --
   ---------------

   procedure Add_Table
     (Context      : in out Server_Context;
      Interface_Id : Rose.Objects.Endpoint_Id;
      Table        : not null Interface_Table_Access)
   is
   begin
      Context.Tables.Append
        (Table_Record'
           (Interface_Id => Interface_Id,
            Table        => Table));
   end Add_Table;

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
     (Context      : in out Server_Context;
      Handler      : Invocation_Handler;
      With_Context : Context_Handler;
      Params       : in out Rose.Invocation.Invocation_Record)
   is
   begin
      if With_Context /= null then
         With_Context (Context, Params);
      else
         Handler (Params);
      end if;
   end Call_Handler;

   --------------------------
   -- Close_Deferred_Calls --
   --------------------------

   procedure Close_Deferred_Calls
     (Identifier : Rose.Objects.Capability_Identifier)
   is
      use type Rose.Objects.Capability_Identifier;

      function For_Object (Call : Deferred_Call) return Boolean
      is (Call.Params.Identifier = Identifier);

   begin
      if Identifier = 0 then
         return;
      end if;

      for Key of Select_Calls (For_Object'Access) loop
         declare
            Call : constant Deferred_Call := Held_Calls.Element (Key);
         begin
            Held_Calls.Delete (Key);
            Reply_Error (Call.Params, Rose.Invocation.Closed);
         end;
      end loop;
   end Close_Deferred_Calls;

   -------------------------------
   -- Create_Anonymous_Endpoint --
   -------------------------------

   procedure Create_Anonymous_Endpoint
     (Endpoint_Id  : Rose.Objects.Endpoint_Id)
   is
   begin
      Rose.System_Calls.Server.Create_Anonymous_Endpoint
        (Rose.System_Calls.Create_Endpoint_Capability, Endpoint_Id);
      Note_Endpoint (Endpoint_Id);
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
      Note_Endpoint (Endpoint_Id);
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

   -----------
   -- Defer --
   -----------

   procedure Defer
     (Context : in out Server_Context;
      Handler : Positive;
      Params  : Rose.Invocation.Invocation_Record;
      Kept    : out Boolean)
   is
   begin
      Kept := Deferred_Count (Context) < Context.Deferred_Limit;
      if Kept then
         Held_Calls.Insert
           (Next_Arrival,
            Deferred_Call'
              (Context => Context'Address,
               Handler => Handler,
               Params  => Params));
         Next_Arrival := Next_Arrival + 1;
      end if;
   end Defer;

   ----------------
   -- Defer_Call --
   ----------------

   procedure Defer_Call
     (Context  : in out Server_Context;
      Params   : Rose.Invocation.Invocation_Record;
      Deferred : out Boolean)
   is
   begin
      Deferred := False;
      for I in 1 .. Context.Endpoint_Count loop
         declare
            use type Rose.Objects.Endpoint_Id;
            Rec : Endpoint_Record renames Context.Endpoints (I);
         begin
            if Rec.Endpoint = Params.Endpoint
              and then Serves (Context, Rec, Params.Identifier)
            then
               if Rec.Handler /= null or else Rec.With_Context /= null then
                  Defer (Context, I, Params, Deferred);
               end if;
               return;
            end if;
         end;
      end loop;
   end Defer_Call;

   --------------------
   -- Deferred_Count --
   --------------------

   function Deferred_Count (Context : Server_Context) return Natural is
      use type System.Address;
      Count : Natural := 0;
   begin
      for Call of Held_Calls loop
         if Call.Context = Context'Address then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Deferred_Count;

   ----------------------
   -- Forget_Endpoints --
   ----------------------

   procedure Forget_Endpoints is
   begin
      Taken_Endpoints.Clear;
   end Forget_Endpoints;

   ---------------------------
   -- Forget_Orphaned_Calls --
   ---------------------------

   procedure Forget_Orphaned_Calls
     (Context : in out Server_Context;
      Notice  : Rose.Invocation.Invocation_Record)
   is
      use type Rose.Capabilities.Capability;
      use type System.Address;

      function Orphaned (Call : Deferred_Call) return Boolean;

      --------------
      -- Orphaned --
      --------------

      function Orphaned (Call : Deferred_Call) return Boolean is
      begin
         if Call.Context /= Context'Address then
            return False;
         end if;

         for W in Rose.Invocation.Parameter_Word_Index range
           0 .. Notice.Control.Last_Sent_Word
         loop
            if Call.Params.Reply_Cap
              = Rose.Capabilities.Capability (Notice.Data (W))
            then
               return True;
            end if;
         end loop;
         return False;
      end Orphaned;

   begin
      if not Notice.Control.Flags (Rose.Invocation.Send_Words) then
         return;
      end if;

      for Key of Select_Calls (Orphaned'Access) loop
         Held_Calls.Delete (Key);
      end loop;
   end Forget_Orphaned_Calls;

   ---------------------
   -- Free_Identifier --
   ---------------------

   procedure Free_Identifier
     (Identifier : Rose.Objects.Capability_Identifier)
   is
   begin
      In_Use.Exclude (Identifier);
   end Free_Identifier;

   ----------------------
   -- Get_Instance_Cap --
   ----------------------

   function Get_Instance_Cap
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      use Instance_Maps;
      use type Rose.Objects.Endpoint_Id;
      Position : constant Cursor := Instance.Instances.Find (Identifier);
   begin
      if Has_Element (Position) then
         for Item of
           Instance.Instances.Constant_Reference (Position).Element.all
         loop
            if Item.Endpoint = Endpoint then
               return Item.Capability;
            end if;
         end loop;
      end if;
      return Rose.Capabilities.Null_Capability;
   end Get_Instance_Cap;

   -------------------
   -- Handle_Signal --
   -------------------

   procedure Handle_Signal
     (Invocation : in out Rose.Invocation.Invocation_Record)
   is
      use type Rose.Words.Word;
      Bits : constant Rose.Words.Word := Invocation.Data (0);
   begin
      for Bit in Signal_Bit loop
         if (Bits / 2 ** Bit) mod 2 = 1
           and then Signal_Handlers (Bit) /= null
         then
            Signal_Handlers (Bit).all;
         end if;
      end loop;
   end Handle_Signal;

   ------------------
   -- Has_Instance --
   ------------------

   function Has_Instance
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean
   is
      use Instance_Maps;
      use type Rose.Objects.Endpoint_Id;
      Position : constant Cursor := Instance.Instances.Find (Identifier);
   begin
      if Has_Element (Position) then
         for Item of
           Instance.Instances.Constant_Reference (Position).Element.all
         loop
            if Item.Endpoint = Endpoint then
               return True;
            end if;
         end loop;
      end if;
      return False;
   end Has_Instance;

   ---------------------
   -- Hash_Identifier --
   ---------------------

   function Hash_Identifier
     (Identifier : Rose.Objects.Capability_Identifier)
      return Ada.Containers.Hash_Type
   is
   begin
      return Ada.Containers.Hash_Type (Identifier);
   end Hash_Identifier;

   --------------------
   -- New_Identifier --
   --------------------

   function New_Identifier return Rose.Objects.Capability_Identifier is
      use type Rose.Objects.Capability_Identifier;
   begin
      if Last_Given = Rose.Objects.Capability_Identifier'Last then
         raise Constraint_Error with "Rose.Server: no identifiers left";
      end if;
      Last_Given := Last_Given + 1;
      In_Use.Insert (Last_Given);
      return Last_Given;
   end New_Identifier;

   -------------------
   -- Note_Endpoint --
   -------------------

   procedure Note_Endpoint (Endpoint_Id : Rose.Objects.Endpoint_Id) is
   begin
      if not Registered.Contains (Endpoint_Id) then
         Registered.Append (Endpoint_Id);
      end if;
   end Note_Endpoint;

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
                         Rose.System_Calls.Bound_Cap
                           (Rose.Capabilities.Standard.Process_Interface_Cap,
                            Rose.Interfaces.Processes.Process
                              .Publish_Interface_Endpoint);
      begin
         Rose.System_Calls.Initialize_Send (Params, Publish_Cap);
         Rose.System_Calls.Send_Cap (Params, Interface_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end;
   end Publish_Interface;

   --------------------
   -- Read_Endpoints --
   --------------------

   procedure Read_Endpoints
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
      Count       : Natural;
      Endpoint_Id : Rose.Objects.Endpoint_Id;
   begin
      Taken_Endpoints.Clear;
      Natural'Read (Stream, Count);
      for I in 1 .. Count loop
         Rose.Objects.Endpoint_Id'Read (Stream, Endpoint_Id);
         Taken_Endpoints.Append (Endpoint_Id);
      end loop;
   end Read_Endpoints;

   ----------------------
   -- Read_Identifiers --
   ----------------------

   procedure Read_Identifiers
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
      use type Rose.Objects.Capability_Identifier;
      Count      : Natural;
      Identifier : Rose.Objects.Capability_Identifier;
   begin
      Natural'Read (Stream, Count);
      for I in 1 .. Count loop
         Rose.Objects.Capability_Identifier'Read (Stream, Identifier);
         In_Use.Include (Identifier);
         if Identifier > Last_Given then
            Last_Given := Identifier;
         end if;
      end loop;
   end Read_Identifiers;

   ---------------------
   -- Receive_Message --
   ---------------------

   procedure Receive_Message
     (Context : in out Server_Context)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin

      --  The scheduler receives, with every word and cap, and the buffer
      --  if there is one, so that the process's other threads run while
      --  this one waits, and their replies, signals and timers reach
      --  them (#363). A process with one thread waits as it did.

      Rose.Threads.Wait_Message (Params);

      if Context.Hook /= null then
         Context.Hook (Params);
      end if;

      --  The restore notice, which Rose.Threads makes from the Restored
      --  signal (#1077), has no reply cap. It names the reply caps of
      --  deferred calls whose callers weren't restored (#1114).

      declare
         use type Rose.Objects.Endpoint_Id;
      begin
         if Params.Endpoint
           = Rose.Interfaces.Processes.Restorable.Restored_Endpoint
           and then Params.Reply_Cap = Rose.Capabilities.Null_Capability
         then
            Forget_Orphaned_Calls (Context, Params);
         end if;
      end;

      declare
         Handled : Boolean := False;
         Matched : Boolean := False;
         --  A handler has the endpoint, but none of them owns the object:
         --  the object is gone, as a handler that can't find it says.
      begin
         for I in 1 .. Context.Endpoint_Count loop
            declare
               use type Rose.Objects.Endpoint_Id;
               Rec : Endpoint_Record renames Context.Endpoints (I);
               Saved_Params : constant Rose.Invocation.Invocation_Record :=
                                Params;
            begin
               if Rec.Endpoint = Params.Endpoint then
                  Matched := True;
               end if;

               if Rec.Endpoint = Params.Endpoint
                 and then Serves (Context, Rec, Params.Identifier)
               then
                  if Rec.Handler /= null or else Rec.With_Context /= null then
                     Context.Block_Reply := False;
                     Call_Handler
                       (Context, Rec.Handler, Rec.With_Context, Params);
                     if Context.Block_Reply then
                        declare
                           Kept : Boolean;
                        begin
                           Defer (Context, I, Saved_Params, Kept);

                           --  With too many calls waiting, this one fails,
                           --  since its handler can't answer it now.

                           if not Kept then
                              Reply_Error
                                (Saved_Params,
                                 Rose.Invocation.Request_Would_Block);
                           end if;
                        end;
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
         elsif Params.Reply_Cap /= Rose.Capabilities.Null_Capability then

            --  No handler took the request, so the error is the reply:
            --  Send_Error only sets it, and a caller that gets no reply
            --  waits for good (#754).

            Rose.System_Calls.Initialize_Reply (Params, Params.Reply_Cap);
            Rose.System_Calls.Send_Error
              (Params,
               (if Matched then Rose.Invocation.Invalid_Operation
                else Rose.Invocation.Invalid_Endpoint));
            Rose.System_Calls.Invoke_Capability (Params);
         end if;
      end;

   end Receive_Message;

   ------------------------------
   -- Register_Context_Handler --
   ------------------------------

   procedure Register_Context_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Context_Handler;
      Owns     : Context_Owner_Function)
   is
   begin
      Add_Handler (Context, Endpoint, null, null, Handler, Owns);
   end Register_Context_Handler;

   ------------------------
   -- Register_Endpoints --
   ------------------------

   procedure Register_Endpoints is
      use type Rose.Capabilities.Capability;
   begin
      if Rose.System_Calls.Create_Endpoint_Capability
        = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      for Endpoint_Id of Taken_Endpoints loop
         if not Registered.Contains (Endpoint_Id) then
            Create_Anonymous_Endpoint (Endpoint_Id);
         end if;
      end loop;
      Taken_Endpoints.Clear;
   end Register_Endpoints;

   ----------------------
   -- Register_Handler --
   ----------------------

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler)
   is
   begin
      Add_Handler (Context, Endpoint, Handler, null, null, null);
   end Register_Handler;

   ----------------------
   -- Register_Handler --
   ----------------------

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler;
      Owns     : Owner_Function)
   is
   begin
      Add_Handler (Context, Endpoint, Handler, Owns, null, null);
   end Register_Handler;

   ---------------------
   -- Remove_Instance --
   ---------------------

   procedure Remove_Instance
     (Instance   : in out Server_Instance;
      Identifier : Rose.Objects.Capability_Identifier)
   is
      use Instance_Maps;
      Position : Cursor := Instance.Instances.Find (Identifier);
   begin
      if Has_Element (Position) then
         for Item of
           Instance.Instances.Constant_Reference (Position).Element.all
         loop
            Rose.System_Calls.Delete_Cap (Item.Capability);
         end loop;
         Instance.Instances.Delete (Position);
      end if;

      Close_Deferred_Calls (Identifier);
   end Remove_Instance;

   -----------------
   -- Reply_Error --
   -----------------

   procedure Reply_Error
     (Call  : Rose.Invocation.Invocation_Record;
      Error : Rose.Invocation.Invocation_Error)
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Call.Reply_Cap /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Reply (Params, Call.Reply_Cap);
         Rose.System_Calls.Send_Error (Params, Error);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Reply_Error;

   ------------------
   -- Select_Calls --
   ------------------

   function Select_Calls
     (Wanted : not null access
        function (Call : Deferred_Call) return Boolean)
      return Arrival_Vectors.Vector
   is
      Keys : Arrival_Vectors.Vector;
   begin
      for Position in Held_Calls.Iterate loop
         if Wanted (Deferred_Maps.Element (Position)) then
            Keys.Append (Deferred_Maps.Key (Position));
         end if;
      end loop;
      return Keys;
   end Select_Calls;

   ------------
   -- Serves --
   ------------

   function Serves
     (Context    : Server_Context;
      Rec        : Endpoint_Record;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean
   is
   begin
      if Rec.Context_Owns /= null then
         return Rec.Context_Owns (Context, Identifier);
      elsif Rec.Owns /= null then
         return Rec.Owns (Identifier);
      else
         return True;
      end if;
   end Serves;

   ------------------------
   -- Set_Deferred_Limit --
   ------------------------

   procedure Set_Deferred_Limit
     (Context : in out Server_Context;
      Limit   : Natural)
   is
   begin
      Context.Deferred_Limit := Limit;
   end Set_Deferred_Limit;

   ----------------------
   -- Set_Instance_Cap --
   ----------------------

   procedure Set_Instance_Cap
     (Instance   : in out Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Cap        : Rose.Capabilities.Capability)
   is
      use Instance_Maps;
      Position : Cursor;
      Inserted : Boolean;
   begin
      --  A server asks Has_Instance first, so an endpoint that is already
      --  there is left as it is: the first cap set is the one found.

      if Has_Instance (Instance, Endpoint, Identifier) then
         return;
      end if;

      Instance.Instances.Insert
        (Identifier, Handler_Vectors.Empty_Vector, Position, Inserted);
      Instance.Instances.Reference (Position).Append
        (Instanced_Handler_Record'
           (Endpoint   => Endpoint,
            Capability => Cap));

   exception
      when Storage_Error =>

         --  The heap is full. The cap is deleted, and the request fails:
         --  the generated handler replies Exception_Raised, rather than
         --  sending a null cap that the client only finds when it uses
         --  it (#1532).

         Rose.System_Calls.Delete_Cap (Cap);
         raise;
   end Set_Instance_Cap;

   ----------------------
   -- Set_Receive_Hook --
   ----------------------

   procedure Set_Receive_Hook
     (Context : in out Server_Context;
      Hook    : Receive_Hook)
   is
   begin
      Context.Hook := Hook;
   end Set_Receive_Hook;

   ------------------------
   -- Set_Signal_Handler --
   ------------------------

   procedure Set_Signal_Handler
     (Context : in out Server_Context;
      Bit     : Signal_Bit;
      Handler : Signal_Handler)
   is
   begin
      Signal_Handlers (Bit) := Handler;

      --  A pausable call runs the handlers while it waits (#2482).

      Rose.Threads.Set_Signal_Dispatcher (Handle_Signal'Access);

      --  If the kernel refuses, the signal keeps its default action,
      --  and Handler is never called.

      if Bit in Rose.Signals.Named_Signal
        and then not Rose.System_Calls.Handle_Named_Signal (Bit)
      then
         null;
      end if;

      if not Context.Has_Signals then
         Register_Handler
           (Context, Rose.Interfaces.Processes.Signalled.Signal_Endpoint,
            Handle_Signal'Access);
         Context.Has_Signals := True;
      end if;
   end Set_Signal_Handler;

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

   -----------
   -- Table --
   -----------

   function Table
     (Context      : Server_Context;
      Interface_Id : Rose.Objects.Endpoint_Id)
      return Interface_Table_Access
   is
      use type Rose.Objects.Endpoint_Id;
   begin
      for Item of Context.Tables loop
         if Item.Interface_Id = Interface_Id then
            return Item.Table;
         end if;
      end loop;
      return null;
   end Table;

   -------------
   -- Unblock --
   -------------

   procedure Unblock
     (Context    : in out Server_Context;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
   is
   begin
      Unblock_Calls (Context, Endpoint, Identifier, Any_Object => False);
   end Unblock;

   -------------------
   -- Unblock_Calls --
   -------------------

   procedure Unblock_Calls
     (Context    : in out Server_Context;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Any_Object : Boolean)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Objects.Capability_Identifier;
      use type Rose.Objects.Endpoint_Id;
      use type System.Address;

      Outer_Block : constant Boolean := Context.Block_Reply;
      --  Whether the handler that is unblocking these, if one is, has
      --  blocked its own call. Its call is answered, or deferred, as if
      --  these had not run.

      function Waiting (Call : Deferred_Call) return Boolean
      is (Call.Context = Context'Address
          and then Call.Params.Endpoint = Endpoint
          and then (Any_Object or else Call.Params.Identifier = Identifier));

   begin
      for Key of Select_Calls (Waiting'Access) loop

         --  A handler run for an earlier one may have closed it.

         if Held_Calls.Contains (Key) then
            declare
               Call   : constant Deferred_Call := Held_Calls.Element (Key);
               Rec    : Endpoint_Record renames
                          Context.Endpoints (Call.Handler);
               Params : aliased Rose.Invocation.Invocation_Record :=
                          Call.Params;
            begin
               Held_Calls.Delete (Key);
               Context.Block_Reply := False;
               Call_Handler (Context, Rec.Handler, Rec.With_Context, Params);
               if Context.Block_Reply then
                  Held_Calls.Insert (Key, Call);
               elsif Params.Control.Flags (Rose.Invocation.Reply)
                 and then Params.Cap /= Rose.Capabilities.Null_Capability
               then
                  Rose.System_Calls.Invoke_Capability (Params);
               end if;
            end;
         end if;
      end loop;

      Context.Block_Reply := Outer_Block;
   end Unblock_Calls;

   ----------------------
   -- Unblock_Endpoint --
   ----------------------

   procedure Unblock_Endpoint
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id)
   is
   begin
      Unblock_Calls (Context, Endpoint, 0, Any_Object => True);
   end Unblock_Endpoint;

   ---------------------------
   -- Update_Deferred_Calls --
   ---------------------------

   procedure Update_Deferred_Calls
     (Context : in out Server_Context;
      Update  : not null access procedure
        (Params : in out Rose.Invocation.Invocation_Record;
         Keep   : in out Boolean))
   is
      use type System.Address;

      function Of_Context (Call : Deferred_Call) return Boolean
      is (Call.Context = Context'Address);

   begin
      for Key of Select_Calls (Of_Context'Access) loop
         if Held_Calls.Contains (Key) then
            declare
               Call : Deferred_Call := Held_Calls.Element (Key);
               Keep : Boolean := True;
            begin
               Update (Call.Params, Keep);
               if Keep then
                  Held_Calls.Replace (Key, Call);
               else
                  Held_Calls.Delete (Key);
               end if;
            end;
         end if;
      end loop;
   end Update_Deferred_Calls;

   ---------------------
   -- Write_Endpoints --
   ---------------------

   procedure Write_Endpoints
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Natural'Write (Stream, Natural (Registered.Length));
      for Endpoint_Id of Registered loop
         Rose.Objects.Endpoint_Id'Write (Stream, Endpoint_Id);
      end loop;
   end Write_Endpoints;

   -----------------------
   -- Write_Identifiers --
   -----------------------

   procedure Write_Identifiers
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Natural'Write (Stream, Natural (In_Use.Length));
      for Identifier of In_Use loop
         Rose.Objects.Capability_Identifier'Write (Stream, Identifier);
      end loop;
   end Write_Identifiers;

end Rose.Server;
