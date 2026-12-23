with Ada.Containers.Hashed_Maps;
with Ada.Containers.Vectors;
with Ada.Streams;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls;
with Rose.Signals;

package Rose.Server is

   type Invocation_Handler is access
     procedure (Invocation : in out Rose.Invocation.Invocation_Record);

   type Server_Context is limited private;

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler);

   type Owner_Function is access
     function (Identifier : Rose.Objects.Capability_Identifier)
               return Boolean;

   procedure Register_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Invocation_Handler;
      Owns     : Owner_Function);
   --  As Register_Handler, for a handler that serves only the objects
   --  for which Owns is true (idle#84). Several handlers can share an
   --  endpoint, as the server packages of two interfaces with a common
   --  ancestor do: a call goes to the first whose Owns is true for its
   --  identifier. A handler registered without Owns serves every
   --  identifier.

   --  The server packages that idle generates keep the objects attached
   --  to a context in the context, not in the package, so that each
   --  context serves only its own objects (idle#108, #940). Their
   --  handlers are given the context that received the call.

   type Context_Handler is access
     procedure (Context    : in out Server_Context;
                Invocation : in out Rose.Invocation.Invocation_Record);

   type Context_Owner_Function is access
     function (Context    : Server_Context;
               Identifier : Rose.Objects.Capability_Identifier)
               return Boolean;

   procedure Register_Context_Handler
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id;
      Handler  : Context_Handler;
      Owns     : Context_Owner_Function);
   --  As Register_Handler with Owns, for a handler and an Owns that are
   --  given the context.

   type Interface_Table is abstract tagged limited null record;
   --  A server package's table of the objects attached to a context,
   --  which the package extends.

   type Interface_Table_Access is access all Interface_Table'Class;

   function Table
     (Context      : Server_Context;
      Interface_Id : Rose.Objects.Endpoint_Id)
      return Interface_Table_Access;
   --  The table that Add_Table added for Interface_Id, or null if none.

   procedure Add_Table
     (Context      : in out Server_Context;
      Interface_Id : Rose.Objects.Endpoint_Id;
      Table        : not null Interface_Table_Access);
   --  Keep Table for Interface_Id in Context. The table lives as long as
   --  the program: a context has no finalization to free it.

   function New_Identifier return Rose.Objects.Capability_Identifier;
   --  An identifier for a new object, unique in the process among the
   --  identifiers in use, so that the objects of every server package in
   --  the process can be told apart (idle#84). It is never 0, the
   --  identifier of an endpoint that is not instanced. No identifier is
   --  given out twice, so a cap that outlives its object can reach no
   --  other (#1228). Raises Constraint_Error once all 2 ** 32 - 1 have
   --  been given out.

   procedure Free_Identifier
     (Identifier : Rose.Objects.Capability_Identifier);
   --  Identifier is no longer in use, and Write_Identifiers leaves it
   --  out. It is not given out again.

   --  A new version of a replaceable server gives its objects the
   --  identifiers that they had in the old version, which clients' caps
   --  name (ADR 0032, #865). The old version writes the identifiers in
   --  use, and the new one reads them before it attaches its objects.

   procedure Write_Identifiers
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write the identifiers in use. The same identifiers are written the
   --  same way, whatever was given out and freed before.

   procedure Read_Identifiers
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Mark the identifiers that Write_Identifiers wrote in use, so that
   --  New_Identifier gives out none of them, and give out new ones from
   --  after the highest of them.

   --  The kernel swaps the two versions only if the new one has every
   --  endpoint that the old one registered (ADR 0032, section 6). A
   --  server registers an interface's endpoints when it attaches its
   --  first object of that interface, so which ones it has depends on
   --  what it has served: the old version writes them, and the new one
   --  registers those it lacks (#1262).

   procedure Write_Endpoints
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Write the endpoints that the process has registered, in the order
   --  it registered them.

   procedure Read_Endpoints
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Keep the endpoints that Write_Endpoints wrote, for
   --  Register_Endpoints.

   procedure Forget_Endpoints;
   --  Forget the endpoints that Read_Endpoints kept. A process that starts
   --  from a saved state takes no other's place, so the kernel never swaps
   --  it, and it registers only its own: another program's would count
   --  against its limit (ADR 0074, section 8).

   procedure Register_Endpoints;
   --  Register each endpoint that Read_Endpoints kept and the process
   --  hasn't registered. It needs the cap to create endpoints
   --  (Rose.System_Calls.Use_Capabilities): without it, nothing is
   --  registered.

   procedure Receive_Message
     (Context : in out Server_Context);
   --  wait for a single message on one of the context endpoints

   procedure Start_Server
     (Context : in out Server_Context);
   --  receive messages until the server is killed

   --  A call that a handler blocks with Block_Current_Request is deferred:
   --  Rose.Server keeps it, with its reply cap, and goes on receiving.
   --  Unblocking it calls its handler again with the same call, which
   --  answers it, or blocks it again. Calls are deferred for each object
   --  (#1072): a server can hold a call for each of its objects, or more
   --  than one for an object, and unblock those of one object, in the
   --  order they came in. A new version of a replaceable server takes
   --  over the old version's deferred calls (ADR 0032, #879).

   procedure Block_Current_Request
     (Context : in out Server_Context);
   --  Defer the call that the handler is serving, once it returns. If
   --  Context has Deferred_Limit calls deferred already, the call fails
   --  with Request_Would_Block instead.

   procedure Unblock
     (Context    : in out Server_Context;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier);
   --  Call the handlers of the calls deferred on Endpoint for the object
   --  Identifier again, in the order they came in. A call that blocks
   --  again keeps its place. A handler can unblock calls while it serves
   --  another, which it still answers.

   procedure Unblock_Endpoint
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id);
   --  As Unblock, for the calls deferred on Endpoint for every object.

   procedure Close_Deferred_Calls
     (Identifier : Rose.Objects.Capability_Identifier);
   --  Fail every call deferred for the object Identifier, in any context,
   --  with Closed: the object is gone. Remove_Instance does it, so a
   --  server that idle generates does it when an object is released or
   --  detached; another server calls it when it ends an object. Nothing
   --  is done for identifier 0, which is not an object's.

   Default_Deferred_Limit : constant := 64;

   procedure Set_Deferred_Limit
     (Context : in out Server_Context;
      Limit   : Natural);
   --  Hold at most Limit deferred calls for Context, which holds
   --  Default_Deferred_Limit until this is called. Calls deferred already
   --  are kept.

   type Receive_Hook is access procedure
     (Params : Rose.Invocation.Invocation_Record);

   procedure Set_Receive_Hook
     (Context : in out Server_Context;
      Hook    : Receive_Hook);
   --  Call Hook with each message that Context receives, before it is
   --  handled. Rose.Replacement takes the reply caps of a handover in it.

   procedure Update_Deferred_Calls
     (Context : in out Server_Context;
      Update  : not null access procedure
        (Params : in out Rose.Invocation.Invocation_Record;
         Keep   : in out Boolean));
   --  Call Update with each call deferred for Context, in the order they
   --  came in, with Keep True. The call stays deferred, as Update leaves
   --  Params, if Keep is still True, and is forgotten, with no reply, if
   --  not.

   procedure Defer_Call
     (Context  : in out Server_Context;
      Params   : Rose.Invocation.Invocation_Record;
      Deferred : out Boolean);
   --  Keep Params as a deferred call of the handler that would serve it,
   --  after those deferred already, as if that handler had blocked it, so
   --  that unblocking it answers it, and set Deferred. Deferred is False,
   --  and nothing is kept, if no handler would serve it, or if Context
   --  holds Deferred_Limit calls already.

   --  Signals (ADR 0006, #708). A process makes signal caps for its own
   --  bits with Rose.System_Calls.Create_Signal_Cap, and gives them to
   --  whoever is to signal it. When it next receives, the kernel sends
   --  every bit that is set, and Rose.Server calls the handler for each.
   --  Bits 0 to 7 are the named signals (Rose.Signals, #1075), whose caps
   --  the process's launcher holds.

   subtype Signal_Bit is Rose.Signals.Signal_Bit;

   type Signal_Handler is access procedure;

   procedure Set_Signal_Handler
     (Context : in out Server_Context;
      Bit     : Signal_Bit;
      Handler : Signal_Handler);
   --  Call Handler when Bit is signalled. The first handler attaches the
   --  Signalled interface to Context, so a process that sets none sees
   --  no change. Bits with no handler are ignored. For a named signal it
   --  also tells the kernel that the process handles it
   --  (Rose.System_Calls.Handle_Named_Signal), so that the signal calls
   --  Handler instead of taking its default action. Without the
   --  Handle_Signal cap, or for a named signal that the kernel doesn't
   --  let a process handle yet, Handler is kept but never called.

   type Server_Instance is limited private;

   function Has_Instance
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;

   procedure Set_Instance_Cap
     (Instance   : in out Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Cap        : Rose.Capabilities.Capability);
   --  Keep Cap, the cap of Endpoint for Identifier in Instance, until the
   --  object is removed. A userland server is restored with its caps, so
   --  it keeps them, unlike a boot server (#1532). If the heap is full,
   --  Cap is deleted and Storage_Error propagates, and the request fails.

   procedure Remove_Instance
     (Instance   : in out Server_Instance;
      Identifier : Rose.Objects.Capability_Identifier);
   --  Delete the caps of the endpoints for Identifier in Instance, and
   --  forget them: the object Identifier is gone. Its deferred calls fail
   --  (Close_Deferred_Calls).

   function Get_Instance_Cap
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Create_Endpoint
     (Endpoint_Id  : Rose.Objects.Endpoint_Id;
      Identifier   : Rose.Objects.Capability_Identifier := 0)
      return Rose.Capabilities.Capability;

   procedure Create_Anonymous_Endpoint
     (Endpoint_Id  : Rose.Objects.Endpoint_Id);

   procedure Declare_Members
     (Interface_Id : Rose.Objects.Endpoint_Id;
      Members      : Rose.System_Calls.Endpoint_Id_Array);
   --  Declare Members, the endpoints of every operation of the interface
   --  Interface_Id, inherited ones included, so that clients can bind
   --  them by endpoint id (ADR 0075, section 2). The process must have
   --  registered all of them. They are declared a few at a time
   --  (Rose.System_Calls.Max_Declared_Members), each time naming the
   --  interface; with no members, the interface is still declared.
   --  Nothing is raised or reported: if a call fails, the rest are not
   --  made. Declaring fails with Request_Would_Block only when the kernel
   --  has no room for the process's first member page, before anything is
   --  declared, and then the interface stays undeclared and its clients
   --  ask for its caps by position (ADR 0075, section 3). It does nothing
   --  without a Create_Endpoint cap. An interface that has been declared
   --  whole isn't declared again.

   procedure Publish_Interface
     (Interface_Cap : Rose.Capabilities.Capability);
   --  Publish Interface_Cap through the Process interface of the current
   --  process, which must have been started through exec
   --  (see Rose.Capabilities.Standard).

private

   Max_Handled_Endpoints  : constant :=
                              Rose.Objects.Max_Process_Endpoints;
   --  As many as the kernel registers for a process (#1198): a smaller
   --  table would refuse a registration that the kernel accepted, and
   --  its handler would go missing.

   Max_Handlers : constant := 2 * Max_Handled_Endpoints;
   --  Handlers that share an endpoint each have a record, so there can be
   --  more records than endpoints.

   --  A userland process has a heap, so the table of an instanced server
   --  has no fixed size: it holds the caps of each object, found by the
   --  object's identifier, and grows with the objects the server serves.

   type Instanced_Handler_Record is
      record
         Endpoint   : Rose.Objects.Endpoint_Id;
         Capability : Rose.Capabilities.Capability;
      end record;

   package Handler_Vectors is
     new Ada.Containers.Vectors (Positive, Instanced_Handler_Record);

   function Hash_Identifier
     (Identifier : Rose.Objects.Capability_Identifier)
      return Ada.Containers.Hash_Type;

   package Instance_Maps is
     new Ada.Containers.Hashed_Maps
       (Key_Type        => Rose.Objects.Capability_Identifier,
        Element_Type    => Handler_Vectors.Vector,
        Hash            => Hash_Identifier,
        Equivalent_Keys => Rose.Objects."=",
        "="             => Handler_Vectors."=");

   type Endpoint_Record is
      record
         Endpoint     : Rose.Objects.Endpoint_Id;
         Handler      : Invocation_Handler;
         Owns         : Owner_Function;
         With_Context : Context_Handler;
         Context_Owns : Context_Owner_Function;
      end record;
   --  A handler is either Handler, with Owns, or With_Context, with
   --  Context_Owns. Its deferred calls are kept in the body, with every
   --  other context's, so that an object's can be found when it is gone.

   type Table_Record is
      record
         Interface_Id : Rose.Objects.Endpoint_Id;
         Table        : Interface_Table_Access;
      end record;

   package Table_Vectors is
     new Ada.Containers.Vectors (Positive, Table_Record);

   type Endpoint_Array is
     array (1 .. Max_Handlers) of Endpoint_Record;

   type Server_Context is limited
      record
         Receive_Cap    : Rose.Capabilities.Capability :=
                            Rose.Capabilities.Null_Capability;
         Endpoint_Count : Natural := 0;
         Endpoints      : Endpoint_Array;
         Block_Reply    : Boolean := False;
         Deferred_Limit : Natural := Default_Deferred_Limit;
         Has_Signals    : Boolean := False;
         Hook           : Receive_Hook := null;
         Tables         : Table_Vectors.Vector;
      end record;

   type Server_Instance is limited
      record
         Instances : Instance_Maps.Map;
      end record;

end Rose.Server;
