with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.System_Calls;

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
   --  for which Owns is true, as in the user target (idle#84). Several
   --  handlers can share an endpoint, as the server packages of two
   --  interfaces with a common ancestor do: a call goes to the first
   --  whose Owns is true for its identifier, or that has no Owns, and
   --  fails with Invalid_Object if there is none (#1220).

   procedure Receive_Message
     (Context : in out Server_Context);
   --  wait for a single message on one of the context endpoints

   procedure Start_Server
     (Context : in out Server_Context);
   --  receive messages until the server is killed

   procedure Block_Current_Request
     (Context : in out Server_Context);

   procedure Unblock_Endpoint
     (Context  : in out Server_Context;
      Endpoint : Rose.Objects.Endpoint_Id);

   procedure Fail
     (Error : Rose.Invocation.Invocation_Error :=
        Rose.Invocation.Request_Error);
   --  Make the request being handled fail with Error. A boot server can't
   --  raise, and its generated handlers always reply OK, so when the
   --  handler returns, its reply is replaced by one that carries only
   --  Error. The caller's client sees it as Has_Error, or as
   --  Invocation_Error in the userland RTS (#945).

   --  An instanced interface's caps, one for each endpoint and object,
   --  are made when a client asks for them, and only for the reply that
   --  sends them: the server deletes its copies once the reply has gone,
   --  and makes them again if it is asked again (#1532). A client's copy
   --  doesn't depend on the server's, and a boot server starts afresh
   --  after a restore, so it never needed to keep them. Until #1532 the
   --  server kept every one in a pool of 4096, which stopped launches at
   --  about 160 processes.

   type Server_Instance is limited private;

   function Has_Instance
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  True if a handler running now has set the cap of Endpoint for
   --  Identifier in Instance.

   procedure Set_Instance_Cap
     (Instance   : in out Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier;
      Cap        : Rose.Capabilities.Capability);
   --  Keep Cap, the cap of Endpoint for Identifier in Instance, until the
   --  reply to the request being handled has gone, and then delete it.
   --  If the server is keeping as many as it can, it deletes Cap now,
   --  and the request fails (Fail).

   procedure Remove_Instance
     (Instance   : in out Server_Instance;
      Identifier : Rose.Objects.Capability_Identifier);
   --  The object Identifier is gone. The server keeps no caps for it
   --  after a reply, so there is nothing to do; the generated server
   --  packages call it.

   function Get_Instance_Cap
     (Instance   : Server_Instance;
      Endpoint   : Rose.Objects.Endpoint_Id;
      Identifier : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;
   --  The cap that Set_Instance_Cap set for Endpoint and Identifier in
   --  Instance while a handler running now ran, or the null cap.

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
   Max_Request_Caps : constant := 16;
   --  The instance caps that the server keeps until their replies have
   --  gone (the body's Request_Caps). A reply sends at most four, and a
   --  handler that unblocks another request runs that one's handler
   --  inside its own, so this allows four handlers inside each other.

   type Endpoint_Record is
      record
         Endpoint  : Rose.Objects.Endpoint_Id;
         Handler   : Invocation_Handler;
         Owns      : Owner_Function;
         Blocked   : Boolean;
         Params    : Rose.Invocation.Invocation_Record;
      end record;

   type Endpoint_Array is
     array (1 .. Max_Handled_Endpoints) of Endpoint_Record;

   type Server_Context is limited
      record
         Receive_Cap    : Rose.Capabilities.Capability :=
                            Rose.Capabilities.Null_Capability;
         Endpoint_Count : Natural := 0;
         Endpoints      : Endpoint_Array;
         Block_Reply    : Boolean := False;
      end record;

   type Server_Instance is limited
      record
         Tag : Boolean := False;
      end record;
   --  The caps that an instanced interface's handlers set are marked
   --  with its Server_Instance's address. The record only gives it one:
   --  the generated server packages declare their instance at library
   --  level, so the address doesn't change.

end Rose.Server;
