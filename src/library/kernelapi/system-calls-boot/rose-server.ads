with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;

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

   procedure Remove_Instance
     (Instance   : in out Server_Instance;
      Identifier : Rose.Objects.Capability_Identifier);
   --  Delete the caps of the endpoints for Identifier in Instance, and
   --  forget them: the object Identifier is gone.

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
   Max_Endpoint_Instances : constant := 4096;
   --  An instanced server has a cap for each endpoint and object, which
   --  it keeps in one pool for all its interfaces (the body's Pool), so
   --  this bounds how many it can serve: mem uses eight for each process,
   --  and the store's regions take one for each endpoint that is asked
   --  for. When the pool is full, the caps of new objects are null.
   --  Each interface used to have a table of 1024, which the store's
   --  regions filled (#1090).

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
   --  An instanced interface's entries are in the server's pool, marked
   --  with its Server_Instance's address. The record only gives it one:
   --  the generated server packages declare their instance at library
   --  level, so the address doesn't change.

end Rose.Server;
