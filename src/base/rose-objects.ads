with Rose.Words;

package Rose.Objects is

   pragma Pure (Rose.Objects);

   type Endpoint_Id is mod 2 ** 64;

   Null_Endpoint_Id : constant Endpoint_Id := 0;

   subtype Valid_Endpoint_Id is Endpoint_Id range 1 .. Endpoint_Id'Last;

   type Endpoint_Index is mod 2 ** 8;

   Max_Process_Endpoints : constant := 128;
   --  The endpoints that one process can register (#1198). It sizes the
   --  kernel's table in the process record
   --  (Rose.Kernel.Processes.Max_Registered_Endpoints), the table in a
   --  checkpoint's process record (Rose.Checkpoints.Max_Saved_Endpoints)
   --  and Rose.Server's (Max_Handled_Endpoints), which must all be equal.
   --  Changing it changes the checkpoint format, and so needs a new
   --  Kernel_Table_Version: it went from 64 to 128 in version 15
   --  (#1199). Index 0 means no endpoint, so a capability's 8-bit
   --  Endpoint field can name at most 255.

   pragma Compile_Time_Error
     (Max_Process_Endpoints > Endpoint_Index'Last,
      "a capability's endpoint field can't name that many endpoints");

   type Capability_Identifier is mod 2 ** 32;
   --  What a server names the object that a capability reaches. It is
   --  carried in the top half of the payload of a capability whose
   --  payload is a process's object id, and arrives whole in the
   --  invocation record (#1228). It was 16 bits, in the header, before.

   type Rescinded_Count is mod 2 ** 32;
   --  It was 20 bits before #1228, and wrapped after about a million
   --  rescinds of one capability.

   type Call_Number is mod 2 ** 32;
   --  Which of a process's calls a reply capability answers. A reply cap
   --  carries it where other capabilities have their rescinded count, and
   --  a reply is delivered only if it is the caller's current call
   --  (#1076).

   type Derivation_Id is mod 2 ** 16;
   --  The derivation record of a capability, or 0 if it was not derived
   --  (ADR 0001). The kernel's table is sized on its own
   --  (Rose.Kernel.Derivations.Max_Records); this only bounds it.

   type Page_Id is new Rose.Words.Word_64;
   Null_Page_Id : constant Page_Id := 0;

   type Object_Id is new Rose.Words.Word_64;
   Null_Object_Id : constant Object_Id := 0;

   subtype Page_Object_Id is Object_Id range
     16#FF00_0000_0000_0000# .. 16#FFFF_FFFF_FFFF_FFFF#;

   subtype Process_Object_Id is Object_Id range
     16#0000_0000_0000_0001# .. 16#0000_0000_FFFF_FFFF#;

   subtype Boot_Process_Object_Id is Process_Object_Id range 1 .. 255;
   --  The object ids of the boot modules.  The kernel gives idle and init
   --  the first two, and init chooses one for each boot module it
   --  launches, so that a boot server has the same object id on every
   --  boot, whichever other modules are launched.  Other processes have
   --  ids above these, which are never used again.

   Idle_Object_Id : constant Object_Id := 1;
   Init_Object_Id : constant Object_Id := 2;

   First_Process_Object_Id : constant Object_Id :=
                               Boot_Process_Object_Id'Last + 1;
   --  The object id of the first process that is not a boot module.

   function Is_Page_Object_Id (Id : Object_Id) return Boolean
   is (Id in Page_Object_Id);

   function To_Page_Id (Id : Object_Id) return Page_Id
   is (Page_Id (Id and 16#00FF_FFFF_FFFF_FFFF#));

   function Is_Process_Object_Id (Id : Object_Id) return Boolean
   is (Id in Process_Object_Id);

   function Process_Identifier (Oid : Object_Id) return Capability_Identifier
   is (Capability_Identifier (Oid mod 2 ** 32));
   --  The identifier of the caps that mem makes for the process with
   --  object id Oid, and of the kernel's message to mem when the process
   --  exits (#697): the object id itself, which is never 0, and which no
   --  other process has (#1228). Oid is a process object id, which has
   --  no more than 32 bits. It was folded into 16 bits before, and
   --  two processes could share one.

   type Rose_Ticks is new Rose.Words.Word_64;

   type Allocation_Count is mod 2 ** 4;
   --  a capability can be used between 1 and 15 times, or infinity times.

end Rose.Objects;
