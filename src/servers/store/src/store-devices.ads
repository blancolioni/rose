with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Objects;
with Rose.Words;

package Store.Devices is

   procedure Add_Backing_Store
     (Id     : in Rose.Objects.Capability_Identifier;
      Device : in Rose.Capabilities.Capability);

   function Get_Root_Bank
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;
   --  The cap for the root bank, which every other bank is below.

   function Reserve_From_Bank
     (Id   : Rose.Objects.Capability_Identifier;
      Size : Rose.Words.Word_64)
      return Rose.Capabilities.Capability;
   --  Reserve a region from bank Id, and charge it to the bank and every
   --  bank above it.  Fails, with the null cap, if that would take one of
   --  them over a limit.

   function Create_Sub_Bank
     (Id           : Rose.Objects.Capability_Identifier;
      Page_Limit   : Rose.Words.Word_64;
      Region_Limit : Rose.Words.Word)
      return Rose.Capabilities.Capability;
   --  A bank below bank Id, with limits that are zero if it has none.

   function Add_Dependent
     (Id     : Rose.Objects.Capability_Identifier;
      Signal : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Register a dependent object with bank Id (ADR 0014, section 3),
   --  and return the cap for its Dependent interface: when the bank, or
   --  a bank above it, is destroyed, raise Signal, and say Destroyed.
   --  The null cap, and Signal deleted, if bank Id doesn't exist or
   --  there is no room.

   function Dependent_Destroyed
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  True if the bank of dependent Id has been destroyed.

   procedure Release_Dependent
     (Id : Rose.Objects.Capability_Identifier);
   --  End the registration of dependent Id.

   function Bank_Index
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word;
   --  Bank Id's index, which names it to Process_Banks (#750).

   function Create_Process_Bank
     (Id        : Rose.Objects.Capability_Identifier;
      Parent    : Rose.Words.Word;
      Process   : Rose.Objects.Object_Id;
      Transient : Boolean)
      return Rose.Capabilities.Capability;
   --  A new sub-bank of bank Parent that is Process's own (ADR 0015), or
   --  the null cap.

   function Process_Bank
     (Id      : Rose.Objects.Capability_Identifier;
      Process : Rose.Objects.Object_Id)
      return Rose.Capabilities.Capability;
   --  Process's own bank, or the null cap.

   procedure End_Process
     (Id      : Rose.Objects.Capability_Identifier;
      Process : Rose.Objects.Object_Id);
   --  Destroy Process's own bank, if it has one, and queue the processes
   --  whose banks are below it to be ended.

   procedure Set_Ended
     (Id    : Rose.Objects.Capability_Identifier;
      Ended : Rose.Capabilities.Capability);
   --  The cap to send to, without waiting, when processes are queued to
   --  be ended.

   function Take_Ended
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Object_Id;
   --  The next process queued to be ended, or zero.

   procedure Set_Released
     (Id       : Rose.Objects.Capability_Identifier;
      Released : Rose.Capabilities.Capability);
   --  The signal cap to raise when a region is released (#1297).

   procedure Take_Released
     (Id    : Rose.Objects.Capability_Identifier;
      Base  : out Rose.Objects.Object_Id;
      Bound : out Rose.Objects.Object_Id);
   --  A released region that mem hasn't taken, whose slot is then free,
   --  or zeros.

   procedure Hand_Over
     (Id          : Rose.Objects.Capability_Identifier;
      Old_Process : Rose.Objects.Object_Id;
      New_Process : Rose.Objects.Object_Id);
   --  Swap the owners of the two processes' banks, and move every
   --  sub-bank of Old_Process's former bank under New_Process's former
   --  bank, with its charges (ADR 0032, section 6, #863).  The banks
   --  must be siblings; if they aren't, or either is missing, nothing
   --  changes.

   function Parent_Bank
     (Id      : Rose.Objects.Capability_Identifier;
      Process : Rose.Objects.Object_Id)
      return Rose.Capabilities.Capability;
   --  The bank that Process's own bank is a sub-bank of, or the null cap
   --  if it has none, or its bank is the root (#866).

   procedure Get_Usage
     (Id           : in     Rose.Objects.Capability_Identifier;
      Pages        :    out Rose.Words.Word_64;
      Regions      :    out Rose.Words.Word;
      Page_Limit   :    out Rose.Words.Word_64;
      Region_Limit :    out Rose.Words.Word);

   procedure Destroy_Bank
     (Id : Rose.Objects.Capability_Identifier);
   --  Release every region charged to bank Id or below it, mark their
   --  dependents destroyed and raise their signals, and destroy the
   --  banks.  The root bank stays.

   function Owns_Region
     (Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  True if Identifier is that of a region the store has: not one
   --  that has been released, whose slot has another generation now
   --  (#967).

   function Owns_Bank
     (Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  As Owns_Region, for banks.

   function Owns_Dependent
     (Identifier : Rose.Objects.Capability_Identifier)
      return Boolean;
   --  As Owns_Region, for dependents. Their identifiers are above every
   --  region's, since regions and dependents share Release (#1220).

   procedure Get_Range
     (Id    : Rose.Objects.Capability_Identifier;
      Base  : out Rose.Objects.Object_Id;
      Bound : out Rose.Objects.Object_Id);

   procedure Get
     (Id   : in     Rose.Objects.Capability_Identifier;
      Page : in     Rose.Objects.Object_Id;
      Data :    out System.Storage_Elements.Storage_Array);

   procedure Get_Pages
     (Id    : in     Rose.Objects.Capability_Identifier;
      Page  : in     Rose.Objects.Object_Id;
      Count : in     Natural;
      Data  :    out System.Storage_Elements.Storage_Array);
   --  As Count calls of Get, one page after another in Data, with the
   --  pages that are next to each other on a device read in one request
   --  (#1835). Count is at most Max_Get_Pages.

   Max_Get_Pages : constant := 16;
   --  64 KiB, the largest block that Storage.Block_Array reads at once

   procedure Put
     (Id   : in     Rose.Objects.Capability_Identifier;
      Page : in     Rose.Objects.Object_Id;
      Data : in     System.Storage_Elements.Storage_Array);

   function Read_Stream
     (Id      : in Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Create_Subregion
     (Id      : in Rose.Objects.Capability_Identifier;
      Base    : Rose.Objects.Object_Id;
      Bound   : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word)
      return Rose.Capabilities.Capability;

   procedure Release
     (Id : Rose.Objects.Capability_Identifier);
   --  Free the region Id, and its storage if it has its own. The
   --  generated Release handler then removes the region's instance, now
   --  that Region is a Resource (#403); a caller in the store removes it
   --  itself.

   procedure Read
     (Id      : in Rose.Objects.Capability_Identifier;
      Storage : out System.Storage_Elements.Storage_Array;
      Last    : out System.Storage_Elements.Storage_Offset);

   procedure Checkpoint
     (Id          : Rose.Objects.Capability_Identifier;
      Append_Page : Rose.Capabilities.Capability);
   --  Append the region table to the checkpoint log through Append_Page,
   --  in the format of Rose.Checkpoints, then delete Append_Page.

   procedure Committed
     (Id : Rose.Objects.Capability_Identifier);
   --  The log entry that the last Checkpoint appended to is committed
   --  (ADR 0038, section 6).

   procedure Restore_Region
     (Id          : Rose.Objects.Capability_Identifier;
      Index       : Natural;
      Base        : Rose.Objects.Object_Id;
      Bound       : Rose.Objects.Object_Id;
      Root        : Natural);
   --  Recreate a region from a checkpoint.  The backing stores must have
   --  been added again first, in the same order.

   procedure Restore_Table_Page
     (Id    : Rose.Objects.Capability_Identifier;
      Index : Natural;
      Page  : System.Storage_Elements.Storage_Array);
   --  Read back page Index of the tables that Checkpoint appended, after
   --  the regions have been recreated: the blocks of the restored
   --  regions that had space on a device get it back.

   function Find_Region
     (Id    : Rose.Objects.Capability_Identifier;
      Base  : Rose.Objects.Object_Id;
      Bound : Rose.Objects.Object_Id)
      return Rose.Capabilities.Capability;
   --  The cap for the region whose pages are Base .. Bound - 1, or the
   --  null cap if there is none.

   procedure Get_Process_Bank
     (Id          : Rose.Objects.Capability_Identifier;
      Process     : Rose.Objects.Object_Id;
      Bank        : out Rose.Words.Word;
      Parent_Bank : out Rose.Words.Word;
      Pages       : out Rose.Words.Word_64);
   --  Store_Observer.Get_Process_Bank (ADR 0054).

   procedure Get_Store_Usage
     (Id      : Rose.Objects.Capability_Identifier;
      Pages   : out Rose.Words.Word_64;
      Regions : out Rose.Words.Word_64;
      Reads   : out Rose.Words.Word_64;
      Writes  : out Rose.Words.Word_64);
   --  Store_Observer.Get_Store_Usage (ADR 0054).

   function Observer_Token
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Words.Word_64;
   --  Bank Id's Observer_Token (ADR 0054, section 1): made from random
   --  bytes the first time it is asked for, and kept in memory only, so
   --  the store forgets it when the bank goes and when it starts again
   --  at a restore. Zero, which names no bank, if bank Id has gone.

   procedure Find_Token
     (Id    : Rose.Objects.Capability_Identifier;
      Token : Rose.Words.Word_64;
      Bank  : out Rose.Words.Word;
      Root  : out Boolean);
   --  Store_Observer.Find_Token (ADR 0054).

   function Next_Owner
     (Id    : Rose.Objects.Capability_Identifier;
      Scope : Rose.Words.Word;
      After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id;
   --  Store_Observer.Next_Owner (ADR 0054).

   function In_Scope
     (Id      : Rose.Objects.Capability_Identifier;
      Process : Rose.Objects.Object_Id;
      Scope   : Rose.Words.Word)
      return Boolean;
   --  Store_Observer.In_Scope (ADR 0054).

   procedure Start_Growth
     (Heap        : Rose.Capabilities.Capability;
      Heap_Growth : Rose.Capabilities.Capability);
   --  Find where the heap starts through Heap, a cap to mem's
   --  Processes.Heap, and ask mem through Heap_Growth, its
   --  Processes.Heap_Growth, for the signal that grows the heap by a
   --  chunk of slots (#1534). Only at start-up, while mem has no cap to
   --  the store, so that calling mem can't deadlock them. Both caps are
   --  deleted.

   procedure On_Signal
     (Id   : Rose.Objects.Capability_Identifier;
      Bits : Rose.Words.Word_32);
   --  Processes.Signalled: mem has grown the heap, or couldn't.

end Store.Devices;
