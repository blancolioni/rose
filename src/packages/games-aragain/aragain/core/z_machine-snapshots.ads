with Z_Machine.Memory;
with Z_Machine.Stacks;

package Z_Machine.Snapshots is

   --  The state that save keeps and restore goes back to: dynamic memory,
   --  the stacks and the program counter (standard, section 5.8). A
   --  snapshot lives in the process. On Rose the process persists, so
   --  a snapshot survives a reboot like the rest of the game, and there
   --  are no save files.

   type Snapshot is limited private;

   function Is_Taken (Item : Snapshot) return Boolean;

   procedure Take
     (Item  : in out Snapshot;
      Story : Z_Machine.Memory.Story_Memory;
      Stack : Z_Machine.Stacks.Call_Stack;
      PC    : Address);
   --  Keep the state in Item, replacing what it had.

   procedure Restore
     (Item  : Snapshot;
      Story : in out Z_Machine.Memory.Story_Memory;
      Stack : out Z_Machine.Stacks.Call_Stack;
      PC    : out Address)
     with Pre => Is_Taken (Item);
   --  Go back to the state in Item.

private

   type Byte_Array_Access is access Byte_Array;
   type Stack_Access is access Z_Machine.Stacks.Call_Stack;

   type Snapshot is limited record
      Dynamic : Byte_Array_Access;
      Stack   : Stack_Access;
      PC      : Address := 0;
   end record;

   function Is_Taken (Item : Snapshot) return Boolean
   is (Item.Dynamic /= null);

end Z_Machine.Snapshots;
