package body Z_Machine.Snapshots is

   use Z_Machine.Memory;

   -------------
   -- Restore --
   -------------

   procedure Restore
     (Item  : Snapshot;
      Story : in out Story_Memory;
      Stack : out Z_Machine.Stacks.Call_Stack;
      PC    : out Address)
   is
   begin
      Set_Dynamic (Story, Item.Dynamic.all);
      Stack := Item.Stack.all;
      PC := Item.PC;
   end Restore;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item  : in out Snapshot;
      Story : Story_Memory;
      Stack : Z_Machine.Stacks.Call_Stack;
      PC    : Address)
   is
   begin
      if Item.Dynamic = null then
         Item.Dynamic := new Byte_Array (0 .. Static_Base (Story) - 1);
         Item.Stack := new Z_Machine.Stacks.Call_Stack;
      end if;
      Copy_Dynamic (Story, Item.Dynamic.all);
      Item.Stack.all := Stack;
      Item.PC := PC;
   end Take;

end Z_Machine.Snapshots;
