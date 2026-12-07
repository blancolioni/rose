package body Rose.Kernel.Cap_Slots
  with SPARK_Mode => Off
is

   ----------
   -- Read --
   ----------

   function Read
     (Page : System.Address;
      Slot : Slot_Index)
      return Rose.Capabilities.Layout.Capability_Layout
   is
      Contents : Capability_Page
        with Import, Address => Page;
   begin
      return Contents.Slots (Slot);
   end Read;

   -----------------
   -- Read_Active --
   -----------------

   function Read_Active
     (Page : System.Address;
      Slot : Slot_Index)
      return Boolean
   is
      Contents : Capability_Page
        with Import, Address => Page;
   begin
      return Contents.Active (Slot);
   end Read_Active;

   -----------
   -- Write --
   -----------

   procedure Write
     (Page   : System.Address;
      Slot   : Slot_Index;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
   is
      Contents : Capability_Page
        with Import, Address => Page;
   begin
      Contents.Slots (Slot) := Layout;
   end Write;

   ------------------
   -- Write_Active --
   ------------------

   procedure Write_Active
     (Page   : System.Address;
      Slot   : Slot_Index;
      Active : Boolean)
   is
      Contents : Capability_Page
        with Import, Address => Page;
   begin
      Contents.Active (Slot) := Active;
   end Write_Active;

end Rose.Kernel.Cap_Slots;
