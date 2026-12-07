with System;

with Rose.Addresses;
with Rose.Capabilities;
with Rose.Capabilities.Layout;

package Rose.Kernel.Cap_Slots
  with SPARK_Mode,
       Abstract_State => Slot_Memory,
       Initializes    => Slot_Memory
is

   pragma Assertion_Policy (Ignore);
   --  The contracts are proved (make prove), not executed.

   --  The places where the capability tables (Rose.Kernel.Cap_Tables)
   --  touch memory through an address (ADR 0023).  A capability page is a
   --  page of the kernel heap, with a slot for the layout of each of its
   --  capabilities, and a bit for each that says whether it is in use
   --  (#1465).  Both are read and written here and nowhere else.  These
   --  subprograms are not in SPARK, and are a few lines each, so what the
   --  tables are proved from is what they say: a slot reads as the layout
   --  last written to it, and a bit as the value last written to it, and
   --  writing either changes nothing else.

   use type System.Address;
   use type Rose.Capabilities.Capability;
   use type Rose.Capabilities.Layout.Capability_Layout;

   Active_Bytes : constant := 64;
   --  The end of a page, which holds its active bits.

   Capabilities_Per_Page : constant :=
                   (Rose.Addresses.Physical_Page_Bytes - Active_Bytes)
                 / Rose.Capabilities.Layout.Capability_Layout_Bytes;

   subtype Slot_Index is
     Rose.Capabilities.Capability range 1 .. Capabilities_Per_Page;

   type Layout_Array is
     array (Slot_Index) of Rose.Capabilities.Layout.Capability_Layout
       with Pack;

   type Active_Array is array (Slot_Index) of Boolean
     with Pack;

   Active_Offset : constant :=
                     Capabilities_Per_Page
                       * Rose.Capabilities.Layout.Capability_Layout_Bytes;

   pragma Warnings
     (Off, "*bits of ""Capability_Page"" unused",
      Reason => "the active bits take 252 of the last 512");

   type Capability_Page is
      record
         Slots  : Layout_Array;
         Active : Active_Array;
      end record
     with Size => Rose.Addresses.Physical_Page_Bits;

   for Capability_Page use
      record
         Slots  at 0 range 0 .. Active_Offset * 8 - 1;
         Active at Active_Offset range 0 .. Capabilities_Per_Page - 1;
      end record;
   --  A page of zeros has every capability out of use, with the empty
   --  layout.

   pragma Warnings
     (On, "*bits of ""Capability_Page"" unused");

   --  What the memory holds, which only the proof sees.

   type Memory_Image is private;

   function Image return Memory_Image
   with Ghost,
        Import,
        Global => (Input => Slot_Memory);

   function Value
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index)
      return Rose.Capabilities.Layout.Capability_Layout
   with Ghost,
        Import,
        Global => null;
   --  The layout in a slot.

   function Active_Value
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index)
      return Boolean
   with Ghost,
        Import,
        Global => null;
   --  The active bit of a slot.

   function Updated
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
      return Memory_Image
   with Ghost,
        Import,
        Global => null;
   --  Memory with Layout written to a slot.

   function Updated_Active
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index;
      Active : Boolean)
      return Memory_Image
   with Ghost,
        Import,
        Global => null;
   --  Memory with Active written to the bit of a slot.

   procedure Lemma_Updated_Slot
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Post   => Value (Updated (Memory, Page, Slot, Layout), Page, Slot)
                  = Layout;

   procedure Lemma_Updated_Other
     (Memory     : Memory_Image;
      Page       : System.Address;
      Slot       : Slot_Index;
      Layout     : Rose.Capabilities.Layout.Capability_Layout;
      Other_Page : System.Address;
      Other_Slot : Slot_Index)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Pre    => Other_Page /= Page or else Other_Slot /= Slot,
        Post   => Value (Updated (Memory, Page, Slot, Layout),
                         Other_Page, Other_Slot)
                  = Value (Memory, Other_Page, Other_Slot);

   procedure Lemma_Updated_Keeps_Active
     (Memory     : Memory_Image;
      Page       : System.Address;
      Slot       : Slot_Index;
      Layout     : Rose.Capabilities.Layout.Capability_Layout;
      Other_Page : System.Address;
      Other_Slot : Slot_Index)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Post   => Active_Value (Updated (Memory, Page, Slot, Layout),
                                Other_Page, Other_Slot)
                  = Active_Value (Memory, Other_Page, Other_Slot);
   --  Writing a layout changes no active bit.

   procedure Lemma_Active_Slot
     (Memory : Memory_Image;
      Page   : System.Address;
      Slot   : Slot_Index;
      Active : Boolean)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Post   => Active_Value
                    (Updated_Active (Memory, Page, Slot, Active),
                     Page, Slot)
                  = Active;

   procedure Lemma_Active_Other
     (Memory     : Memory_Image;
      Page       : System.Address;
      Slot       : Slot_Index;
      Active     : Boolean;
      Other_Page : System.Address;
      Other_Slot : Slot_Index)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Pre    => Other_Page /= Page or else Other_Slot /= Slot,
        Post   => Active_Value
                    (Updated_Active (Memory, Page, Slot, Active),
                     Other_Page, Other_Slot)
                  = Active_Value (Memory, Other_Page, Other_Slot);

   procedure Lemma_Active_Keeps_Layout
     (Memory     : Memory_Image;
      Page       : System.Address;
      Slot       : Slot_Index;
      Active     : Boolean;
      Other_Page : System.Address;
      Other_Slot : Slot_Index)
   with Ghost,
        Import,
        Global => null,
        Always_Terminates,
        Post   => Value (Updated_Active (Memory, Page, Slot, Active),
                         Other_Page, Other_Slot)
                  = Value (Memory, Other_Page, Other_Slot);
   --  Writing an active bit changes no layout.

   function Read
     (Page : System.Address;
      Slot : Slot_Index)
      return Rose.Capabilities.Layout.Capability_Layout
   with Global => (Input => Slot_Memory),
        Pre    => Page /= System.Null_Address,
        Post   => Read'Result = Value (Image, Page, Slot);

   procedure Write
     (Page   : System.Address;
      Slot   : Slot_Index;
      Layout : Rose.Capabilities.Layout.Capability_Layout)
   with Global => (In_Out => Slot_Memory),
        Pre    => Page /= System.Null_Address,
        Post   => Image = Updated (Image'Old, Page, Slot, Layout);

   function Read_Active
     (Page : System.Address;
      Slot : Slot_Index)
      return Boolean
   with Global => (Input => Slot_Memory),
        Pre    => Page /= System.Null_Address,
        Post   => Read_Active'Result = Active_Value (Image, Page, Slot);

   procedure Write_Active
     (Page   : System.Address;
      Slot   : Slot_Index;
      Active : Boolean)
   with Global => (In_Out => Slot_Memory),
        Pre    => Page /= System.Null_Address,
        Post   => Image = Updated_Active (Image'Old, Page, Slot, Active);

private

   type Memory_Image is new Natural;

end Rose.Kernel.Cap_Slots;
