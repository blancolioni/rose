with Rose.Words;

package Rose.Kernel.Capabilities.Pages is

   use type Rose.Objects.Object_Id;

   Identity_Map_Page  : constant Rose.Objects.Endpoint_Index := 1;

   Map_Device_Range   : constant Rose.Objects.Endpoint_Index := 2;
   --  A range of device pages (#582).  Data word 0 is a page-aligned
   --  address in the device window (Device_Window_Base ..
   --  Device_Window_Bound), and the range is mapped there, writable and
   --  not executable, if it fits.  Data word 1, if it is sent, is how
   --  many of the range's pages to map, from its start; otherwise the
   --  whole range is.  A page that is RAM is refused.  The reply's data
   --  word 0 is the number of pages in the range, so that its holder
   --  knows how much it can map (#1587).

   Map_Uncached_Device_Range : constant Rose.Objects.Endpoint_Index := 4;
   --  As Map_Device_Range, but the pages are mapped uncached: a PCI
   --  device's memory BAR, whose registers must be read and written
   --  where they are, every time (#1776). The cap keeps the endpoint
   --  through a checkpoint, so the range is mapped uncached again when
   --  its holder maps it after a restore.

   Identity_Map_Range : constant Rose.Objects.Endpoint_Index := 3;
   --  A range of device pages in the first megabyte (#291), mapped at
   --  their own addresses, writable and not executable, so that the
   --  holder can give their addresses to a device for DMA.  A page that
   --  is RAM is refused.

   Map_Image_Range : constant Rose.Objects.Endpoint_Index := 5;
   --  A window of the install image (Rose.Kernel.Modules,
   --  Install_Image_Name; #1773). Data words 0, 1 and 2 are a page-aligned
   --  address in the device window, the first page to map, counting from
   --  the image's first, and the number of pages. They are mapped there
   --  read-only and not executable, cached, replacing whatever was mapped
   --  at those addresses. The reply's data word 0 is the number of pages
   --  in the image, which is all that a call with no words gets.

   Identity_Range_Bound : constant := 16#100#;
   --  The first page that an identity range can't reach: one megabyte.

   Max_Device_Range_Pages : constant :=
                              (Device_Window_Bound - Device_Window_Base)
                              / Physical_Page_Bytes;

   function Device_Range_Payload
     (First_Page : Physical_Page_Address;
      Page_Count : Rose.Words.Word)
      return Rose.Objects.Object_Id
   is (Rose.Objects.Page_Object_Id'First
       + Rose.Objects.Object_Id (First_Page)
       + Rose.Objects.Object_Id (Page_Count) * 2 ** 32);
   --  The payload of a Map_Device_Range cap: the first page in the low
   --  32 bits, and the page count above it.

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

end Rose.Kernel.Capabilities.Pages;
