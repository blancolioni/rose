with Rose.Init_Capabilities;

package Rose.Kernel.Capabilities.Physical_Memory is

   Reserve_Device_Memory : constant Rose.Objects.Endpoint_Index := 1;
   Get_Region_Count      : constant Rose.Objects.Endpoint_Index := 2;
   Get_Region            : constant Rose.Objects.Endpoint_Index := 3;

   Device_Page           : constant Rose.Objects.Endpoint_Index :=
                             Rose.Init_Capabilities.Device_Page_Endpoint;
   --  Only init's Device_Pages_Cap has this endpoint
   --  (Rose.Init_Capabilities).  It replies with a cap that maps the
   --  physical page in data word 0 at the same address, unless the page
   --  is RAM.

   Device_Range          : constant Rose.Objects.Endpoint_Index :=
                             Rose.Init_Capabilities.Device_Range_Endpoint;
   --  Only init's Device_Ranges_Cap has this endpoint.  Data words 0 and
   --  1 are the first physical page and the number of pages.  It replies
   --  with a cap that maps them together in the device window (#582),
   --  unless a page is RAM.  Data word 2, if it is sent, holds flags:
   --  Rose.Init_Capabilities.Device_Range_Uncached makes the cap map the
   --  pages uncached (#1776).

   Device_Identity_Range : constant Rose.Objects.Endpoint_Index :=
                             Rose.Init_Capabilities
                               .Device_Identity_Range_Endpoint;
   --  Only init's Device_Identity_Ranges_Cap has this endpoint.  As
   --  Device_Range, but every page must be below
   --  Pages.Identity_Range_Bound, and the cap maps the range at its own
   --  addresses (#291).

   Install_Image         : constant Rose.Objects.Endpoint_Index :=
                             Rose.Init_Capabilities.Install_Image_Endpoint;
   --  Only init's Install_Image_Cap has this endpoint. It replies with
   --  the number of pages in the install image in data word 0, and if
   --  there is one, with a Pages.Map_Image_Range cap for it (#1773).

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

end Rose.Kernel.Capabilities.Physical_Memory;
