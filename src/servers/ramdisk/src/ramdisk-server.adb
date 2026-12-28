with System.Storage_Elements;

with Rose.Console_IO;
with Rose.Invocation;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Storage.Block_Array.Server;

with Rose.Server;
with Rose.System_Calls.Client;

package body Ramdisk.Server is

   use Rose.Interfaces.Storage.Block_Array;
   use Rose.Words;
   use type Rose.Capabilities.Capability;

   Block_Bytes     : constant := 2048;
   Page_Bytes      : constant := 4096;
   Blocks_Per_Page : constant := Page_Bytes / Block_Bytes;

   Window_Address  : constant := 16#E000_0000#;
   Window_Pages    : constant := 4096;
   --  The image is mapped a window at a time, 16 MB at the start of the
   --  device window: it can be bigger than the device window, and each
   --  page of a mapped range needs a page table entry. Windows start at
   --  multiples of Window_Pages, so a read crosses at most one boundary
   --  for every 16 MB it reads.

   Image_Pages     : Word := 0;
   Window_First    : Word := 0;
   Window_Mapped   : Word := 0;
   --  The image's pages Window_First .. Window_First + Window_Mapped - 1
   --  are mapped at Window_Address. None are while Window_Mapped is 0.

   Ramdisk_Server  : Rose.Server.Server_Context;

   Invocation_Buffer : System.Storage_Elements.Storage_Array
     (1 .. 65536)
     with Alignment => 4096;

   function Image_Blocks return Block_Address_Type
   is (Block_Address_Type (Image_Pages) * Blocks_Per_Page);

   function Map_Window (First : Word) return Boolean;
   --  Map the window that starts at the image's page First, and return
   --  True, or report why it can't, and return False.

   procedure Get_Parameters
     (Id          : in     Rose.Objects.Capability_Identifier;
      Block_Count :    out Block_Address_Type;
      Block_Size  :    out Block_Size_Type);

   procedure Read_Blocks
     (Id     : in     Rose.Objects.Capability_Identifier;
      Start  : in     Block_Address_Type;
      Count  : in     Natural;
      Blocks :    out System.Storage_Elements.Storage_Array);

   procedure Write_Blocks
     (Id     : in     Rose.Objects.Capability_Identifier;
      Start  : in     Block_Address_Type;
      Count  : in     Natural;
      Blocks : in     System.Storage_Elements.Storage_Array);

   procedure Flush
     (Id : in Rose.Objects.Capability_Identifier);

   procedure Report_Out_Of_Range
     (Start : Block_Address_Type;
      Count : Natural);

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is

      function Get_Cap (Index : Positive) return Rose.Capabilities.Capability
      is (Rose.System_Calls.Client.Get_Capability
          (Get_Cap_From_Set, (1 => Rose.Words.Word (Index))));

   begin
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Length);
      for Element of Invocation_Buffer loop
         Element := 0;
      end loop;

      Console_Cap := Get_Cap (1);
      Image_Cap := Get_Cap (2);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Rose.Console_IO.Open (Console_Cap);

      if Image_Cap /= Rose.Capabilities.Null_Capability then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Image_Cap);
            Rose.System_Calls.Receive_Words (Params, 1);
            Rose.System_Calls.Invoke_Capability (Params);
            if Params.Control.Flags (Rose.Invocation.Error) then
               Rose.Console_IO.Put_Line
                 ("ramdisk: the kernel refused the image's size");
            else
               Image_Pages := Params.Data (0);
            end if;
         end;

         Rose.Console_IO.Put ("ramdisk: install image of ");
         Rose.Console_IO.Put (Natural (Image_Pages / 256));
         Rose.Console_IO.Put_Line ("M");
      end if;

      Rose.Interfaces.Storage.Block_Array.Server.Create_Server
        (Server_Context => Ramdisk_Server,
         Get_Parameters => Get_Parameters'Access,
         Read_Blocks    => Read_Blocks'Access,
         Write_Blocks   => Write_Blocks'Access,
         Flush          => Flush'Access);
   end Create_Server;

   -----------
   -- Flush --
   -----------

   procedure Flush
     (Id : in Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
   begin
      null;
   end Flush;

   --------------------
   -- Get_Parameters --
   --------------------

   procedure Get_Parameters
     (Id          : in     Rose.Objects.Capability_Identifier;
      Block_Count :    out Block_Address_Type;
      Block_Size  :    out Block_Size_Type)
   is
      pragma Unreferenced (Id);
   begin
      Block_Count := Image_Blocks;
      Block_Size := Block_Bytes;
   end Get_Parameters;

   ----------------
   -- Map_Window --
   ----------------

   function Map_Window (First : Word) return Boolean is
      Count  : constant Word := Word'Min (Window_Pages, Image_Pages - First);
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Window_Mapped := 0;
      Rose.System_Calls.Initialize_Send (Params, Image_Cap);
      Rose.System_Calls.Send_Word (Params, Word'(Window_Address));
      Rose.System_Calls.Send_Word (Params, First);
      Rose.System_Calls.Send_Word (Params, Count);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         Rose.Console_IO.Put ("ramdisk: cannot map the image from page ");
         Rose.Console_IO.Put (Natural (First));
         Rose.Console_IO.New_Line;
         return False;
      end if;
      Window_First := First;
      Window_Mapped := Count;
      return True;
   end Map_Window;

   -----------------
   -- Read_Blocks --
   -----------------

   procedure Read_Blocks
     (Id     : in     Rose.Objects.Capability_Identifier;
      Start  : in     Block_Address_Type;
      Count  : in     Natural;
      Blocks :    out System.Storage_Elements.Storage_Array)
   is
      pragma Unreferenced (Id);
      use System.Storage_Elements;
      Offset    : Word;
      Next      : Storage_Offset := Blocks'First;
      Remaining : Storage_Count;
   begin
      if Start > Image_Blocks
        or else Block_Address_Type (Count) > Image_Blocks - Start
        or else Blocks'Length /= Storage_Count (Count) * Block_Bytes
      then
         Report_Out_Of_Range (Start, Count);
         Blocks := (others => 0);
         return;
      end if;

      --  The image is less than 4 GB, which GRUB has loaded below 4 GB,
      --  so a byte offset in it fits a word, and the divisions are by
      --  powers of two: this boot module has no run time for 64-bit
      --  division.

      Offset := Word (Start) * Block_Bytes;
      Remaining := Blocks'Length;

      while Remaining > 0 loop
         declare
            Page : constant Word := Offset / Page_Bytes;
         begin
            if (Window_Mapped = 0
                or else Page < Window_First
                or else Page - Window_First >= Window_Mapped)
              and then not Map_Window (Page / Window_Pages * Window_Pages)
            then
               Blocks (Next .. Blocks'Last) := (others => 0);
               return;
            end if;
         end;

         declare
            In_Window : constant Word :=
                          Offset - Window_First * Page_Bytes;
            Length    : constant Storage_Count :=
                          Storage_Count'Min
                            (Remaining,
                             Storage_Count
                               (Window_Mapped * Page_Bytes - In_Window));
            Source    : constant Storage_Array (1 .. Length)
              with Import,
                   Address => To_Address
                     (Integer_Address (Window_Address + In_Window));
         begin
            Blocks (Next .. Next + Length - 1) := Source;
            Next := Next + Length;
            Remaining := Remaining - Length;
            Offset := Offset + Word (Length);
         end;
      end loop;
   end Read_Blocks;

   -------------------------
   -- Report_Out_Of_Range --
   -------------------------

   procedure Report_Out_Of_Range
     (Start : Block_Address_Type;
      Count : Natural)
   is
   begin
      Rose.Console_IO.Put ("ramdisk: read outside the image: block ");
      Rose.Console_IO.Put (Rose.Words.Word_64 (Start));
      Rose.Console_IO.Put (" count ");
      Rose.Console_IO.Put (Count);
      Rose.Console_IO.Put (" of ");
      Rose.Console_IO.Put (Rose.Words.Word_64 (Image_Blocks));
      Rose.Console_IO.New_Line;
   end Report_Out_Of_Range;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Ramdisk_Server);
   end Start_Server;

   ------------------
   -- Write_Blocks --
   ------------------

   procedure Write_Blocks
     (Id     : in     Rose.Objects.Capability_Identifier;
      Start  : in     Block_Address_Type;
      Count  : in     Natural;
      Blocks : in     System.Storage_Elements.Storage_Array)
   is
      pragma Unreferenced (Id, Start, Count, Blocks);
   begin
      --  A boot module can't raise an exception for its caller
      --  (No_Exception_Propagation), so the write is refused here.
      Rose.Console_IO.Put_Line ("ramdisk: the install image is read-only");
   end Write_Blocks;

end Ramdisk.Server;
