with System.Storage_Elements;

with Rose.Invocation;
with Rose.System_Calls;

package body Screen.Framebuffer is

   use Rose.Words;
   use System.Storage_Elements;

   Window_Address : constant := 16#E000_0000#;
   --  Where the framebuffer is mapped: the start of the device window.

   Tag : Storage_Array (0 .. 39);
   --  The framebuffer tag, up to the end of its colour information.

   Base          : Word := 0;
   --  The framebuffer's physical address.

   Screen_Width  : Word := 0;
   Screen_Height : Word := 0;
   Pitch         : Word := 0;
   --  The bytes from the start of one row of the framebuffer to the next.

   type Field is
      record
         Shift : Word_32;
         Bits  : Word_32;
      end record;
   --  Where a colour is in a framebuffer pixel, and how many bits it has.

   Red, Green, Blue : Field := (0, 8);

   Range_Pages : Word := 0;
   --  The pages in the framebuffer's range, which the kernel gives when
   --  it is mapped: as many as a mode can have (#1587).

   Native : Boolean := True;
   --  True if the framebuffer's pixels are XRGB, like the buffer's, so
   --  that a row can be copied as it is.

   Shown : Boolean := False;
   --  True if the framebuffer is mapped, and is the one that Initialize
   --  found. Copy draws nothing while it is False.

   type Pixel_Array is array (Word range <>) of Word_32;

   function Convert (Pixel : Word_32) return Word_32;
   --  Pixel, which is XRGB, in the framebuffer's format.

   function Get_Word (Offset : Storage_Offset) return Word_32;
   --  The little-endian word at Offset in Tag

   function Get_Field (Offset : Storage_Offset) return Field
   is ((Word_32 (Tag (Offset)), Word_32 (Tag (Offset + 1))));
   --  A colour's position and size, at Offset in Tag

   function Bad (Item : Field) return Boolean
   is (Item.Bits = 0 or else Item.Bits > 8
       or else Item.Shift + Item.Bits > 32);
   --  True if a colour can't be converted to

   function Pages_Needed return Word
   is ((Word (Get_Word (8) mod 4096)
        + Word (Get_Word (16)) * Word (Get_Word (24)) + 4095)
       / 4096);
   --  The pages that the framebuffer in Tag covers

   procedure Map (Success : out Boolean);
   --  Map the pages that the framebuffer in Tag needs, and set Success to
   --  False if the kernel refuses. Set Range_Pages.

   procedure Take_Geometry;
   --  Take the framebuffer's address, geometry and pixel format from Tag.

   procedure Read_Tag (Usable : out Boolean);
   --  Read this boot's framebuffer tag into Tag. Usable is False if there
   --  is no framebuffer the driver can use: none, or one whose pixels
   --  aren't 32-bit RGB (ADR 0022).

   -------------
   -- Convert --
   -------------

   function Convert (Pixel : Word_32) return Word_32 is

      function Place (Value : Word_32; Item : Field) return Word_32
      is (Value / 2 ** Natural (8 - Item.Bits) * 2 ** Natural (Item.Shift));

   begin
      return Place (Pixel / 2 ** 16 mod 256, Red)
        or Place (Pixel / 2 ** 8 mod 256, Green)
        or Place (Pixel mod 256, Blue);
   end Convert;

   ----------
   -- Copy --
   ----------

   procedure Copy
     (Buffer  : System.Address;
      X, Y    : Rose.Words.Word;
      Columns : Rose.Words.Word;
      Rows    : Rose.Words.Word)
   is
   begin
      if not Shown or else Columns = 0 or else Rows = 0 then
         return;
      end if;

      for Row in Y .. Y + Rows - 1 loop
         declare
            Source : Pixel_Array (1 .. Columns)
              with Import,
                   Address =>
                     Buffer
                     + Storage_Offset ((Row * Screen_Width + X) * 4);
            Target : Pixel_Array (1 .. Columns)
              with Import,
                   Address =>
                     To_Address
                       (Window_Address
                        + Integer_Address (Row * Pitch + X * 4));
         begin
            if Native then
               Target := Source;
            else
               for I in Source'Range loop
                  Target (I) := Convert (Source (I));
               end loop;
            end if;
         end;
      end loop;
   end Copy;

   --------------
   -- Get_Word --
   --------------

   function Get_Word (Offset : Storage_Offset) return Word_32 is
      Result : Word_32 := 0;
   begin
      for I in reverse Offset .. Offset + 3 loop
         Result := Result * 256 + Word_32 (Tag (I));
      end loop;
      return Result;
   end Get_Word;

   ------------
   -- Height --
   ------------

   function Height return Rose.Words.Word is (Screen_Height);

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Success : out Boolean) is
   begin
      Read_Tag (Success);
      if not Success then
         return;
      end if;

      Map (Success);
      if not Success then
         return;
      end if;

      Take_Geometry;
      Shown := True;
   end Initialize;

   ---------
   -- Map --
   ---------

   procedure Map (Success : out Boolean) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Framebuffer_Cap);
      Rose.System_Calls.Send_Word (Params, Word'(Window_Address));
      Rose.System_Calls.Send_Word (Params, Pages_Needed);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Success := not Params.Control.Flags (Rose.Invocation.Error);
      if Success
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
      then
         Range_Pages := Params.Data (0);
      end if;
   end Map;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Word'Read (Stream, Base);
      Word'Read (Stream, Pitch);
      Word'Read (Stream, Screen_Width);
      Word'Read (Stream, Screen_Height);
      Word'Read (Stream, Range_Pages);
      Word_32'Read (Stream, Red.Shift);
      Word_32'Read (Stream, Red.Bits);
      Word_32'Read (Stream, Green.Shift);
      Word_32'Read (Stream, Green.Bits);
      Word_32'Read (Stream, Blue.Shift);
      Word_32'Read (Stream, Blue.Bits);
      Native := Red = (16, 8) and then Green = (8, 8) and then Blue = (0, 8);

      --  Not mapped in this version yet: Restore maps it.

      Shown := False;
   end Read_State;

   --------------
   -- Read_Tag --
   --------------

   procedure Read_Tag (Usable : out Boolean) is
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Word := 0;
   begin
      Rose.System_Calls.Initialize_Send (Params, Geometry_Cap);
      Rose.System_Calls.Send_Buffer
        (Params, Tag'Length, Tag'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
      then
         Size := Params.Data (0);
      end if;

      --  The tag: the address as 64 bits at 8, the pitch at 16, the width
      --  at 20, the height at 24, the bits per pixel at 28 and the type at
      --  29, which is 1 for RGB. Then, for RGB, each colour's position and
      --  size, from 32.

      Usable := Size >= 38
        and then Tag (28) = 32
        and then Tag (29) = 1
        and then Get_Word (12) = 0
        and then Get_Word (20) /= 0
        and then Get_Word (24) /= 0
        and then Get_Word (16) >= Get_Word (20) * 4
        and then not Bad (Get_Field (32))
        and then not Bad (Get_Field (34))
        and then not Bad (Get_Field (36));
   end Read_Tag;

   -------------
   -- Restore --
   -------------

   procedure Restore
     (May_Resize : Boolean;
      Resized    : out Boolean)
   is
      Usable : Boolean;
   begin
      Read_Tag (Usable);
      Resized := Usable
        and then (Word (Get_Word (20)) /= Screen_Width
                  or else Word (Get_Word (24)) /= Screen_Height);

      --  The same address, so that it is in the range, and a mode that
      --  the range has room for. A range from before #1587 has only the
      --  pages of the mode it was granted in.

      Shown := Usable
        and then Word (Get_Word (8)) = Base
        and then Pages_Needed <= Range_Pages
        and then (May_Resize or else not Resized);

      if Shown then
         Map (Shown);
      end if;

      if Shown then
         Take_Geometry;
      else
         Resized := False;
      end if;
   end Restore;

   -------------------
   -- Take_Geometry --
   -------------------

   procedure Take_Geometry is
   begin
      Red := Get_Field (32);
      Green := Get_Field (34);
      Blue := Get_Field (36);
      Native := Red = (16, 8) and then Green = (8, 8) and then Blue = (0, 8);
      Base := Word (Get_Word (8));
      Pitch := Word (Get_Word (16));
      Screen_Width := Word (Get_Word (20));
      Screen_Height := Word (Get_Word (24));
   end Take_Geometry;

   -----------
   -- Width --
   -----------

   function Width return Rose.Words.Word is (Screen_Width);

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Word'Write (Stream, Base);
      Word'Write (Stream, Pitch);
      Word'Write (Stream, Screen_Width);
      Word'Write (Stream, Screen_Height);
      Word'Write (Stream, Range_Pages);
      Word_32'Write (Stream, Red.Shift);
      Word_32'Write (Stream, Red.Bits);
      Word_32'Write (Stream, Green.Shift);
      Word_32'Write (Stream, Green.Bits);
      Word_32'Write (Stream, Blue.Shift);
      Word_32'Write (Stream, Blue.Bits);
   end Write_State;

end Screen.Framebuffer;
