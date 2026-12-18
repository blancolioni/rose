with System;

with Ada.Streams;

with Rose.Words;

package Screen.Framebuffer is

   --  The framebuffer that the boot loader set up, mapped at the start of
   --  the device window.

   procedure Initialize (Success : out Boolean);
   --  Read the framebuffer's geometry from the boot loader's tag, and map
   --  it. Success is False if there is no framebuffer the driver can use:
   --  none, or one whose pixels aren't 32-bit RGB (ADR 0022).

   function Width return Rose.Words.Word;
   function Height return Rose.Words.Word;
   --  The screen's size in pixels, or zero if Initialize failed.

   procedure Restore
     (May_Resize : Boolean;
      Resized    : out Boolean);
   --  After a restore, map the framebuffer again if this boot has one at
   --  the address that Initialize found: device pages are not in a
   --  checkpoint (ADR 0022, section 6). It can be in another mode, if
   --  May_Resize is True and the framebuffer's range has room for it
   --  (#1587): Resized is then True if Width or Height changed, and the
   --  caller has to replace its buffer before it calls Copy. If there is
   --  no framebuffer the driver can use, as when the install media's
   --  update entry keeps text mode (#1092), Copy draws nothing, and the
   --  next boot that has it draws the whole screen again.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  The framebuffer that Initialize or Restore last took: its address,
   --  geometry, pixel format and range, for a new version (#1094).

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  Take the framebuffer that Write_State wrote, in place of
   --  Initialize, without mapping it: the new version then calls Restore,
   --  which maps it if this boot has it, as after a restore.

   procedure Copy
     (Buffer  : System.Address;
      X, Y    : Rose.Words.Word;
      Columns : Rose.Words.Word;
      Rows    : Rose.Words.Word);
   --  Copy Columns by Rows pixels at X, Y from Buffer, which holds the
   --  whole screen as 32-bit XRGB pixels with no padding between rows, to
   --  the framebuffer, converting them to its format. The rectangle must
   --  be on the screen. Nothing is drawn if Initialize failed, or if
   --  Restore didn't find the framebuffer.

end Screen.Framebuffer;
