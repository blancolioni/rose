with Ada.Streams;

package Rose.Images.QOI is

   --  A decoder for the Quite OK Image format, QOI (ADR 0051, section 3),
   --  with no I/O: the caller gives it the file's bytes, front to back,
   --  and it gives the image back one row at a time. Trellis draws its
   --  background with it, and it is tested on the host.
   --
   --  The format is at https://qoiformat.org/qoi-specification.pdf: a
   --  14-byte header, the pixels in a stream of operations, and an 8-byte
   --  end marker.

   Format_Error : exception;
   --  The bytes aren't a QOI image that this decoder takes. The message
   --  says why.

   Max_Side : constant := 4096;
   --  The widest and tallest image decoded. A larger one is refused before
   --  any of its pixels are read.

   type Pixel is mod 2 ** 32;
   --  Alpha, red, green and blue, from the top byte down: the surface's
   --  XRGB, with alpha in the X byte, so that an image can be drawn over
   --  a colour. A pixel of an image with three channels has alpha 255.

   type Pixel_Row is array (Natural range <>) of Pixel;

   subtype Side is Positive range 1 .. Max_Side;

   type Image_Header is
      record
         Width    : Side;
         Height   : Side;
         Channels : Positive range 3 .. 4;
         Linear   : Boolean;
         --  False: sRGB colours with linear alpha. True: all linear.
      end record;

   generic
      with procedure Read
        (Buffer : out Ada.Streams.Stream_Element_Array;
         Last   : out Ada.Streams.Stream_Element_Offset);
      --  Read the next bytes of the file into Buffer, which starts at 1,
      --  and set Last to the number read, or to 0 at the end of the file.
      --  A generated Read is one (its Last is a count, idle#93, which is
      --  the same in a buffer that starts at 1).

      with procedure Start (Header : Image_Header);
      --  Called once, when the header has been read and checked, before
      --  any row.

      with procedure Put_Row
        (Y   : Natural;
         Row : Pixel_Row);
      --  Called once for each row, from the top (Y = 0) down. Row'First is
      --  0 and Row'Last is Width - 1.

   procedure Decode;
   --  Read the image's header, its pixels and its end marker, calling
   --  Start and then Put_Row for each row. Bytes after the end marker
   --  aren't read.
   --
   --  Raises Format_Error if the header doesn't start with "qoif", if the
   --  width or height is 0 or more than Max_Side, if the channels aren't 3
   --  or 4, if the colour space isn't 0 or 1, if a run of pixels goes past
   --  the last pixel, if the bytes end early, or if the end marker isn't
   --  there. When Decode raises after a row has been put, the rows put
   --  are a part of the image, and the rest are missing.

end Rose.Images.QOI;
