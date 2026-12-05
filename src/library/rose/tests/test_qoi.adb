with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Rose.Images.QOI;                  use Rose.Images.QOI;

procedure Test_QOI is

   --  The tests of Rose.Images.QOI (#705): small images written by hand
   --  from the specification, one for each operation, read a byte at a
   --  time and in larger pieces; headers and streams that are refused;
   --  and, with two arguments, a whole image, a QOI file whose pixels are
   --  in the second file, four bytes each, alpha first, as
   --  scripts/png-to-qoi.py --pixels writes them.

   use Ada.Streams;

   Failures : Natural := 0;

   type Pixel_Array is array (Natural range <>) of Pixel;

   Max_Test_Pixels : constant := 16;

   Image  : Stream_Element_Array (1 .. 64);
   Length : Stream_Element_Offset;
   --  The bytes of a test image are Image (1 .. Length).

   Chunk  : Stream_Element_Offset := 1;
   --  The most bytes that a read of the test image gives.

   Read_To : Stream_Element_Offset;
   --  The bytes of the image read so far are Image (1 .. Read_To).

   Got        : Pixel_Array (0 .. Max_Test_Pixels - 1);
   Got_Width  : Natural;
   Got_Height : Natural;
   Rows_Put   : Natural;
   In_Order   : Boolean;

   procedure Check
     (Description : String;
      Passed      : Boolean);

   procedure Decodes
     (Description : String;
      Bytes       : Stream_Element_Array;
      Width       : Positive;
      Expected    : Pixel_Array);
   --  Check that Bytes, the image's operations, after a header of Width
   --  by Expected'Length / Width with four channels and before an end
   --  marker, decode to Expected, with each chunk size.

   procedure Refuses
     (Description : String;
      Bytes       : Stream_Element_Array);
   --  Check that Bytes, a whole image, raise Format_Error.

   procedure Rewind;
   --  Start reading the test image again, with no rows put.

   procedure Set_Image (Bytes : Stream_Element_Array);

   procedure Start_Test (Header : Image_Header);

   procedure Put_Test_Row
     (Y   : Natural;
      Row : Pixel_Row);

   procedure Read_Test
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   procedure Decode_Test is
     new Decode (Read_Test, Start_Test, Put_Test_Row);

   function Header
     (Width, Height : Natural;
      Channels      : Stream_Element := 4;
      Space         : Stream_Element := 0)
      return Stream_Element_Array;

   function Word (Value : Natural) return Stream_Element_Array;
   --  Value in four bytes, most significant first.

   End_Marker : constant Stream_Element_Array (1 .. 8) :=
     (0, 0, 0, 0, 0, 0, 0, 1);
   --  The test images' parts that are sliced start at 1: a positional
   --  aggregate would start at Stream_Element_Offset'First.

   procedure Test_Operations;
   procedure Test_Refusals;
   procedure Test_File (QOI_Path, Pixels_Path : String);

   -----------
   -- Check --
   -----------

   procedure Check
     (Description : String;
      Passed      : Boolean)
   is
   begin
      if not Passed then
         Ada.Text_IO.Put_Line ("FAIL: " & Description);
         Failures := Failures + 1;
      end if;
   end Check;

   -------------
   -- Decodes --
   -------------

   procedure Decodes
     (Description : String;
      Bytes       : Stream_Element_Array;
      Width       : Positive;
      Expected    : Pixel_Array)
   is
      Height : constant Positive := Expected'Length / Width;
      Sizes  : constant array (1 .. 3) of Stream_Element_Offset :=
        (1, 3, 4096);
   begin
      Set_Image (Header (Width, Height) & Bytes & End_Marker);

      for Size of Sizes loop
         Chunk := Size;
         Rewind;
         begin
            Decode_Test;
            Check (Description & ": size",
                   Got_Width = Width and then Got_Height = Height);
            Check (Description & ": rows",
                   Rows_Put = Height and then In_Order);
            Check (Description & ": pixels",
                   Got (0 .. Expected'Length - 1) = Expected);
            Check (Description & ": stops at the end marker",
                   Read_To = Length);
         exception
            when E : Format_Error =>
               Check (Description & ": "
                      & Ada.Exceptions.Exception_Message (E),
                      False);
         end;
      end loop;
   end Decodes;

   ------------
   -- Header --
   ------------

   function Header
     (Width, Height : Natural;
      Channels      : Stream_Element := 4;
      Space         : Stream_Element := 0)
      return Stream_Element_Array
   is
      Result : constant Stream_Element_Array (1 .. 14) :=
        (Character'Pos ('q'), Character'Pos ('o'),
         Character'Pos ('i'), Character'Pos ('f'))
        & Word (Width) & Word (Height) & (Channels, Space);
   begin
      return Result;
   end Header;

   ------------------
   -- Put_Test_Row --
   ------------------

   procedure Put_Test_Row
     (Y   : Natural;
      Row : Pixel_Row)
   is
   begin
      In_Order := In_Order and then Y = Rows_Put
        and then Row'First = 0 and then Row'Length = Got_Width;
      Rows_Put := Rows_Put + 1;
      for X in Row'Range loop
         if Y * Got_Width + X <= Got'Last then
            Got (Y * Got_Width + X) := Row (X);
         end if;
      end loop;
   end Put_Test_Row;

   ---------------
   -- Read_Test --
   ---------------

   procedure Read_Test
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Count : constant Stream_Element_Offset :=
        Stream_Element_Offset'Min
          (Stream_Element_Offset'Min (Chunk, Buffer'Length),
           Length - Read_To);
   begin
      Buffer (Buffer'First .. Buffer'First + Count - 1) :=
        Image (Read_To + 1 .. Read_To + Count);
      Read_To := Read_To + Count;
      Last := Count;
   end Read_Test;

   -------------
   -- Refuses --
   -------------

   procedure Refuses
     (Description : String;
      Bytes       : Stream_Element_Array)
   is
   begin
      Set_Image (Bytes);
      Chunk := 4096;
      Rewind;
      Decode_Test;
      Check (Description & " is refused", False);
   exception
      when Format_Error =>
         null;
   end Refuses;

   ------------
   -- Rewind --
   ------------

   procedure Rewind is
   begin
      Read_To := 0;
      Rows_Put := 0;
      In_Order := True;
   end Rewind;

   ---------------
   -- Set_Image --
   ---------------

   procedure Set_Image (Bytes : Stream_Element_Array) is
   begin
      Length := Bytes'Length;
      Image (1 .. Length) := Bytes;
   end Set_Image;

   ----------------
   -- Start_Test --
   ----------------

   procedure Start_Test (Header : Image_Header) is
   begin
      Got_Width := Header.Width;
      Got_Height := Header.Height;
      Got := (others => 0);
   end Start_Test;

   ---------------
   -- Test_File --
   ---------------

   procedure Test_File (QOI_Path, Pixels_Path : String) is

      use Ada.Streams.Stream_IO;

      QOI_File    : File_Type;
      Pixels_File : File_Type;
      Mismatches  : Natural := 0;
      Row_Count   : Natural := 0;
      Width       : Natural := 0;

      procedure Read_File
        (Buffer : out Stream_Element_Array;
         Last   : out Stream_Element_Offset);

      procedure Start_File (Header : Image_Header);

      procedure Put_File_Row
        (Y   : Natural;
         Row : Pixel_Row);

      procedure Decode_File is
        new Decode (Read_File, Start_File, Put_File_Row);

      ------------------
      -- Put_File_Row --
      ------------------

      procedure Put_File_Row
        (Y   : Natural;
         Row : Pixel_Row)
      is
         Bytes : Stream_Element_Array (1 .. 4 * Row'Length);
         Last  : Stream_Element_Offset;
      begin
         pragma Assert (Y = Row_Count);
         Row_Count := Row_Count + 1;
         Read (Pixels_File, Bytes, Last);
         if Last /= Bytes'Last then
            Mismatches := Mismatches + 1;
            return;
         end if;

         for X in Row'Range loop
            declare
               Base     : constant Stream_Element_Offset :=
                 Stream_Element_Offset (4 * X);
               Expected : Pixel := 0;
            begin
               for I in 1 .. 4 loop
                  Expected := Expected * 256
                    + Pixel (Bytes (Base + Stream_Element_Offset (I)));
               end loop;
               if Row (X) /= Expected then
                  Mismatches := Mismatches + 1;
               end if;
            end;
         end loop;
      end Put_File_Row;

      ---------------
      -- Read_File --
      ---------------

      procedure Read_File
        (Buffer : out Stream_Element_Array;
         Last   : out Stream_Element_Offset)
      is
      begin
         Read (QOI_File, Buffer, Last);
      end Read_File;

      ----------------
      -- Start_File --
      ----------------

      procedure Start_File (Header : Image_Header) is
      begin
         Width := Header.Width;
         Ada.Text_IO.Put_Line
           (QOI_Path & ":" & Natural'Image (Header.Width) & " by"
            & Natural'Image (Header.Height) & ","
            & Natural'Image (Header.Channels) & " channels");
      end Start_File;

   begin
      Open (QOI_File, In_File, QOI_Path);
      Open (Pixels_File, In_File, Pixels_Path);
      begin
         Decode_File;
         Check (QOI_Path & ": pixels match", Mismatches = 0);
         Check (QOI_Path & ": every pixel compared",
                End_Of_File (Pixels_File));
         Check (QOI_Path & ": rows", Row_Count > 0 and then Width > 0);
      exception
         when E : Format_Error =>
            Check (QOI_Path & ": " & Ada.Exceptions.Exception_Message (E),
                   False);
      end;
      Close (QOI_File);
      Close (Pixels_File);
   end Test_File;

   ---------------------
   -- Test_Operations --
   ---------------------

   procedure Test_Operations is
      Grey     : constant Pixel := 16#FF10_2030#;
      Other    : constant Pixel := 16#FF40_5060#;
      Grey_Op  : constant Stream_Element_Array := (16#FE#, 16#10#, 16#20#,
                                                   16#30#);
      Other_Op : constant Stream_Element_Array := (16#FE#, 16#40#, 16#50#,
                                                   16#60#);
   begin
      Decodes ("RGB", Grey_Op, 1, (1 => Grey));
      Decodes ("RGBA", (16#FF#, 16#10#, 16#20#, 16#30#, 16#40#), 1,
               (1 => 16#4010_2030#));

      --  Red less 2, green less 1, blue more 1, from opaque black: the
      --  differences wrap around.
      Decodes ("diff", (1 => 2#01_00_01_11#), 1, (1 => 16#FFFE_FF01#));

      --  Green more 10, red 2 more than green, blue 5 less than green.
      Decodes ("luma", (2#10_101010#, 16#A3#), 1, (1 => 16#FF0C_0A05#));
      Decodes ("luma, wrapping", (2#10_000000#, 16#00#), 1,
               (1 => 16#FFD8_E0D8#));

      --  Grey's place in the index is 21: (16#10# * 3 + 16#20# * 5
      --  + 16#30# * 7 + 255 * 11) mod 64.
      Decodes ("index", Grey_Op & Other_Op & (1 => 21), 3,
               (Grey, Other, Grey));
      Decodes ("index of an empty place", (1 => 5), 1, (1 => 0));

      Decodes ("run from the start", (1 => 2#11_000000#), 1,
               (1 => 16#FF00_0000#));
      Decodes ("run over rows", Grey_Op & (1 => 2#11_000010#), 2,
               (Grey, Grey, Grey, Grey));
      Decodes ("run then RGB", Grey_Op & (1 => 2#11_000001#) & Other_Op,
               2, (Grey, Grey, Grey, Other));
   end Test_Operations;

   -------------------
   -- Test_Refusals --
   -------------------

   procedure Test_Refusals is
      Grey_Op : constant Stream_Element_Array (1 .. 4) :=
        (16#FE#, 16#10#, 16#20#, 16#30#);
      Good    : constant Stream_Element_Array :=
        Header (1, 1) & Grey_Op & End_Marker;
   begin
      Set_Image (Good);
      Chunk := 4096;
      Rewind;
      begin
         Decode_Test;
      exception
         when Format_Error =>
            Check ("the good image for the refusals", False);
      end;

      Refuses ("no bytes", (1 .. 0 => 0));
      Refuses ("a bad magic",
               (Character'Pos ('q'), Character'Pos ('o'),
                Character'Pos ('i'), Character'Pos ('g'))
               & Word (1) & Word (1) & (4, 0) & Grey_Op & End_Marker);
      Refuses ("a width of 0", Header (0, 1) & End_Marker);
      Refuses ("a height of 0", Header (1, 0) & End_Marker);
      Refuses ("a width of 4097", Header (4097, 1) & Grey_Op & End_Marker);
      Refuses ("a height of 4097", Header (1, 4097) & Grey_Op & End_Marker);
      Refuses ("a width of 2 ** 32 - 1",
               Header (1, 1)
               (1 .. 4) & (255, 255, 255, 255) & Word (1) & (4, 0)
               & Grey_Op & End_Marker);
      Refuses ("five channels",
               Header (1, 1, Channels => 5) & Grey_Op & End_Marker);
      Refuses ("two channels",
               Header (1, 1, Channels => 2) & Grey_Op & End_Marker);
      Refuses ("colour space 2",
               Header (1, 1, Space => 2) & Grey_Op & End_Marker);
      Refuses ("a header cut short", Header (1, 1) (1 .. 10));
      Refuses ("no pixels after the header", Header (1, 1));
      Refuses ("an operation cut short",
               Header (1, 1) & Grey_Op (1 .. 2));
      Refuses ("a luma cut short", Header (1, 1) & (1 => 2#10_000000#));
      Refuses ("a run past the last pixel",
               Header (1, 1) & (1 => 2#11_000001#) & End_Marker);
      Refuses ("a run past the last row",
               Header (2, 2) & Grey_Op & (1 => 2#11_000011#) & End_Marker);
      Refuses ("no end marker", Header (1, 1) & Grey_Op);
      Refuses ("an end marker cut short",
               Header (1, 1) & Grey_Op & End_Marker (1 .. 7));
      Refuses ("a wrong end marker",
               Header (1, 1) & Grey_Op & (0, 0, 0, 0, 0, 0, 0, 2));
      Refuses ("pixels where the end marker goes",
               Header (1, 1) & Grey_Op & Grey_Op & End_Marker);
   end Test_Refusals;

   ----------
   -- Word --
   ----------

   function Word (Value : Natural) return Stream_Element_Array is
   begin
      return (Stream_Element (Value / 2 ** 24),
              Stream_Element (Value / 2 ** 16 mod 256),
              Stream_Element (Value / 2 ** 8 mod 256),
              Stream_Element (Value mod 256));
   end Word;

begin
   Test_Operations;
   Test_Refusals;

   if Ada.Command_Line.Argument_Count = 2 then
      Test_File (Ada.Command_Line.Argument (1),
                 Ada.Command_Line.Argument (2));
   elsif Ada.Command_Line.Argument_Count /= 0 then
      Ada.Text_IO.Put_Line ("usage: test_qoi [IMAGE.qoi PIXELS]");
      Failures := Failures + 1;
   end if;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("PASS");
   else
      Ada.Text_IO.Put_Line ("FAILED:" & Natural'Image (Failures));
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_QOI;
