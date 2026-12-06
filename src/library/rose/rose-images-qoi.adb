with Ada.Unchecked_Deallocation;

package body Rose.Images.QOI is

   ------------
   -- Decode --
   ------------

   procedure Decode is

      use Ada.Streams;

      type Channel is mod 256;

      type Colour is
         record
            Red, Green, Blue, Alpha : Channel;
         end record;

      type Colour_Index is array (Channel range 0 .. 63) of Colour;

      Op_RGB   : constant := 16#FE#;
      Op_RGBA  : constant := 16#FF#;
      Op_Index : constant := 2#00#;
      Op_Diff  : constant := 2#01#;
      Op_Luma  : constant := 2#10#;
      Op_Run   : constant := 2#11#;
      --  The two-bit operations are in a byte's top two bits.

      type Buffer_Access is access Stream_Element_Array;
      type Row_Access is access Pixel_Row;

      procedure Free is
        new Ada.Unchecked_Deallocation (Stream_Element_Array, Buffer_Access);
      procedure Free is
        new Ada.Unchecked_Deallocation (Pixel_Row, Row_Access);

      Buffer : Buffer_Access := new Stream_Element_Array (1 .. 4096);
      Row    : Row_Access;
      --  On the heap, not the stack: a row of a 4096-pixel image is 16 KB,
      --  and a process's stack is 64 KB. Both are freed when Decode
      --  returns or raises.

      Next   : Stream_Element_Offset := 1;
      Last   : Stream_Element_Offset := 0;
      --  The bytes read and not yet used are Buffer (Next .. Last).

      function Next_Byte return Channel;
      --  The file's next byte. Raises Format_Error at the end of the file.

      function Next_Word return Pixel;
      --  The next four bytes, a 32-bit number, most significant first.

      function To_Pixel (C : Colour) return Pixel;

      function Hash (C : Colour) return Channel;
      --  Where C goes in the index of recent colours.

      ----------
      -- Hash --
      ----------

      function Hash (C : Colour) return Channel is
      begin
         return (C.Red * 3 + C.Green * 5 + C.Blue * 7 + C.Alpha * 11)
           and 63;
      end Hash;

      ---------------
      -- Next_Byte --
      ---------------

      function Next_Byte return Channel is
      begin
         if Next > Last then
            Read (Buffer.all, Last);
            Next := 1;
            if Last < 1 then
               raise Format_Error with "the image ends early";
            end if;
         end if;

         Next := Next + 1;
         return Channel (Buffer (Next - 1));
      end Next_Byte;

      ---------------
      -- Next_Word --
      ---------------

      function Next_Word return Pixel is
         Word : Pixel := 0;
      begin
         for I in 1 .. 4 loop
            Word := Word * 256 + Pixel (Next_Byte);
         end loop;
         return Word;
      end Next_Word;

      --------------
      -- To_Pixel --
      --------------

      function To_Pixel (C : Colour) return Pixel is
      begin
         return Pixel (C.Alpha) * 2 ** 24 + Pixel (C.Red) * 2 ** 16
           + Pixel (C.Green) * 2 ** 8 + Pixel (C.Blue);
      end To_Pixel;

      Header : Image_Header;

   begin
      Decode_Image :
      begin
         if Next_Byte /= Character'Pos ('q')
           or else Next_Byte /= Character'Pos ('o')
           or else Next_Byte /= Character'Pos ('i')
           or else Next_Byte /= Character'Pos ('f')
         then
            raise Format_Error with "not a QOI image";
         end if;

         declare
            Width    : constant Pixel := Next_Word;
            Height   : constant Pixel := Next_Word;
            Channels : constant Channel := Next_Byte;
            Space    : constant Channel := Next_Byte;
         begin
            if Width = 0 or else Height = 0 then
               raise Format_Error with "an image with no pixels";
            elsif Width > Max_Side or else Height > Max_Side then
               raise Format_Error
                 with "an image larger than"
                 & Natural'Image (Max_Side) & " by"
                 & Natural'Image (Max_Side);
            elsif Channels not in 3 .. 4 then
               raise Format_Error
                 with "an image with" & Channel'Image (Channels)
                 & " channels";
            elsif Space > 1 then
               raise Format_Error
                 with "an image with colour space" & Channel'Image (Space);
            end if;

            Header :=
              (Width    => Side (Width),
               Height   => Side (Height),
               Channels => Positive (Channels),
               Linear   => Space = 1);
         end;

         Start (Header);

         Row := new Pixel_Row (0 .. Header.Width - 1);

         declare
            Index   : Colour_Index := (others => (0, 0, 0, 0));
            Current : Colour := (0, 0, 0, 255);
            Run     : Natural := 0;
            --  Pixels still to be put of a run, after the one being put.
         begin
            for Y in 0 .. Header.Height - 1 loop
               for X in Row'Range loop
                  if Run > 0 then
                     Run := Run - 1;
                  else
                     declare
                        Op : constant Channel := Next_Byte;
                     begin
                        if Op = Op_RGB then
                           Current.Red := Next_Byte;
                           Current.Green := Next_Byte;
                           Current.Blue := Next_Byte;
                        elsif Op = Op_RGBA then
                           Current.Red := Next_Byte;
                           Current.Green := Next_Byte;
                           Current.Blue := Next_Byte;
                           Current.Alpha := Next_Byte;
                        else
                           case Op / 64 is
                              when Op_Index =>
                                 Current := Index (Op);
                              when Op_Diff =>
                                 --  Each difference is two bits, less 2.
                                 Current.Red :=
                                   Current.Red + ((Op / 16) and 3) - 2;
                                 Current.Green :=
                                   Current.Green + ((Op / 4) and 3) - 2;
                                 Current.Blue :=
                                   Current.Blue + (Op and 3) - 2;
                              when Op_Luma =>
                                 --  Green's difference is six bits, less 32,
                                 --  and red's and blue's are each four bits,
                                 --  less 8, more than green's.
                                 declare
                                    Green  : constant Channel :=
                                      (Op and 63) - 32;
                                    Second : constant Channel := Next_Byte;
                                 begin
                                    Current.Green := Current.Green + Green;
                                    Current.Red :=
                                      Current.Red + Green + Second / 16 - 8;
                                    Current.Blue :=
                                      Current.Blue + Green + (Second and 15)
                                      - 8;
                                 end;
                              when Op_Run =>
                                 --  A run of 1 to 62 of the current colour:
                                 --  this pixel, and Run more.
                                 Run := Natural (Op and 63);
                                 if Run >= (Header.Height - Y) * Header.Width
                                   - X
                                 then
                                    raise Format_Error
                                      with "a run past the last pixel";
                                 end if;
                              when others =>
                                 raise Program_Error;
                           end case;
                        end if;

                        Index (Hash (Current)) := Current;
                     end;
                  end if;

                  Row (X) := To_Pixel (Current);
               end loop;

               Put_Row (Y, Row.all);
            end loop;
         end;

         for I in 1 .. 7 loop
            if Next_Byte /= 0 then
               raise Format_Error with "no end marker";
            end if;
         end loop;

         if Next_Byte /= 1 then
            raise Format_Error with "no end marker";
         end if;

      exception
         when others =>
            Free (Row);
            Free (Buffer);
            raise;
      end Decode_Image;

      Free (Row);
      Free (Buffer);
   end Decode;

end Rose.Images.QOI;
