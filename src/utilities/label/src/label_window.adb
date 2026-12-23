with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Drawing.Text;
with Rose.Shared_Regions;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Streams.Reader.Client;

with Label_Lines;

package body Label_Window is

   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type System.Address;
   use Rose.Drawing;

   --  Label waits for its next line, not for its surface's events, so it
   --  reads the events that came while it waited each time a line comes.
   --  After Notify, a Read of the events never waits (ADR 0022, as
   --  amended by #653). The signal itself is never received.

   Events_Bit : constant := 9;

   Size_Event  : constant := 4;
   Close_Event : constant := 6;
   Event_Bytes : constant := 16;

   Background : constant Pixel := RGB (24, 24, 32);
   Ink        : constant Pixel := RGB (236, 196, 72);
   --  Ink is a colour that nothing else draws, so that test-screen can
   --  find the text.

   Margin : constant := 4;
   --  Pixels left clear at each side.

   Surface : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   Events  : Rose.Interfaces.Streams.Reader.Client.Reader_Client;

   Target : Bitmap;
   Mapped : System.Address := System.Null_Address;
   Width  : Rose.Words.Word := 0;
   Height : Rose.Words.Word := 0;
   --  The surface's buffer, where it is mapped, and its size.

   Closed : Boolean := False;
   --  True once the surface has been closed.

   procedure Attach;
   --  Map the surface's buffer, letting go of the one before, if any.

   procedure Read_Events;
   --  Read the events that are ready. Close sets Closed. A Size event
   --  maps the new buffer.

   procedure Show (Line : String);
   --  Draw Line, as Label_Lines shows it, centred on the surface, and
   --  damage the whole surface.

   ------------
   -- Attach --
   ------------

   procedure Attach is
   begin
      if Mapped /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Mapped);
         Mapped := System.Null_Address;
      end if;

      Surface.Get_Size (Width, Height);

      declare
         Buffer : Rose.Interfaces.Storage.Region_Access
                    .Region_Access_Object'Class :=
                      Surface.Get_Buffer;
      begin
         Mapped := Rose.Shared_Regions.Map (Buffer);
      end;

      Target := To_Bitmap (Mapped, Natural (Width), Natural (Height));
   end Attach;

   -----------------
   -- Read_Events --
   -----------------

   procedure Read_Events is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 16 * Event_Bytes)
        with Alignment => 4;
      Words  : array (0 .. 16 * Event_Bytes / 4 - 1) of Rose.Words.Word_32
        with Import, Address => Buffer'Address;
      Last   : Ada.Streams.Stream_Element_Offset;
      Resize : Boolean := False;
   begin
      loop
         Events.Read (Buffer, Last);
         exit when Last < Buffer'First;

         for Event in 0 .. Natural (Last) / Event_Bytes - 1 loop
            case Words (Event * 4) is
               when Size_Event =>
                  Resize := True;
               when Close_Event =>
                  Closed := True;
               when others =>
                  null;
            end case;
         end loop;
      end loop;

      if Resize and then not Closed then
         Attach;
      end if;
   end Read_Events;

   ---------
   -- Run --
   ---------

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Surface       : Rose.Capabilities.Capability)
   is
      Events_Signal : Rose.Capabilities.Capability;
   begin
      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Rose.Interfaces.Screens.Surface.Client.Open
        (Label_Window.Surface, Surface);

      Events_Signal := Rose.System_Calls.Create_Signal_Cap (Events_Bit);
      if Events_Signal = Rose.Capabilities.Null_Capability then
         raise Program_Error with "label can't make its signal cap";
      end if;

      declare
         Stream : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Label_Window.Surface.Events;
      begin
         Rose.Interfaces.Streams.Reader.Client.Open
           (Events, Stream.Reader_Cap);
      end;
      Label_Window.Surface.Notify (Events_Signal);

      Attach;
      Show ("");

      begin
         loop
            declare
               Line : constant String := Ada.Text_IO.Get_Line;
            begin
               Read_Events;
               exit when Closed;
               Show (Line);
            end;
         end loop;
      exception
         when Ada.IO_Exceptions.End_Error =>
            null;
      end;

      --  The input has ended, or the surface has been closed: let go of
      --  the buffer and the surface. Petal releases the surface too,
      --  which then fails, as it may (ADR 0022, as amended by #1330).
      --  Forget, not Close: Close would release the surface again.

      Rose.Shared_Regions.Unmap (Mapped);
      Label_Window.Surface.Release;
      Rose.Interfaces.Screens.Surface.Client.Forget (Label_Window.Surface);
   end Run;

   ----------
   -- Show --
   ----------

   procedure Show (Line : String) is
      use System.Storage_Elements;
      W       : constant Natural := Natural (Width);
      H       : constant Natural := Natural (Height);
      Columns : constant Natural :=
                  Integer'Max (W - 2 * Margin, 0) / Text.Cell_Width;
      Shown   : constant String := Label_Lines.Shown (Line, Columns);
      X       : constant Natural :=
                  (W - Shown'Length * Text.Cell_Width) / 2;
      Y       : constant Natural :=
                  Integer'Max (H - Text.Cell_Height, 0) / 2;
   begin
      if W = 0 or else H = 0 then
         return;
      end if;

      Fill (Target, (0, 0, W, H), Background);

      --  The text's cells are in a bitmap of their own, whose top left
      --  is X, Y in the surface's, so that the line is centred, not on
      --  the surface's grid of cells.

      declare
         Line_Bitmap : constant Bitmap :=
                         (Pixels => Mapped
                                    + Storage_Offset ((Y * W + X) * 4),
                          Width  => Shown'Length * Text.Cell_Width,
                          Height => Natural'Min (Text.Cell_Height, H),
                          Stride => W);
      begin
         for Index in Shown'Range loop
            Text.Draw_Character
              (Line_Bitmap, Index - Shown'First, 0, Shown (Index),
               Ink, Background);
         end loop;
      end;

      Surface.Damage (0, 0, Width, Height);
   end Show;

end Label_Window;
