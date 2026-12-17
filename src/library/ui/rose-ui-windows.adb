with Ada.Streams;

with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.Words;

with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Streams.Reader;

with Rose.UI.Boxes;
with Rose.UI.Css;
with Rose.UI.Events;
with Rose.UI.Pages.Painting;

package body Rose.UI.Windows is

   use type Ada.Streams.Stream_Element_Offset;
   use type System.Address;
   use type Rose.Interfaces.Screens.Surface.Cursor_Shape;
   use type Rose.UI.Events.Input_Kind;

   Batch : constant := 16;
   --  How many events a Read takes at most.

   procedure Draw (Item : in out Window);
   --  Draw the page's damage into the surface's buffer, tell the surface,
   --  and give it the cursor of what the pointer is over.

   procedure Map (Item : in out Window);
   --  Map the surface's buffer at its size now, letting go of the one
   --  before, and lay the page out in it.

   ------------
   -- Attach --
   ------------

   procedure Attach
     (Item    : in out Window;
      Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class)
   is
   begin
      Rose.Interfaces.Screens.Surface.Client.Open
        (Item.Surface, Surface.Surface_Cap);

      declare
         Stream : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
           Item.Surface.Events;
      begin
         Rose.Interfaces.Streams.Reader.Client.Open
           (Item.Events, Stream.Reader_Cap);
      end;

      Item.Attached := True;
      Map (Item);
      Draw (Item);
   end Attach;

   ------------
   -- Detach --
   ------------

   procedure Detach (Item : in out Window) is
   begin
      if Item.Mapped /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Item.Mapped);
         Item.Mapped := System.Null_Address;
      end if;

      if Item.Attached then
         Rose.Interfaces.Screens.Surface.Client.Forget (Item.Surface);
         Item.Attached := False;
      end if;
   end Detach;

   ----------
   -- Draw --
   ----------

   procedure Draw (Item : in out Window) is
      Drawn : Rose.UI.Boxes.Rectangle_List;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape;
   begin
      Rose.UI.Pages.Painting.Redraw
        (Rose.UI.Pages.Page (Item), Item.Target, Drawn);

      for Area of Drawn loop
         Item.Surface.Damage
           (Rose.Words.Word (Area.X), Rose.Words.Word (Area.Y),
            Rose.Words.Word (Area.Width), Rose.Words.Word (Area.Height));
      end loop;

      case Item.Cursor is
         when Rose.UI.Css.Text =>
            Shape := Rose.Interfaces.Screens.Surface.Text;
         when Rose.UI.Css.Crosshair =>
            Shape := Rose.Interfaces.Screens.Surface.Crosshair;
         when Rose.UI.Css.Wait =>
            Shape := Rose.Interfaces.Screens.Surface.Busy;
         when others =>
            Shape := Rose.Interfaces.Screens.Surface.Arrow;
      end case;

      if Shape /= Item.Shape then
         Item.Surface.Set_Cursor (Shape);
         Item.Shape := Shape;
      end if;
   end Draw;

   -------------------
   -- Handle_Events --
   -------------------

   procedure Handle_Events (Item : in out Window) is
      use Ada.Streams;
      Buffer : Stream_Element_Array
        (1 .. Batch * Rose.Surface_Events.Event_Bytes)
        with Alignment => 4;
      Last   : Stream_Element_Offset;
   begin
      loop
         Item.Events.Read (Buffer, Last);
         exit when Last < Buffer'First;

         for Index in 0 .. Natural (Last) / Rose.Surface_Events.Event_Bytes - 1
         loop
            declare
               At_Event : constant Stream_Element_Offset :=
                 Buffer'First
                 + Stream_Element_Offset
                     (Index * Rose.Surface_Events.Event_Bytes);
               Input    : constant Rose.UI.Events.Input :=
                 Rose.UI.Events.Decode
                   (Rose.Surface_Events.Word_At (Buffer, At_Event),
                    Rose.Surface_Events.Word_At (Buffer, At_Event + 4),
                    Rose.Surface_Events.Word_At (Buffer, At_Event + 8),
                    Rose.Surface_Events.Word_At (Buffer, At_Event + 12));
            begin

               --  The surface has a new buffer after a Size event, at the
               --  size that Get_Size gives.

               if Input.Kind = Rose.UI.Events.Size_Input then
                  Map (Item);
               else
                  Item.Handle (Input);
               end if;
            end;
         end loop;

         Draw (Item);
         exit when Item.Is_Closed;
      end loop;
   end Handle_Events;

   ---------
   -- Map --
   ---------

   procedure Map (Item : in out Window) is
      Width, Height : Rose.Words.Word;
   begin
      if Item.Mapped /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Item.Mapped);
         Item.Mapped := System.Null_Address;
      end if;

      Item.Surface.Get_Size (Width, Height);

      declare
         Buffer : Rose.Interfaces.Storage.Region_Access
                    .Region_Access_Object'Class :=
                      Item.Surface.Get_Buffer;
      begin
         Item.Mapped := Rose.Shared_Regions.Map (Buffer);
      end;

      Item.Target :=
        Rose.Drawing.To_Bitmap
          (Item.Mapped, Natural (Width), Natural (Height));
      Item.Set_Size (Natural (Width), Natural (Height));
   end Map;

   ---------
   -- Run --
   ---------

   procedure Run
     (Item    : in out Window;
      Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class)
   is
   begin
      Attach (Item, Surface);
      while not Item.Is_Closed loop
         Handle_Events (Item);
      end loop;
      Detach (Item);
   end Run;

end Rose.UI.Windows;
