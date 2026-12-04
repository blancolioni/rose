with Ada.Streams;
with System;

with Rose.Clock;
with Rose.Clock.Calendar;
with Rose.Drawing;
with Rose.Server;
with Rose.Shared_Regions;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Time.Timer.Client;

package body Dial_Face is

   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type System.Address;
   use type Rose.Words.Word;
   use Rose.Drawing;

   --  Dial waits for two signals (ADR 0006): the timer's, once a second,
   --  and its surface's, when there are events to read (ADR 0022, as
   --  amended by #653). After Notify, a Read of the events never waits.
   --  Rose.Server calls a handler for each, and calls Restored when the
   --  kernel says that dial has been restored.

   Timer_Bit  : constant := 8;
   Events_Bit : constant := 9;

   Size_Event  : constant := 4;
   Close_Event : constant := 6;
   Event_Bytes : constant := 16;

   Background  : constant Pixel := RGB (24, 24, 32);
   Face        : constant Pixel := RGB (232, 228, 216);
   Ink         : constant Pixel := RGB (40, 40, 48);
   Second_Hand : constant Pixel := RGB (196, 32, 48);

   Sines : constant array (0 .. 15) of Integer :=
             (0, 105, 208, 309, 407, 500, 588, 669,
              743, 809, 866, 914, 951, 978, 995, 1000);
   --  The sines of 0 to 90 degrees in steps of six, in thousandths: a
   --  dial has sixty steps to a turn.

   Context : Rose.Server.Server_Context;

   type Face_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Face_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Face_Object);
   --  The timer is a boot module, and starts again with no timers at
   --  every boot, so the one that was set is gone (#1378, #1379). Draw
   --  the face at the time now, and set the timer again.

   The_Face : aliased Face_Object;

   Surface : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   Timer   : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Events  : Rose.Interfaces.Streams.Reader.Client.Reader_Client;

   Target : Bitmap;
   Mapped : System.Address := System.Null_Address;
   Width  : Rose.Words.Word := 0;
   Height : Rose.Words.Word := 0;
   --  The surface's buffer, where it is mapped, and its size.

   Timer_Signal  : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Events_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Handle        : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The signal caps for the timer and the surface, and the cap that
   --  destroys the timer that is set, if any.

   Closed : Boolean := False;
   --  True once the surface has been closed.

   procedure Attach;
   --  Map the surface's buffer, letting go of the one before, if any.

   function Cosine (Step : Natural) return Integer;
   --  The cosine of Step sixtieths of a turn, in thousandths.

   procedure Disc
     (X, Y   : Integer;
      Radius : Natural;
      Colour : Pixel);
   --  A filled circle, centred on X, Y.

   procedure Draw;
   --  Draw the face and the hands at the time now, and damage the whole
   --  surface.

   procedure Forget_Timer;
   --  Delete the cap for the timer that was set, if any. Only this
   --  process's copy goes: the timer forgets a timer that has fired
   --  (#503), and after a restore, the cap's identifier may name another
   --  process's timer, which Destroy would cancel.

   procedure Line
     (X1, Y1    : Integer;
      X2, Y2    : Integer;
      Thickness : Positive;
      Colour    : Pixel);

   procedure On_Events;
   --  Read the events that are ready. Close sets Closed. A Size event
   --  maps the new buffer and draws again.

   procedure On_Timer;
   --  Draw the hands at the time now, and set the timer again.

   procedure Set_Timer;
   --  Set the timer for the start of the next second.

   function Sine (Step : Natural) return Integer;
   --  The sine of Step sixtieths of a turn, in thousandths.

   function Square_Root (N : Natural) return Natural;
   --  The largest number whose square is at most N.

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

   ------------
   -- Cosine --
   ------------

   function Cosine (Step : Natural) return Integer
   is (Sine (Step + 15));

   ----------
   -- Disc --
   ----------

   procedure Disc
     (X, Y   : Integer;
      Radius : Natural;
      Colour : Pixel)
   is
   begin
      for DY in -Radius .. Radius loop
         declare
            DX : constant Natural :=
                   Square_Root (Radius * Radius - DY * DY);
         begin
            Fill (Target, (X - DX, Y + DY, 2 * DX + 1, 1), Colour);
         end;
      end loop;
   end Disc;

   ----------
   -- Draw --
   ----------

   procedure Draw is
      use Rose.Clock.Calendar;
      Now    : constant Date_Time := To_Date_Time (Rose.Clock.Realtime);
      W      : constant Natural := Natural (Width);
      H      : constant Natural := Natural (Height);
      CX     : constant Integer := W / 2;
      CY     : constant Integer := H / 2;
      Radius : constant Natural :=
                 Natural'Max (Natural'Min (W, H) / 2 - 8, 10);

      procedure Hand
        (Step      : Natural;
         Length    : Natural;
         Thickness : Positive;
         Colour    : Pixel);
      --  A hand from the centre, Length thousandths of Radius long.

      ----------
      -- Hand --
      ----------

      procedure Hand
        (Step      : Natural;
         Length    : Natural;
         Thickness : Positive;
         Colour    : Pixel)
      is
         Reach : constant Integer := Radius * Length / 1000;
      begin
         Line (CX, CY,
               CX + Reach * Sine (Step) / 1000,
               CY - Reach * Cosine (Step) / 1000,
               Thickness, Colour);
      end Hand;

   begin
      if W = 0 or else H = 0 then
         return;
      end if;

      Fill (Target, (0, 0, W, H), Background);
      Disc (CX, CY, Radius, Face);

      for Mark in 0 .. 11 loop
         declare
            Reach : constant Integer := Radius * 85 / 100;
         begin
            Disc (CX + Reach * Sine (Mark * 5) / 1000,
                  CY - Reach * Cosine (Mark * 5) / 1000,
                  Natural'Max (Radius / 30, 2), Ink);
         end;
      end loop;

      Hand ((Now.Hour mod 12) * 5 + Now.Minute / 12, 500,
            Positive'Max (Radius / 25, 3), Ink);
      Hand (Now.Minute, 750, Positive'Max (Radius / 40, 2), Ink);
      Hand (Now.Second, 850, Positive'Max (Radius / 100, 1), Second_Hand);
      Disc (CX, CY, Natural'Max (Radius / 20, 3), Second_Hand);

      Surface.Damage (0, 0, Width, Height);
   end Draw;

   ------------------
   -- Forget_Timer --
   ------------------

   procedure Forget_Timer is
   begin
      if Handle /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Handle);
         Handle := Rose.Capabilities.Null_Capability;
      end if;
   end Forget_Timer;

   ----------
   -- Line --
   ----------

   procedure Line
     (X1, Y1    : Integer;
      X2, Y2    : Integer;
      Thickness : Positive;
      Colour    : Pixel)
   is
      DX    : constant Integer := X2 - X1;
      DY    : constant Integer := Y2 - Y1;
      Steps : constant Natural := Natural'Max (abs DX, abs DY);
   begin
      for I in 0 .. Steps loop
         declare
            X : constant Integer :=
                  (if Steps = 0 then X1 else X1 + DX * I / Steps);
            Y : constant Integer :=
                  (if Steps = 0 then Y1 else Y1 + DY * I / Steps);
         begin
            Fill (Target,
                  (X - Thickness / 2, Y - Thickness / 2,
                   Thickness, Thickness),
                  Colour);
         end;
      end loop;
   end Line;

   ---------------
   -- On_Events --
   ---------------

   procedure On_Events is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 16 * Event_Bytes)
        with Alignment => 4;
      Words  : array (0 .. 16 * Event_Bytes / 4 - 1) of Rose.Words.Word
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
         Draw;
      end if;
   end On_Events;

   --------------
   -- On_Timer --
   --------------

   procedure On_Timer is
   begin
      if Closed then
         return;
      end if;

      Forget_Timer;
      Draw;
      Set_Timer;
   end On_Timer;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Face_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Face_Object) is
      pragma Unreferenced (Item);
   begin
      if Closed then
         return;
      end if;

      Forget_Timer;
      Draw;
      Set_Timer;
   end Restored;

   ---------
   -- Run --
   ---------

   procedure Run
     (Create_Signal : Rose.Capabilities.Capability;
      Clock         : Rose.Capabilities.Capability;
      Timer         : Rose.Capabilities.Capability;
      Surface       : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Face'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Bit, On_Timer'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Events_Bit, On_Events'Access);

      Rose.System_Calls.Use_Capabilities (Create_Signal => Create_Signal);
      Rose.Clock.Open (Clock);
      Rose.Interfaces.Time.Timer.Client.Open (Dial_Face.Timer, Timer);
      Rose.Interfaces.Screens.Surface.Client.Open
        (Dial_Face.Surface, Surface);

      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Bit);
      Events_Signal := Rose.System_Calls.Create_Signal_Cap (Events_Bit);

      if Timer_Signal = Rose.Capabilities.Null_Capability
        or else Events_Signal = Rose.Capabilities.Null_Capability
      then
         raise Program_Error with "dial can't make its signal caps";
      end if;

      declare
         Stream : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Dial_Face.Surface.Events;
      begin
         Rose.Interfaces.Streams.Reader.Client.Open
           (Events, Stream.Reader_Cap);
      end;
      Dial_Face.Surface.Notify (Events_Signal);

      Attach;
      Draw;
      Set_Timer;

      while not Closed loop
         Rose.Server.Receive_Message (Context);
      end loop;

      --  Closed: let go of the buffer and the surface. Petal releases
      --  the surface too, which then fails, as it may (ADR 0022, as
      --  amended by #1330). The timer that is still set fires at nobody.
      --  Forget, not Close: Close would release the surface again.

      Forget_Timer;
      Rose.Shared_Regions.Unmap (Mapped);
      Dial_Face.Surface.Release;
      Rose.Interfaces.Screens.Surface.Client.Forget (Dial_Face.Surface);
   end Run;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer is
      Now     : constant Rose.Clock.Calendar.Date_Time :=
                  Rose.Clock.Calendar.To_Date_Time (Rose.Clock.Realtime);
      Elapsed : constant Natural := Now.Nanosecond / 1_000_000;
      Control : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                  Timer.Set_Timer
                    (Rose.Words.Word (Natural'Max (1000 - Elapsed, 10)),
                     Timer_Signal);
   begin
      Handle := Control.Cap_Cap;
   end Set_Timer;

   ----------
   -- Sine --
   ----------

   function Sine (Step : Natural) return Integer is
      S : constant Natural := Step mod 60;
   begin
      case S is
         when 0 .. 15 =>
            return Sines (S);
         when 16 .. 30 =>
            return Sines (30 - S);
         when 31 .. 45 =>
            return -Sines (S - 30);
         when others =>
            return -Sines (60 - S);
      end case;
   end Sine;

   -----------------
   -- Square_Root --
   -----------------

   function Square_Root (N : Natural) return Natural is
      Low  : Natural := 0;
      High : Natural := N;
      Mid  : Natural;
   begin
      while Low < High loop
         Mid := Low + (High - Low + 1) / 2;
         if Mid <= N / Mid then
            Low := Mid;
         else
            High := Mid - 1;
         end if;
      end loop;
      return Low;
   end Square_Root;

end Dial_Face;
