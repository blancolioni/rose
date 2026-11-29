with Ada.Streams;
with Ada.Text_IO;

with System;

with Rose.Capabilities;
with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.Words;

with Rose.Core.Trellis_Client;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Processes.Replacement;
with Rose.Interfaces.Processes.Replacer.Client;
with Rose.Interfaces.Screens.Display.Client;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Test_Surface.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Streams.Reader;

with Tests.Registry;
with Tests.Replacement;

package body Tests.Display is

   use Rose.Words;
   use type Rose.Capabilities.Capability;

   subtype Surface_Class is
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   Width  : constant := 320;
   Height : constant := 200;

   Black : constant Word_32 := 0;
   White : constant Word_32 := 16#00FF_FFFF#;
   Drawn : constant Word_32 := 16#00AB_CDEF#;
   Other : constant Word_32 := 16#0012_3456#;

   type Pixel_Array is array (0 .. Width * Height - 1) of Word_32;

   procedure Draw
     (Surface    : in out Surface_Class;
      X, Y, W, H : Natural;
      Colour     : Word_32);
   --  Ask Surface for its buffer, fill X, Y, W, H of it with Colour, and
   --  report the damage.

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   function Next_Event
     (Surface             : in out Surface_Class;
      Kind, First, Second : Word_32)
      return Boolean;
   --  True if the next event that Surface's events give is Kind, with
   --  First and Second. Waits for one.

   function Replace_Trellis
     (Control : Rose.Capabilities.Capability)
      return Boolean;
   --  Replace the trellis whose Replaceable interface is Control with a
   --  new version, which is given Previous alone, and takes the rest from
   --  the old version (ADR 0032, #901). True if the replacement commits.

   procedure Start_Trellis
     (Root    : Rose.Capabilities.Capability;
      In_Bank : Rose.Capabilities.Capability;
      Served  : out Rose.Capabilities.Capability;
      Control : out Rose.Capabilities.Capability);
   --  Start trellis on the surface Root, in In_Bank. Served is its
   --  Display, and Control its Replaceable interface, or null caps if it
   --  didn't start.

   function Weave (X, Y : Natural) return Word_32;
   --  The background's pixel at X, Y: X's root weave.

   ------------------
   -- Display_Test --
   ------------------

   function Display_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                    Rose.Interfaces.Storage.Bank.Client.From_Cap
                      (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Own.Create_Sub_Bank (0, 0);
      In_Bank   : constant Rose.Capabilities.Capability :=
                    Test_Bank.Bank_Cap;
      Passed    : Boolean := True;

      function Regions return Word;
      --  The regions in the test's bank, trellis's buffers among them

      -------------
      -- Regions --
      -------------

      function Regions return Word is
         Pages, Page_Limit : Word_64;
         Count, Limit      : Word;
      begin
         Test_Bank.Get_Usage (Pages, Count, Page_Limit, Limit);
         return Count;
      end Regions;

   begin
      Ada.Text_IO.Put ("Display test");

      --  Trellis is signalled by its root when the root has events, so it
      --  needs a cap to make signal caps, which it is given as the test's
      --  own. Run from petal, which has none to give, the test has none
      --  either.

      if Rose.System_Calls.Create_Signal_Capability
        = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no Create_Signal cap)");
         Test_Bank.Destroy;
         return True;
      end if;

      declare
         Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                      Tests.Registry.Launcher ("memory_surface");
         Process  : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
         Root     : Rose.Interfaces.Screens.Test_Surface.Client
           .Test_Surface_Client;
         Served   : Rose.Capabilities.Capability;
         Control  : Rose.Capabilities.Capability;
         Display  : Rose.Interfaces.Screens.Display.Client.Display_Client;
      begin
         Rose.Interfaces.Screens.Test_Surface.Client.Open
           (Root, Process.Published_Interface);

         --  Step 1: trellis on the test surface.

         Start_Trellis (Root.Surface_Cap, In_Bank, Served, Control);
         if Served = Rose.Capabilities.Null_Capability
           or else Control = Rose.Capabilities.Null_Capability
         then
            Passed := Fail ("trellis didn't start");
         else
            Rose.Interfaces.Screens.Display.Client.Open (Display, Served);
         end if;

         if Passed then
            declare
               Root_Buffer : Rose.Interfaces.Storage.Region_Access
                 .Region_Access_Object'Class := Root.Get_Buffer;
               Root_Address : constant System.Address :=
                                Rose.Shared_Regions.Map (Root_Buffer);
               Screen : Pixel_Array with Import, Address => Root_Address;

               function At_Root (X, Y : Natural) return Word_32
               is (Screen (Y * Width + X));

               function Is_Weave (X, Y, W, H : Natural) return Boolean
               is (for all Row in Y .. Y + H - 1 =>
                     (for all Col in X .. X + W - 1 =>
                        At_Root (Col, Row) = Weave (Col, Row)));

            begin
               --  Step 4: the weave, where no window is.

               if not Is_Weave (0, 0, Width, Height) then
                  Passed := Fail ("the root isn't the weave");
               end if;

               declare
                  Surface : Surface_Class := Display.Create_Surface (100, 100);
                  Got_Width, Got_Height : Word;
                  Before  : Word;
               begin

                  --  Step 2: one surface has the whole root.

                  Surface.Get_Size (Got_Width, Got_Height);
                  if Passed
                    and then (Got_Width /= Width or else Got_Height /= Height)
                  then
                     Passed := Fail ("the surface isn't the root's size");
                  end if;

                  --  Step 3: damage reaches the root, and nothing else
                  --  does. Damage past the surface is cut to it.

                  if Passed then
                     Draw (Surface, 10, 10, 20, 20, Drawn);
                     if At_Root (10, 10) /= Drawn
                       or else At_Root (29, 29) /= Drawn
                     then
                        Passed := Fail ("damage didn't reach the root");
                     elsif not Is_Weave (0, 0, Width, 10)
                       or else At_Root (30, 15) /= Weave (30, 15)
                     then
                        Passed := Fail ("more than the damage changed");
                     end if;
                     Surface.Damage (300, 190, 16#FFFF_FFFF#, 100);
                  end if;

                  --  Step 8: keys reach the surface; the pointer and the
                  --  wheel don't, until #589.

                  if Passed then
                     Root.Inject (Rose.Surface_Events.Pointer_Event, 5, 5, 1);
                     Root.Inject (Rose.Surface_Events.Wheel_Event, 1, 0, 0);
                     Root.Inject (Rose.Surface_Events.Key_Event, 16#62#, 0, 0);
                     if not Next_Event
                       (Surface, Rose.Surface_Events.Key_Event, 16#62#, 0)
                     then
                        Passed := Fail ("the key didn't come first");
                     end if;
                  end if;

                  Before := Regions;

                  --  Step 5: a second surface splits the root, side by
                  --  side, and the first is told its new size.

                  if Passed then
                     declare
                        Second : Surface_Class :=
                                   Display.Create_Surface (10, 10);
                        W1, H1, W2, H2 : Word;
                        During : Word;
                     begin
                        Surface.Get_Size (W1, H1);
                        Second.Get_Size (W2, H2);
                        if not Next_Event
                          (Surface, Rose.Surface_Events.Size_Event,
                           Width / 2, Height)
                        then
                           Passed := Fail ("no Size event for the split");
                        elsif W1 /= Width / 2 or else H1 /= Height
                          or else W2 /= Width / 2 or else H2 /= Height
                        then
                           Passed := Fail ("the halves aren't half the root");
                        elsif Display.Surface_Count /= 2 then
                           Passed := Fail ("the display doesn't count two");
                        end if;

                        --  Step 6: damage from the first surface's old
                        --  buffer is ignored, until it asks for the new
                        --  one.

                        if Passed then
                           Surface.Damage (10, 10, 20, 20);
                           if At_Root (15, 15) /= Weave (15, 15) then
                              Passed :=
                                Fail ("damage from the old buffer was drawn");
                           end if;
                        end if;

                        During := Regions;

                        if Passed then
                           Draw (Surface, 0, 0, 5, 5, Drawn);
                           Draw (Second, 0, 0, 5, 5, Other);
                           if At_Root (2, 2) /= Drawn
                             or else At_Root (Width / 2 + 2, 2) /= Other
                           then
                              Passed := Fail ("the halves aren't drawn");
                           elsif At_Root (Width / 2 + 10, 10)
                             /= Weave (Width / 2 + 10, 10)
                           then
                              Passed := Fail ("too much of a half is drawn");
                           end if;
                        end if;

                        --  Step 7: releasing the second gives the first
                        --  the whole root, and every buffer it had is
                        --  freed once it has the new one.

                        Second.Release;
                        if Passed then
                           if not Next_Event
                             (Surface, Rose.Surface_Events.Size_Event,
                              Width, Height)
                           then
                              Passed := Fail ("no Size event for the whole");
                           elsif Display.Surface_Count /= 1 then
                              Passed := Fail ("the display doesn't count one");
                           else
                              Draw (Surface, 0, 0, 1, 1, Drawn);
                              if Regions /= Before then
                                 Passed := Fail
                                   ("a buffer wasn't freed: regions"
                                    & Word'Image (Before) & ","
                                    & Word'Image (During) & ","
                                    & Word'Image (Regions));
                              elsif not (During > Before) then
                                 Passed :=
                                   Fail ("the bank doesn't count the buffers");
                              end if;
                           end if;
                        end if;
                     end;
                  end if;

                  --  A third surface is refused, until #585.

                  if Passed then
                     declare
                        Second : Surface_Class :=
                                   Display.Create_Surface (10, 10);
                     begin
                        begin
                           declare
                              Third : Surface_Class :=
                                        Display.Create_Surface (10, 10);
                           begin
                              Third.Release;
                              Passed := Fail ("a third surface was given");
                           end;
                        exception
                           when Rose.Interfaces.Objects.Invocation_Error =>
                              null;
                        end;
                        Second.Release;
                        if not Next_Event
                          (Surface, Rose.Surface_Events.Size_Event,
                           Width / 2, Height)
                          or else not Next_Event
                            (Surface, Rose.Surface_Events.Size_Event,
                             Width, Height)
                        then
                           Passed := Fail ("the split didn't come and go");
                        end if;
                     end;
                  end if;

                  --  Step 10: a new version of trellis takes over. The
                  --  surface still has the old buffer from the last
                  --  resize, which the new version frees when it is asked
                  --  for the new one. The surface, its buffers and its
                  --  events go on as they were, the root's keys reach the
                  --  new version, and a split from it frees its buffers.
                  --  Without a Replacer, as in petal, there is no
                  --  handover.

                  if Passed then
                     if Tests.Registry.Replacer
                       = Rose.Capabilities.Null_Capability
                       or else Tests.Registry.Cap_Sets
                         = Rose.Capabilities.Null_Capability
                     then
                        Ada.Text_IO.Put (" (not replaced: no Replacer)");
                     elsif not Replace_Trellis (Control) then
                        Passed := Fail ("the new version didn't take over");
                     else
                        declare
                           W, H  : Word;
                           After : Word;
                        begin
                           Surface.Get_Size (W, H);
                           if W /= Width or else H /= Height then
                              Passed := Fail ("the handover changed the size");
                           elsif not Is_Weave (0, 0, Width, Height) then
                              Passed := Fail ("the handover changed the root");
                           end if;

                           if Passed then
                              Draw (Surface, 10, 10, 5, 5, Other);
                              if At_Root (12, 12) /= Other then
                                 Passed := Fail
                                   ("damage didn't reach the root after"
                                    & " the handover");
                              end if;
                           end if;

                           if Passed then
                              Root.Inject
                                (Rose.Surface_Events.Key_Event, 16#63#, 0, 0);
                              if not Next_Event
                                (Surface, Rose.Surface_Events.Key_Event,
                                 16#63#, 0)
                              then
                                 Passed := Fail
                                   ("the key didn't reach the new version");
                              end if;
                           end if;

                           if Passed then
                              After := Regions;
                              declare
                                 Second : Surface_Class :=
                                            Display.Create_Surface (10, 10);
                              begin
                                 if not Next_Event
                                   (Surface, Rose.Surface_Events.Size_Event,
                                    Width / 2, Height)
                                 then
                                    Passed := Fail
                                      ("no Size event from the new version");
                                 end if;
                                 Second.Release;
                              end;

                              if Passed then
                                 if not Next_Event
                                   (Surface, Rose.Surface_Events.Size_Event,
                                    Width, Height)
                                 then
                                    Passed := Fail
                                      ("no Size event for the whole from the"
                                       & " new version");
                                 else
                                    Draw (Surface, 0, 0, 1, 1, Drawn);
                                    if Regions /= After then
                                       Passed := Fail
                                         ("a buffer wasn't freed after the"
                                          & " handover: regions"
                                          & Word'Image (After) & ","
                                          & Word'Image (Regions));
                                    end if;
                                 end if;
                              end if;
                           end if;
                        end;
                     end if;
                  end if;

                  --  Step 9: trellis nested in a surface of trellis. Its
                  --  surface has the whole of its root, and its damage
                  --  reaches the outer root through both.

                  if Passed then
                     declare
                        Inner_Served  : Rose.Capabilities.Capability;
                        Inner_Control : Rose.Capabilities.Capability;
                        Inner         : Rose.Interfaces.Screens.Display
                          .Client.Display_Client;
                     begin
                        Start_Trellis
                          (Surface.Surface_Cap, In_Bank,
                           Inner_Served, Inner_Control);
                        if Inner_Served = Rose.Capabilities.Null_Capability
                          or else Inner_Control
                            = Rose.Capabilities.Null_Capability
                        then
                           Passed := Fail ("nested trellis didn't start");
                        else
                           Rose.Interfaces.Screens.Display.Client.Open
                             (Inner, Inner_Served);
                           declare
                              Nested : Surface_Class :=
                                         Inner.Create_Surface (1, 1);
                              W, H   : Word;
                           begin
                              Nested.Get_Size (W, H);
                              if W /= Width or else H /= Height then
                                 Passed :=
                                   Fail ("the nested surface's size is wrong");
                              elsif not Is_Weave (0, 0, Width, Height) then
                                 Passed :=
                                   Fail ("the nested weave isn't on the root");
                              else
                                 Draw (Nested, 40, 50, 10, 10, Other);
                                 if At_Root (45, 55) /= Other then
                                    Passed := Fail
                                      ("nested damage didn't reach the root");
                                 end if;
                              end if;
                           end;
                        end if;
                     end;
                  end if;

                  --  Releasing the surface brings the weave back.

                  Surface.Release;
                  if Passed and then not Is_Weave (0, 0, Width, Height) then
                     Passed := Fail ("the weave didn't come back");
                  end if;
               end;

               Rose.Shared_Regions.Unmap (Root_Address);
            end;
         end if;
      end;

      Test_Bank.Destroy;
      return Passed;
   end Display_Test;

   ----------
   -- Draw --
   ----------

   procedure Draw
     (Surface    : in out Surface_Class;
      X, Y, W, H : Natural;
      Colour     : Word_32)
   is
      Buffer  : Rose.Interfaces.Storage.Region_Access
        .Region_Access_Object'Class := Surface.Get_Buffer;
      Address : constant System.Address := Rose.Shared_Regions.Map (Buffer);
      Surface_Width, Surface_Height : Word;
   begin
      Surface.Get_Size (Surface_Width, Surface_Height);
      declare
         Pixels : array (0 .. Natural (Surface_Width * Surface_Height) - 1)
           of Word_32 with Import, Address => Address;
      begin
         for Row in Y .. Y + H - 1 loop
            for Col in X .. X + W - 1 loop
               Pixels (Row * Natural (Surface_Width) + Col) := Colour;
            end loop;
         end loop;
      end;
      Surface.Damage (Word (X), Word (Y), Word (W), Word (H));
      Rose.Shared_Regions.Unmap (Address);
   end Draw;

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": " & Message);
      return False;
   end Fail;

   ----------------
   -- Next_Event --
   ----------------

   function Next_Event
     (Surface             : in out Surface_Class;
      Kind, First, Second : Word_32)
      return Boolean
   is
      use Ada.Streams;
      Events : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                 Surface.Events;
      Buffer : Stream_Element_Array (1 .. Rose.Surface_Events.Event_Bytes);
      Last   : Stream_Element_Offset;
   begin
      Events.Read (Buffer, Last);
      return Last = Buffer'Last
        and then Rose.Surface_Events.Word_At (Buffer, 1) = Kind
        and then Rose.Surface_Events.Word_At (Buffer, 5) = First
        and then Rose.Surface_Events.Word_At (Buffer, 9) = Second;
   end Next_Event;

   ---------------------
   -- Replace_Trellis --
   ---------------------

   function Replace_Trellis
     (Control : Rose.Capabilities.Capability)
      return Boolean
   is
      Null_Cap    : constant Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
      Replacer    : Rose.Interfaces.Processes.Replacer.Client
        .Replacer_Client :=
          Rose.Interfaces.Processes.Replacer.Client.From_Cap
            (Tests.Registry.Replacer);
      Replacement : Rose.Interfaces.Processes.Replacement
        .Replacement_Object'Class :=
          Replacer.Replace_Process (Control);
      Committed   : Boolean := False;
   begin
      if Replacement.Replacement_Cap = Null_Cap then
         return False;
      end if;

      declare
         Ready       : Boolean := False;
         Sibling     : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                         Replacement.Bank;
         Trellis     : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                         Tests.Registry.Launcher ("trellis");
         New_Version : Rose.Capabilities.Capability;
         Served      : Rose.Capabilities.Capability;
         New_Control : Rose.Capabilities.Capability;
      begin
         for Attempt in 1 .. 100_000 loop
            Ready := Replacement.Ready;
            exit when Ready;
         end loop;

         if Ready then
            New_Version := Trellis.Launch_Command (Sibling.Bank_Cap);
            if New_Version /= Null_Cap then
               Replacement.Allow (New_Version);
               Rose.Core.Trellis_Client.Call
                 (Endpoint        => New_Version,
                  Create_Endpoint => Null_Cap,
                  Create_Signal   => Null_Cap,
                  Cap_Set_Service => Null_Cap,
                  Root            => Null_Cap,
                  Served          => Served,
                  Control         => New_Control,
                  Previous        => Control);
               Committed :=
                 Served /= Null_Cap
                 and then New_Control /= Null_Cap
                 and then Tests.Replacement.Commit_When_Ready (Replacement);
            end if;
         end if;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Committed := False;
      end;

      Replacement.Release;
      return Committed;
   end Replace_Trellis;

   -------------------
   -- Start_Trellis --
   -------------------

   procedure Start_Trellis
     (Root    : Rose.Capabilities.Capability;
      In_Bank : Rose.Capabilities.Capability;
      Served  : out Rose.Capabilities.Capability;
      Control : out Rose.Capabilities.Capability)
   is
      Trellis : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                  Tests.Registry.Launcher ("trellis");
   begin
      Rose.Core.Trellis_Client.Call
        (Endpoint        => Trellis.Launch_Command (In_Bank),
         Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
         Create_Signal   => Rose.System_Calls.Create_Signal_Capability,
         Cap_Set_Service => Tests.Registry.Cap_Sets,
         Root            => Root,
         Served          => Served,
         Control         => Control);
   end Start_Trellis;

   -----------
   -- Weave --
   -----------

   function Weave (X, Y : Natural) return Word_32 is
      Rows : constant array (0 .. 3) of Word_32 :=
               (16#07#, 16#0D#, 16#0B#, 16#0E#);
   begin
      return (if (Rows (Y mod 4) / 2 ** (X mod 4)) mod 2 = 1
              then Black else White);
   end Weave;

end Tests.Display;
