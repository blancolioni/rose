with Ada.Calendar;
with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Interfaces;

with System;

with Rose.Capabilities;
with Rose.Clock;
with Rose.Keys;
with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.System_Calls;
with Rose.Words;

with Rose.Core.Trellis_Client;

with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Processes.Process_Control.Client;
with Rose.Interfaces.Processes.Replacement;
with Rose.Interfaces.Processes.Replacer.Client;
with Rose.Interfaces.Screens.Display.Client;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Test_Surface.Client;
with Rose.Interfaces.Screens.Toolbar_Display;
with Rose.Interfaces.Screens.Toolbar_Display.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Storage.Region_Access.Client;
with Rose.Interfaces.Streams.Reader;

with Tests.Files;
with Tests.Registry;
with Tests.Replacement;

package body Tests.Display is

   use Rose.Words;
   use type Rose.Capabilities.Capability;
   use type Interfaces.Integer_32;

   subtype Surface_Class is
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   Width  : constant := 320;
   Height : constant := 200;

   Gutter  : constant := 4;
   Half    : constant := (Width - Gutter) / 2;
   Right_X : constant := Half + Gutter;
   --  Two surfaces side by side: each is Half wide, with Gutter pixels of
   --  the background between them, so the right one starts at Right_X.
   --  The newer is the master, on the left (#1474).

   Minus_Right_X : constant Word_32 := Word_32'Last - Right_X + 1;
   --  -Right_X, as an event gives it: the place of a pointer that is
   --  Right_X to the left of a surface's own pixels.

   Black : constant Word_32 := 0;
   White : constant Word_32 := 16#00FF_FFFF#;
   Drawn : constant Word_32 := 16#00AB_CDEF#;
   Other : constant Word_32 := 16#0012_3456#;

   type Pixel_Array is array (0 .. Width * Height - 1) of Word_32;

   function Cursor_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  Start trellis in In_Bank on a test surface that it is given as a
   --  screen, and test the cursor that it draws (#589).

   function Workspaces_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  Start trellis in In_Bank on a test surface, and test its layouts,
   --  its workspaces and its key bindings (#1474).

   function Scripts_Takeover_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  Start trellis in In_Bank on a test surface, with a layout script,
   --  and test that a new version that takes over loads it again, and
   --  keeps the workspace's layout and parameters (ADR 0065, #1478).

   function Toolbar_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean;
   --  Start trellis in In_Bank on a test surface, with toolbar settings,
   --  and test its toolbar (ADR 0058, #1462): the strip, the packing from
   --  each end, the keys, a reload that moves the strip, and a new
   --  version that takes over with it.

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

   function Pointer_Is
     (Surface : in out Surface_Class;
      Over    : Boolean;
      X, Y    : Interfaces.Integer_32;
      Buttons : Word)
      return Boolean;
   --  True if Surface's Get_Pointer gives Over, X, Y and Buttons.

   function Replace_Trellis
     (Control : Rose.Capabilities.Capability)
      return Boolean;
   --  Replace the trellis whose Replaceable interface is Control with a
   --  new version, which is given Previous alone, and takes the rest from
   --  the old version (ADR 0032, #901). True if the replacement commits.

   procedure Start_Trellis
     (Root     : Rose.Capabilities.Capability;
      In_Bank  : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Selector : Natural := 0;
      Settings : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability);
   --  Start trellis on the surface Root, in In_Bank. Served is its
   --  Display, and Control its Replaceable interface, or null caps if it
   --  didn't start. Root is given as a plain Surface, with Selector 0, or
   --  as a Screen, with Selector 1, on which trellis draws the cursor.
   --  Settings is its Settings tree, if any.

   function Weave (X, Y : Natural) return Word_32;
   --  The background's pixel at X, Y: X's root weave.

   ---------------------
   -- Background_Test --
   ---------------------

   function Background_Test return Boolean is
      use Ada.Streams;

      package Directory_Client renames
        Rose.Interfaces.Files.Writable_Directory.Client;

      subtype Directory_Class is
        Rose.Interfaces.Files.Writable_Directory
          .Writable_Directory_Object'Class;

      subtype Display_Client is
        Rose.Interfaces.Screens.Display.Client.Display_Client;

      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
                    Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Own.Create_Sub_Bank (0, 0);
      In_Bank   : constant Rose.Capabilities.Capability :=
                    Test_Bank.Bank_Cap;

      Line_Feed : constant Character := Character'Val (10);

      Image : constant Stream_Element_Array :=
        (Character'Pos ('q'), Character'Pos ('o'),
         Character'Pos ('i'), Character'Pos ('f'),
         0, 0, 0, 4, 0, 0, 0, 2, 4, 0,
         16#FE#, 16#FF#, 16#00#, 16#00#,            --  opaque red
         16#FE#, 16#00#, 16#FF#, 16#00#,            --  opaque green
         16#FF#, 16#00#, 16#00#, 16#FF#, 16#00#,    --  transparent blue
         16#FF#, 16#FF#, 16#FF#, 16#FF#, 16#80#,    --  half white
         16#FF#, 16#00#, 16#00#, 16#FF#, 16#FF#,    --  opaque blue
         16#C2#,                                    --  and three more
         0, 0, 0, 0, 0, 0, 0, 1);
      --  A QOI image of 4 by 2: red, green, transparent blue and half
      --  white, over four of blue.

      Colour : constant Word_32 := 16#0010_2030#;

      --  The test runs in run_self_tests, with the other tests, so it
      --  closes every client it opens: each holds a cap for each of its
      --  interface's calls, and the process's caps would run out.

      procedure Close (Directory : in out Directory_Class);

      function Run return Boolean;

      function Text (Item : String) return Stream_Element_Array;
      --  Item and a line feed, as bytes.

      function With_Trellis
        (Settings : Rose.Capabilities.Capability;
         Check    : not null access function
                      (Address : System.Address;
                       Display : in out Display_Client;
                       Control : Rose.Capabilities.Capability)
                      return Boolean)
         return Boolean;
      --  Start a test surface, and trellis on it with Settings, and call
      --  Check with the root's buffer, mapped at Address, trellis's
      --  Display and its Replaceable interface. Close all of them
      --  afterwards. False if trellis didn't start, or Check fails.

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : Stream_Element_Array);
      --  Make a file Name in Directory that holds Data.

      -----------
      -- Close --
      -----------

      procedure Close (Directory : in out Directory_Class) is
      begin
         Directory_Client.Close
           (Directory_Client.Writable_Directory_Client (Directory));
      end Close;

      ---------
      -- Run --
      ---------

      function Run return Boolean is
         Good : Directory_Client.Writable_Directory_Client;
         Bad  : Directory_Client.Writable_Directory_Client;

         function Bad_Settings
           (Address : System.Address;
            Display : in out Display_Client;
            Control : Rose.Capabilities.Capability)
            return Boolean;
         --  Step 3: a broken image and an unknown placement take their
         --  defaults, no image and centre, and the colour fills the root.

         function Good_Settings
           (Address : System.Address;
            Display : in out Display_Client;
            Control : Rose.Capabilities.Capability)
            return Boolean;
         --  Steps 1 and 2.

         ------------------
         -- Bad_Settings --
         ------------------

         function Bad_Settings
           (Address : System.Address;
            Display : in out Display_Client;
            Control : Rose.Capabilities.Capability)
            return Boolean
         is
            pragma Unreferenced (Display, Control);
            Screen : Pixel_Array with Import, Address => Address;
         begin
            if (for some P of Screen => P /= 16#0040_5060#) then
               return Fail ("bad settings didn't give the colour");
            end if;
            return True;
         end Bad_Settings;

         -------------------
         -- Good_Settings --
         -------------------

         function Good_Settings
           (Address : System.Address;
            Display : in out Display_Client;
            Control : Rose.Capabilities.Capability)
            return Boolean
         is
            Screen : Pixel_Array with Import, Address => Address;

            type Sample is
               record
                  X, Y     : Natural;
                  Expected : Word_32;
               end record;

            Samples : constant array (Positive range <>) of Sample :=
              ((0, 0, 16#00FF_0000#),
               (59, 99, 16#00FF_0000#),
               (60, 0, 16#0000_FF00#),
               (159, 50, 16#0000_FF00#),
               (160, 50, Colour),
               (259, 50, Colour),
               (260, 50, 16#0088_9098#),
               (319, 99, 16#0088_9098#),
               (0, 100, 16#0000_00FF#),
               (319, 199, 16#0000_00FF#));
            --  The half white is (128 * 255 + 127 * C + 127) / 255 of
            --  each of the colour's channels, C.

            function Right return Boolean;
            --  Whether the root shows each sample's pixel.

            -----------
            -- Right --
            -----------

            function Right return Boolean is
            begin
               for S of Samples loop
                  if Screen (S.Y * Width + S.X) /= S.Expected then
                     return Fail
                       ("pixel" & Natural'Image (S.X) & ","
                        & Natural'Image (S.Y) & " is"
                        & Word_32'Image (Screen (S.Y * Width + S.X)));
                  end if;
               end loop;
               return True;
            end Right;

         begin
            --  Step 1: the image fills 320 by 200, scaled by 100 to 400
            --  by 200, with 40 cut off on the left: root column X shows
            --  image column (X + 40) / 100, and root row Y image row
            --  Y / 100. The colour shows through where the image is
            --  transparent.

            if not Right then
               return False;
            end if;

            --  Step 2: a surface covers the root, and its drawing hides the
            --  background. A new version takes over, is given the old
            --  version's settings, and composes the background again,
            --  which the root shows when the surface goes.

            declare
               Surface : Surface_Class := Display.Create_Surface (10, 10);
               Passed  : Boolean := True;
            begin
               Draw (Surface, 0, 0, Width, Height, Drawn);
               if Screen (0) /= Drawn then
                  Passed := Fail ("the surface's drawing isn't on the root");
               elsif not Replace_Trellis (Control) then
                  Passed := Fail ("the new version didn't take over");
               end if;

               --  Closing the client releases the surface.

               Rose.Interfaces.Screens.Surface.Client.Close
                 (Rose.Interfaces.Screens.Surface.Client.Surface_Client
                    (Surface));

               if Passed and then not Right then
                  Passed := Fail ("after the new version took over");
               end if;
               return Passed;
            end;
         end Good_Settings;

         Passed : Boolean;

      begin
         Good.Open (Tests.Registry.Launch_Directory (In_Bank));
         Bad.Open (Tests.Registry.Launch_Directory (In_Bank));
         if Good.Writable_Directory_Cap = Rose.Capabilities.Null_Capability
           or else Bad.Writable_Directory_Cap
             = Rose.Capabilities.Null_Capability
         then
            return Fail ("no directory server");
         end if;

         declare
            Background : Directory_Class :=
              Good.Create_Directory ("background");
         begin
            Write (Background, "colour", Text ("#102030"));
            Write (Background, "image", Image);
            Write (Background, "placement", Text ("fill"));
            Close (Background);
         end;

         declare
            Background : Directory_Class :=
              Bad.Create_Directory ("background");
         begin
            Write (Background, "colour", Text ("#405060"));
            Write (Background, "image", Text ("not an image"));
            Write (Background, "placement", Text ("sideways"));
            Close (Background);
         end;

         Passed := With_Trellis (Good.Tree_Cap, Good_Settings'Access)
           and then With_Trellis (Bad.Tree_Cap, Bad_Settings'Access);

         Directory_Client.Close (Good);
         Directory_Client.Close (Bad);
         return Passed;
      end Run;

      ----------
      -- Text --
      ----------

      function Text (Item : String) return Stream_Element_Array is
         Result : Stream_Element_Array (1 .. Item'Length + 1);
      begin
         for I in Item'Range loop
            Result (Stream_Element_Offset (I - Item'First + 1)) :=
              Character'Pos (Item (I));
         end loop;
         Result (Result'Last) := Character'Pos (Line_Feed);
         return Result;
      end Text;

      ------------------
      -- With_Trellis --
      ------------------

      function With_Trellis
        (Settings : Rose.Capabilities.Capability;
         Check    : not null access function
                      (Address : System.Address;
                       Display : in out Display_Client;
                       Control : Rose.Capabilities.Capability)
                      return Boolean)
         return Boolean
      is
         Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                      renames Tests.Registry.Launcher ("memory_surface").all;
         Process  : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
         Root     : Rose.Interfaces.Screens.Test_Surface.Client
           .Test_Surface_Client;
         Served   : Rose.Capabilities.Capability;
         Control  : Rose.Capabilities.Capability;
         Display  : Display_Client;
         Passed   : Boolean;
      begin
         Rose.Interfaces.Screens.Test_Surface.Client.Open
           (Root, Process.Published_Interface);
         Start_Trellis
           (Root.Surface_Cap, In_Bank, Served, Control,
            Settings => Settings);

         if Served = Rose.Capabilities.Null_Capability
           or else Control = Rose.Capabilities.Null_Capability
         then
            Passed := Fail ("trellis didn't start with settings");
         else
            Rose.Interfaces.Screens.Display.Client.Open (Display, Served);

            declare
               Root_Buffer : Rose.Interfaces.Storage.Region_Access
                 .Region_Access_Object'Class := Root.Get_Buffer;
               Address     : constant System.Address :=
                               Rose.Shared_Regions.Map (Root_Buffer);
            begin
               begin
                  Passed := Check (Address, Display, Control);
               exception
                  when E : others =>
                     Passed := Fail
                       (Ada.Exceptions.Exception_Name (E) & ": "
                        & Ada.Exceptions.Exception_Message (E));
               end;
               Rose.Shared_Regions.Unmap (Address);
               Rose.Interfaces.Storage.Region_Access.Client.Close
                 (Rose.Interfaces.Storage.Region_Access.Client
                    .Region_Access_Client (Root_Buffer));
            end;

            Rose.Interfaces.Screens.Display.Client.Close (Display);
            Rose.System_Calls.Delete_Cap (Control);
         end if;

         Rose.Interfaces.Screens.Test_Surface.Client.Close (Root);
         Rose.Interfaces.Processes.Process_Control.Client.Close
           (Rose.Interfaces.Processes.Process_Control.Client
              .Process_Control_Client (Process));
         return Passed;
      end With_Trellis;

      -----------
      -- Write --
      -----------

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : Stream_Element_Array)
      is
         File : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class := Directory.Create_File (Name);
      begin
         Tests.Files.Append (File, Data);
         Rose.Interfaces.Files.Writable_File.Client.Close
           (Rose.Interfaces.Files.Writable_File.Client
              .Writable_File_Client (File));
      end Write;

      Passed : Boolean;

   begin
      Ada.Text_IO.Put ("Background test");

      if not Tests.Registry.Has_Command ("memory_surface") then
         Ada.Text_IO.Put (" (skipped: no display)");
         Test_Bank.Destroy;
         return True;
      end if;

      if Rose.System_Calls.Create_Signal_Capability
        = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put (" (skipped: no Create_Signal cap)");
         Test_Bank.Destroy;
         return True;
      end if;

      --  Step 2 replaces trellis, so the test needs the Replacer. Without
      --  it, on the installed system, the process limit is near too
      --  (#1440).

      if Tests.Registry.Replacer = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         Test_Bank.Destroy;
         return True;
      end if;

      begin
         Passed := Run;
      exception
         when others =>
            Test_Bank.Destroy;
            raise;
      end;
      Test_Bank.Destroy;
      return Passed;
   end Background_Test;

   -----------------
   -- Cursor_Test --
   -----------------

   function Cursor_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean
   is
      Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
                   Tests.Registry.Launcher ("memory_surface").all;
      Process  : Rose.Interfaces.Processes.Process_Control
        .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
      Root     : Rose.Interfaces.Screens.Test_Surface.Client
        .Test_Surface_Client;
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
      Display  : Rose.Interfaces.Screens.Display.Client.Display_Client;
      Passed   : Boolean := True;

      Text_Pixels : constant := 72;
      --  The pixels of the Text cursor that aren't transparent.

   begin
      Rose.Interfaces.Screens.Test_Surface.Client.Open
        (Root, Process.Published_Interface);
      Start_Trellis
        (Root.Surface_Cap, In_Bank, Served, Control, Selector => 1);
      if Served = Rose.Capabilities.Null_Capability then
         return Fail ("trellis didn't start on a screen");
      end if;
      Rose.Interfaces.Screens.Display.Client.Open (Display, Served);

      declare
         Root_Buffer  : Rose.Interfaces.Storage.Region_Access
           .Region_Access_Object'Class := Root.Get_Buffer;
         Root_Address : constant System.Address :=
                          Rose.Shared_Regions.Map (Root_Buffer);
         Screen       : Pixel_Array with Import, Address => Root_Address;

         function Marked
           (X, Y   : Integer;
            Colour : Word_32)
            return Natural;
         --  The pixels that aren't Colour within a cursor's reach of X, Y.

         function Marked_Anywhere (Colour : Word_32) return Natural;
         --  The pixels that aren't Colour on the whole screen.

         ------------
         -- Marked --
         ------------

         function Marked
           (X, Y   : Integer;
            Colour : Word_32)
            return Natural
         is
            Reach : constant := 48;
            Count : Natural := 0;
         begin
            for Row in Integer'Max (0, Y - Reach)
              .. Integer'Min (Height - 1, Y + Reach)
            loop
               for Col in Integer'Max (0, X - Reach)
                 .. Integer'Min (Width - 1, X + Reach)
               loop
                  if Screen (Row * Width + Col) /= Colour then
                     Count := Count + 1;
                  end if;
               end loop;
            end loop;
            return Count;
         end Marked;

         ---------------------
         -- Marked_Anywhere --
         ---------------------

         function Marked_Anywhere (Colour : Word_32) return Natural is
            Count : Natural := 0;
         begin
            for Pixel of Screen loop
               if Pixel /= Colour then
                  Count := Count + 1;
               end if;
            end loop;
            return Count;
         end Marked_Anywhere;

         Surface : Surface_Class := Display.Create_Surface (1, 1);
         Count   : Natural;
      begin
         if not Next_Event
           (Surface, Rose.Surface_Events.Focus_Event, 1, 0)
         then
            Passed := Fail ("the window on the screen wasn't focused");
         end if;

         --  Step 12: the rose at the pointer, which starts in the middle
         --  of the screen, over a surface that hasn't chosen a cursor.

         Draw (Surface, 0, 0, Width, Height, Drawn);
         Count := Marked (Width / 2, Height / 2, Drawn);
         if Count = 0 then
            Passed := Fail ("no cursor at the pointer");
         elsif Marked_Anywhere (Drawn) /= Count then
            Passed := Fail ("the cursor isn't only at the pointer");
         end if;

         --  Step 13: the cursor follows the pointer, and what was under
         --  it comes back.

         if Passed then
            Root.Inject (Rose.Surface_Events.Pointer_Event, 20, 30, 0);
            if not Next_Event
              (Surface, Rose.Surface_Events.Pointer_Event, 20, 30)
            then
               Passed := Fail ("the pointer didn't reach the window");
            elsif Marked (Width / 2, Height / 2, Drawn) /= 0 then
               Passed := Fail ("the cursor's old place wasn't put back");
            elsif Marked (20, 30, Drawn) = 0
              or else Marked_Anywhere (Drawn) /= Marked (20, 30, Drawn)
            then
               Passed := Fail ("the cursor didn't follow the pointer");
            end if;
         end if;

         --  Step 14: a surface's choice of cursor is drawn over it.

         if Passed then
            Surface.Set_Cursor (Rose.Interfaces.Screens.Surface.Text);
            Count := Marked (20, 30, Drawn);
            if Count /= Text_Pixels
              or else Marked_Anywhere (Drawn) /= Count
            then
               Passed := Fail
                 ("the Text cursor has" & Natural'Image (Count)
                  & " pixels");
            end if;
         end if;

         --  Step 15: a trellis nested in a surface of this one draws no
         --  cursor, and the pointer reaches its surface through both.

         if Passed then
            declare
               Inner_Served  : Rose.Capabilities.Capability;
               Inner_Control : Rose.Capabilities.Capability;
               Inner         : Rose.Interfaces.Screens.Display.Client
                 .Display_Client;
            begin
               Start_Trellis
                 (Surface.Surface_Cap, In_Bank, Inner_Served, Inner_Control);
               if Inner_Served = Rose.Capabilities.Null_Capability then
                  Passed := Fail ("nested trellis didn't start");
               else
                  Rose.Interfaces.Screens.Display.Client.Open
                    (Inner, Inner_Served);
                  declare
                     Nested : Surface_Class := Inner.Create_Surface (1, 1);
                  begin
                     Draw (Nested, 0, 0, Width, Height, Other);
                     Root.Inject
                       (Rose.Surface_Events.Pointer_Event, 100, 50, 0);
                     if not Next_Event
                       (Nested, Rose.Surface_Events.Focus_Event, 1, 0)
                       or else not Next_Event
                         (Nested, Rose.Surface_Events.Pointer_Event, 100, 50)
                     then
                        Passed :=
                          Fail ("the pointer didn't reach the nested surface");
                     elsif Marked (100, 50, Other) /= Text_Pixels
                       or else Marked_Anywhere (Other) /= Text_Pixels
                     then
                        Passed := Fail ("the nested trellis drew a cursor");
                     end if;
                  end;
               end if;
            end;
         end if;

         Rose.Shared_Regions.Unmap (Root_Address);
      end;

      return Passed;
   end Cursor_Test;

   ------------------
   -- Display_Test --
   ------------------

   function Display_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
                    Tests.Registry.Own_Bank_Client.all;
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

      if not Tests.Registry.Has_Command ("memory_surface")
        or else not Tests.Registry.Has_Command ("trellis")
      then
         Ada.Text_IO.Put (" (skipped: no display)");
         Test_Bank.Destroy;
         return True;
      end if;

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
         Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                      renames Tests.Registry.Launcher ("memory_surface").all;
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

                  --  Step 16: a new surface takes the focus (#584).

                  if Passed
                    and then not Next_Event
                      (Surface, Rose.Surface_Events.Focus_Event, 1, 0)
                  then
                     Passed := Fail ("a new surface didn't take the focus");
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

                  --  Step 8: the pointer, the wheel and keys reach the
                  --  surface, in the order they came. The surface has the
                  --  whole root, so the pointer's place in it is its place
                  --  on the root, which Get_Pointer gives as well (#589).

                  if Passed then
                     Root.Inject (Rose.Surface_Events.Pointer_Event, 5, 6, 0);
                     Root.Inject (Rose.Surface_Events.Wheel_Event, 1, 0, 0);
                     Root.Inject (Rose.Surface_Events.Key_Event, 16#62#, 0, 0);
                     if not Next_Event
                       (Surface, Rose.Surface_Events.Pointer_Event, 5, 6)
                     then
                        Passed := Fail ("the pointer didn't come first");
                     elsif not Next_Event
                       (Surface, Rose.Surface_Events.Wheel_Event, 1, 0)
                     then
                        Passed := Fail ("the wheel didn't come second");
                     elsif not Next_Event
                       (Surface, Rose.Surface_Events.Key_Event, 16#62#, 0)
                     then
                        Passed := Fail ("the key didn't come third");
                     elsif not Pointer_Is (Surface, True, 5, 6, 0) then
                        Passed :=
                          Fail ("Get_Pointer is wrong over the surface");
                     end if;
                  end if;

                  Before := Regions;

                  --  Step 5: a second surface goes in front of the
                  --  first, as the master, on the left (#1474), and the
                  --  first, on the right, is told its new size.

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
                           Half, Height)
                        then
                           Passed := Fail ("no Size event for the split");
                        elsif W1 /= Half or else H1 /= Height
                          or else W2 /= Half or else H2 /= Height
                        then
                           Passed := Fail ("the halves aren't half the root");
                        elsif Display.Surface_Count /= 2 then
                           Passed := Fail ("the display doesn't count two");
                        end if;

                        --  Step 17: the second surface takes the focus
                        --  from the first, and the keys go to it alone.

                        if Passed then
                           Root.Inject
                             (Rose.Surface_Events.Key_Event, 16#64#, 0, 0);
                           if not Next_Event
                             (Surface, Rose.Surface_Events.Focus_Event, 0, 0)
                           then
                              Passed :=
                                Fail ("the first didn't lose the focus");
                           elsif not Next_Event
                             (Second, Rose.Surface_Events.Focus_Event, 1, 0)
                             or else not Next_Event
                               (Second, Rose.Surface_Events.Key_Event,
                                16#64#, 0)
                           then
                              Passed :=
                                Fail ("the key didn't go to the second");
                           end if;
                        end if;

                        --  Step 6: damage from the first surface's old
                        --  buffer is ignored, until it asks for the new
                        --  one.

                        if Passed then
                           Surface.Damage (10, 10, 20, 20);
                           if At_Root (Right_X + 15, 15)
                             /= Weave (Right_X + 15, 15)
                           then
                              Passed :=
                                Fail ("damage from the old buffer was drawn");
                           end if;
                        end if;

                        During := Regions;

                        if Passed then
                           Draw (Surface, 0, 0, 5, 5, Drawn);
                           Draw (Second, 0, 0, 5, 5, Other);
                           if At_Root (Right_X + 2, 2) /= Drawn
                             or else At_Root (2, 2) /= Other
                           then
                              Passed := Fail ("the halves aren't drawn");
                           elsif At_Root (10, 10) /= Weave (10, 10) then
                              Passed := Fail ("too much of a half is drawn");
                           end if;
                        end if;

                        --  Step 11: the pointer goes to the surface that
                        --  it is over, in that surface's pixels. A button
                        --  that goes down over a surface grabs the pointer
                        --  for it until every button is up: the surface is
                        --  told of the pointer past its own edge, and the
                        --  other surface isn't told.

                        if Passed then
                           Root.Inject
                             (Rose.Surface_Events.Pointer_Event, 7, 9, 0);
                           if not Next_Event
                             (Second, Rose.Surface_Events.Pointer_Event, 7, 9)
                           then
                              Passed :=
                                Fail ("the pointer didn't reach the second");
                           end if;
                        end if;

                        if Passed then
                           Root.Inject
                             (Rose.Surface_Events.Pointer_Event,
                              Right_X + 5, 5, 1);
                           Root.Inject
                             (Rose.Surface_Events.Pointer_Event, 8, 9, 1);
                           if not Next_Event
                             (Surface, Rose.Surface_Events.Focus_Event, 1, 0)
                           then
                              Passed :=
                                Fail ("a press didn't give the focus");
                           elsif not Next_Event
                             (Surface, Rose.Surface_Events.Pointer_Event, 5, 5)
                             or else not Next_Event
                               (Surface, Rose.Surface_Events.Pointer_Event,
                                Minus_Right_X + 8, 9)
                           then
                              Passed :=
                                Fail ("the grab didn't keep the pointer");
                           elsif not Pointer_Is
                             (Surface, True, 8 - Right_X, 9, 1)
                           then
                              Passed :=
                                Fail ("Get_Pointer is wrong in a grab");
                           end if;
                        end if;

                        if Passed then
                           Root.Inject
                             (Rose.Surface_Events.Pointer_Event, 8, 10, 0);
                           Root.Inject
                             (Rose.Surface_Events.Pointer_Event, 9, 9, 0);
                           if not Next_Event
                             (Surface, Rose.Surface_Events.Pointer_Event,
                              Minus_Right_X + 8, 10)
                           then
                              Passed :=
                                Fail ("the grab's release wasn't given");
                           elsif not Next_Event
                             (Second, Rose.Surface_Events.Focus_Event, 0, 0)
                             or else not Next_Event
                               (Second, Rose.Surface_Events.Pointer_Event,
                                9, 9)
                           then
                              Passed :=
                                Fail ("the second had the pointer in a grab");
                           elsif not Pointer_Is (Second, True, 9, 9, 0)
                             or else not Pointer_Is (Surface, False, 0, 0, 0)
                           then
                              Passed :=
                                Fail ("Get_Pointer is wrong after the grab");
                           end if;
                        end if;

                        --  Step 18: the keys follow the focus to the first
                        --  surface. The wheel, over the second, goes there
                        --  and doesn't move the focus.

                        if Passed then
                           Root.Inject
                             (Rose.Surface_Events.Wheel_Event, 1, 0, 0);
                           Root.Inject
                             (Rose.Surface_Events.Key_Event, 16#65#, 0, 0);
                           if not Next_Event
                             (Second, Rose.Surface_Events.Wheel_Event, 1, 0)
                           then
                              Passed :=
                                Fail ("the wheel didn't go to the second");
                           elsif not Next_Event
                             (Surface, Rose.Surface_Events.Key_Event,
                              16#65#, 0)
                           then
                              Passed :=
                                Fail ("the key didn't follow the focus");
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

                  --  A split comes and goes again.

                  if Passed then
                     declare
                        Second : Surface_Class :=
                                   Display.Create_Surface (10, 10);
                     begin
                        Second.Release;
                        if not Next_Event
                          (Surface, Rose.Surface_Events.Size_Event,
                           Half, Height)
                          or else not Next_Event
                            (Surface, Rose.Surface_Events.Focus_Event, 0, 0)
                        then
                           Passed := Fail ("the split didn't come");

                        --  Step 19: when the focused surface goes, the
                        --  one left takes the focus.

                        elsif not Next_Event
                          (Surface, Rose.Surface_Events.Size_Event,
                           Width, Height)
                          or else not Next_Event
                            (Surface, Rose.Surface_Events.Focus_Event, 1, 0)
                        then
                           Passed := Fail ("the split didn't go");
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
                                    Half, Height)
                                   or else not Next_Event
                                     (Surface,
                                      Rose.Surface_Events.Focus_Event, 0, 0)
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
                                   or else not Next_Event
                                     (Surface,
                                      Rose.Surface_Events.Focus_Event, 1, 0)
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
                  --
                  --  The nested trellis maps its surface's buffer as its
                  --  root, so it is in a bank of its own, which goes
                  --  before the surface does. Otherwise it would go on
                  --  mapping a released buffer until the test's bank goes,
                  --  and a checkpoint taken meanwhile would have a segment
                  --  on a region that the store no longer has (#1268).

                  if Passed then
                     declare
                        Outer_Bank    : Rose.Interfaces.Storage.Bank.Client
                          .Bank_Client :=
                            Rose.Interfaces.Storage.Bank.Client.From_Cap
                              (In_Bank);
                        Inner_Bank    : Rose.Interfaces.Storage.Bank
                          .Bank_Object'Class :=
                            Outer_Bank.Create_Sub_Bank (0, 0);
                        Inner_Served  : Rose.Capabilities.Capability;
                        Inner_Control : Rose.Capabilities.Capability;
                        Inner         : Rose.Interfaces.Screens.Display
                          .Client.Display_Client;
                     begin
                        Start_Trellis
                          (Surface.Surface_Cap, Inner_Bank.Bank_Cap,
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

                              --  Step 20: the nested surface has its
                              --  trellis's focus, loses it when another
                              --  surface of the outer trellis takes it
                              --  from the root, and has it back when that
                              --  one goes.

                              if Passed
                                and then not Next_Event
                                  (Nested, Rose.Surface_Events.Focus_Event,
                                   1, 0)
                              then
                                 Passed :=
                                   Fail ("the nested surface wasn't focused");
                              end if;

                              if Passed then
                                 declare
                                    Beside : Surface_Class :=
                                               Display.Create_Surface (1, 1);
                                 begin
                                    if not Next_Event
                                      (Nested,
                                       Rose.Surface_Events.Size_Event,
                                       Half, Height)
                                      or else not Next_Event
                                        (Nested,
                                         Rose.Surface_Events.Focus_Event,
                                         0, 0)
                                    then
                                       Passed := Fail
                                         ("the nested surface kept the focus");
                                    end if;
                                    Beside.Release;
                                 end;
                              end if;

                              if Passed
                                and then
                                  (not Next_Event
                                     (Nested, Rose.Surface_Events.Size_Event,
                                      Width, Height)
                                   or else not Next_Event
                                     (Nested,
                                      Rose.Surface_Events.Focus_Event, 1, 0))
                              then
                                 Passed := Fail
                                   ("the nested surface didn't get the focus"
                                    & " back");
                              end if;
                           end;
                        end if;
                        Inner_Bank.Destroy;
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

      if Passed then
         Passed := Cursor_Test (In_Bank);
      end if;

      if Passed then
         Passed := Workspaces_Test (In_Bank);
      end if;

      if Passed then
         Passed := Scripts_Takeover_Test (In_Bank);
      end if;

      if Passed then
         Passed := Toolbar_Test (In_Bank);
      end if;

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

   -----------------------
   -- Library_Role_Test --
   -----------------------

   function Library_Role_Test return Boolean is
      use Ada.Streams;
      Path     : constant String :=
                   "//library/language-leander/modules/Prelude.hs";
      Expected : constant String := "module Prelude";
      File     : Ada.Streams.Stream_IO.File_Type;
      Buffer   : Stream_Element_Array (1 .. 1024);
      Last     : Stream_Element_Offset;
   begin
      Ada.Text_IO.Put ("Library role test");

      if Tests.Registry.Leander_Library
        = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory for Language.Leander_Library");
      end if;

      --  The Prelude's module line may come after a comment.

      Ada.Streams.Stream_IO.Open
        (File, Ada.Streams.Stream_IO.In_File, Path);
      Ada.Streams.Stream_IO.Read (File, Buffer, Last);
      Ada.Streams.Stream_IO.Close (File);

      for Start in Buffer'First .. Last - Expected'Length + 1 loop
         declare
            Found : Boolean := True;
         begin
            for I in Expected'Range loop
               if Character'Val
                 (Buffer (Start + Stream_Element_Offset (I - Expected'First)))
                 /= Expected (I)
               then
                  Found := False;
                  exit;
               end if;
            end loop;
            if Found then
               return True;
            end if;
         end;
      end loop;

      return Fail (Path & " has no " & Expected);
   exception
      when Ada.IO_Exceptions.Name_Error =>
         return Fail ("no " & Path);
   end Library_Role_Test;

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

   ----------------
   -- Pointer_Is --
   ----------------

   function Pointer_Is
     (Surface : in out Surface_Class;
      Over    : Boolean;
      X, Y    : Interfaces.Integer_32;
      Buttons : Word)
      return Boolean
   is
      Got_Over    : Boolean;
      Got_X       : Interfaces.Integer_32;
      Got_Y       : Interfaces.Integer_32;
      Got_Buttons : Word;
   begin
      Surface.Get_Pointer (Got_Over, Got_X, Got_Y, Got_Buttons);
      return Got_Over = Over
        and then Got_X = X
        and then Got_Y = Y
        and then Got_Buttons = Buttons;
   end Pointer_Is;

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
        .Replacer_Client renames
          Tests.Registry.Replacer_Client.all;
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
         Trellis     : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                         renames Tests.Registry.Launcher ("trellis").all;
         New_Version : Rose.Capabilities.Capability;
         Served      : Rose.Capabilities.Capability;
         Lock        : Rose.Capabilities.Capability;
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
                  Leander_Library => Null_Cap,
                  Root            => Null_Cap,
                  Settings        => Null_Cap,
                  Served          => Served,
                  Lock            => Lock,
                  Control         => New_Control,
                  Previous        => Control);
               if Lock /= Null_Cap then
                  Rose.System_Calls.Delete_Cap (Lock);
               end if;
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

   ---------------------------
   -- Scripts_Takeover_Test --
   ---------------------------

   function Scripts_Takeover_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean
   is
      use Ada.Streams;
      use Rose.Surface_Events;
      use type Ada.Calendar.Time;

      package Directory_Client renames
        Rose.Interfaces.Files.Writable_Directory.Client;

      subtype Directory_Class is
        Rose.Interfaces.Files.Writable_Directory
          .Writable_Directory_Object'Class;

      LF : constant Character := Character'Val (10);

      Wide_Script : constant String :=
        "module Layouts.Wide where" & LF
        & "import Trellis" & LF
        & "import qualified Trellis.Host as Host" & LF
        & "-- The master along the top, ratio hundredths of the height, and"
        & LF
        & "-- the others side by side below it." & LF
        & "wide :: Layout" & LF
        & "wide env x y w h n" & LF
        & "  | n == 0 = []" & LF
        & "  | n == 1 = [(1, x, y, w, h)]" & LF
        & "  | otherwise =" & LF
        & "      (1, x, y, w, top)" & LF
        & "        : [ (i, x + (i - 2) * (each + 4), y + top + 4, each," & LF
        & "             h - top - 4)" & LF
        & "          | i <- [2 .. n] ]" & LF
        & "  where" & LF
        & "    top  = ((h - 4) * parameter env ""ratio"" 50) `quot` 100" & LF
        & "    each = (w - (n - 2) * 4) `quot` (n - 1)" & LF
        & "hostWide :: Host.Layout" & LF
        & "hostWide = layout wide" & LF
        & "foreign export skit ""wide"" hostWide :: Host.Layout" & LF;

      function Top (Ratio : Natural) return Word is
        (Word ((Height - Gutter) * Ratio / 100));
      --  The height of wide's master at Ratio.

      function Bottom (Ratio : Natural) return Word is
        (Word (Height) - Top (Ratio) - Gutter);
      --  The height of the window below it.

      Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                   renames Tests.Registry.Launcher ("memory_surface").all;
      Settings : Directory_Client.Writable_Directory_Client;
      Root     : Rose.Interfaces.Screens.Test_Surface.Client
        .Test_Surface_Client;
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
      Display  : Rose.Interfaces.Screens.Display.Client.Display_Client;
      Passed   : Boolean := True;

      procedure Chord (Code : Word);
      --  Type Code with Control and Alt, as the root's keyboard.

      function Resized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean;
      --  True if one of Surface's next few events is a Size event for W
      --  by H, and Get_Size agrees. The events before it, such as focus
      --  events, are read and left.

      function Bytes (Item : String) return Stream_Element_Array;
      --  Item, as bytes.

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : String);
      --  Make a file Name in Directory that holds Data.

      -----------
      -- Bytes --
      -----------

      function Bytes (Item : String) return Stream_Element_Array is
         Result : Stream_Element_Array (1 .. Item'Length);
      begin
         for I in Item'Range loop
            Result (Stream_Element_Offset (I - Item'First + 1)) :=
              Character'Pos (Item (I));
         end loop;
         return Result;
      end Bytes;

      -----------
      -- Chord --
      -----------

      procedure Chord (Code : Word) is
      begin
         Root.Inject (Key_Event, Code, Rose.Keys.Control + Rose.Keys.Alt, 0);
      end Chord;

      -------------
      -- Resized --
      -------------

      function Resized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean
      is
         Events : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Surface.Events;
         Buffer : Stream_Element_Array (1 .. Event_Bytes);
         Last   : Stream_Element_Offset;
         Got_W  : Word;
         Got_H  : Word;
      begin
         for Event in 1 .. 8 loop
            Events.Read (Buffer, Last);
            exit when Last /= Buffer'Last;
            if Word_At (Buffer, 1) = Size_Event
              and then Word_At (Buffer, 5) = Word_32 (W)
              and then Word_At (Buffer, 9) = Word_32 (H)
            then
               Surface.Get_Size (Got_W, Got_H);
               return Got_W = W and then Got_H = H;
            end if;
         end loop;
         return False;
      end Resized;

      -----------
      -- Write --
      -----------

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : String)
      is
         File : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class := Directory.Create_File (Name);
      begin
         Tests.Files.Append (File, Bytes (Data));
         Rose.Interfaces.Files.Writable_File.Client.Close
           (Rose.Interfaces.Files.Writable_File.Client
              .Writable_File_Client (File));
      end Write;

      Started    : Ada.Calendar.Time;
      Start_Time : Duration;

   begin
      if Tests.Registry.Replacer = Rose.Capabilities.Null_Capability
        or else Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability
        or else Tests.Registry.Leander_Library
          = Rose.Capabilities.Null_Capability
        or else Tests.Registry.Clock = Rose.Capabilities.Null_Capability
      then
         Ada.Text_IO.Put
           (" (scripts not taken over: no Replacer, cap sets, Leander or"
            & " clock)");
         return True;
      end if;

      if not Rose.Clock.Is_Open then
         Rose.Clock.Open (Tests.Registry.Clock);
      end if;

      --  The settings: layouts, tall then wide, and a script with wide,
      --  which trellis doesn't have built in. The keys are the built-in
      --  ones.

      Settings.Open (Tests.Registry.Launch_Directory (In_Bank));
      if Settings.Writable_Directory_Cap
        = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory server");
      end if;

      Write (Settings, "layouts", "tall wide" & LF);
      declare
         Scripts : Directory_Class := Settings.Create_Directory ("scripts");
         Layouts : Directory_Class := Scripts.Create_Directory ("layouts");
      begin
         Write (Layouts, "wide", Wide_Script);
         Directory_Client.Close
           (Directory_Client.Writable_Directory_Client (Layouts));
         Directory_Client.Close
           (Directory_Client.Writable_Directory_Client (Scripts));
      end;

      declare
         Process : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
      begin
         Rose.Interfaces.Screens.Test_Surface.Client.Open
           (Root, Process.Published_Interface);
         Started := Ada.Calendar.Clock;
         Start_Trellis
           (Root.Surface_Cap, In_Bank, Served, Control,
            Settings => Settings.Tree_Cap);
         Start_Time := Ada.Calendar.Clock - Started;

         if Served = Rose.Capabilities.Null_Capability
           or else Control = Rose.Capabilities.Null_Capability
         then
            return Fail ("trellis didn't start with scripts");
         end if;
         Rose.Interfaces.Screens.Display.Client.Open (Display, Served);

         declare
            B : Surface_Class := Display.Create_Surface (1, 1);
            A : Surface_Class := Display.Create_Surface (1, 1);
         begin

            --  Step 28: A, the newer, is tall's master, on the left, and
            --  B is on the right.

            declare
               W, H : Word;
            begin
               A.Get_Size (W, H);
               if W /= Half or else H /= Height
                 or else not Resized (B, Half, Height)
               then
                  Passed := Fail ("tall didn't place the two surfaces");
               end if;
            end;

            --  Step 29: Ctrl+Alt+Space goes to the script's wide, which
            --  gives A the top, and B the bottom; Ctrl+Alt+] gives the
            --  master a twentieth more, as the workspace's ratio.

            if Passed then
               Chord (Character'Pos (' '));
               if not Resized (A, Width, Top (50))
                 or else not Resized (B, Width, Bottom (50))
               then
                  Passed := Fail ("Ctrl+Alt+Space didn't go to wide");
               end if;
            end if;

            if Passed then
               Chord (Character'Pos (']'));
               if not Resized (A, Width, Top (55))
                 or else not Resized (B, Width, Bottom (55))
               then
                  Passed := Fail ("Ctrl+Alt+] didn't change wide's ratio");
               end if;
            end if;

            --  Step 30: a new version takes over, and loads the script
            --  into a handle of its own (ADR 0065, #1478). The surfaces
            --  keep their sizes, and Ctrl+Alt+] lays them out with wide
            --  from the ratio that came through the handover: the new
            --  version has the script, the workspace's layout and its
            --  parameter.

            if Passed then
               declare
                  W, H : Word;
                  Took : Duration;
               begin
                  Started := Ada.Calendar.Clock;
                  if not Replace_Trellis (Control) then
                     Passed := Fail ("the new version didn't take over");
                  else
                     Took := Ada.Calendar.Clock - Started;
                     Ada.Text_IO.Put
                       (" (start" & Natural'Image (Natural (Start_Time * 10))
                        & " ds, takeover"
                        & Natural'Image (Natural (Took * 10)) & " ds)");
                     A.Get_Size (W, H);
                     if W /= Width or else H /= Top (55) then
                        Passed := Fail ("the handover changed A's size");
                     else
                        B.Get_Size (W, H);
                        if W /= Width or else H /= Bottom (55) then
                           Passed := Fail ("the handover changed B's size");
                        end if;
                     end if;
                  end if;
               end;
            end if;

            if Passed then
               Chord (Character'Pos (']'));
               if not Resized (A, Width, Top (60))
                 or else not Resized (B, Width, Bottom (60))
               then
                  Passed := Fail
                    ("the new version didn't lay out with the script");
               end if;
            end if;

            A.Release;
            B.Release;
         end;

         Rose.Interfaces.Screens.Display.Client.Close (Display);
         Rose.Interfaces.Screens.Test_Surface.Client.Close (Root);
         Rose.Interfaces.Processes.Process_Control.Client.Close
           (Rose.Interfaces.Processes.Process_Control.Client
              .Process_Control_Client (Process));
      end;

      Directory_Client.Close (Settings);
      return Passed;
   end Scripts_Takeover_Test;

   -------------------
   -- Start_Trellis --
   -------------------

   procedure Start_Trellis
     (Root     : Rose.Capabilities.Capability;
      In_Bank  : Rose.Capabilities.Capability;
      Served   : out Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability;
      Selector : Natural := 0;
      Settings : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability)
   is
      Trellis : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
                  Tests.Registry.Launcher ("trellis").all;
      Lock    : Rose.Capabilities.Capability;
   begin
      Rose.Core.Trellis_Client.Call
        (Endpoint        => Trellis.Launch_Command (In_Bank),
         Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
         Create_Signal   => Rose.System_Calls.Create_Signal_Capability,
         Cap_Set_Service => Tests.Registry.Cap_Sets,
         Leander_Library => Tests.Registry.Leander_Library,
         Root            => Root,
         Root_Selector   => Selector,
         Settings        => Settings,
         Served          => Served,
         Lock            => Lock,
         Control         => Control);

      --  The display's lock is the console's (#507), and isn't tested
      --  here: it locks only at a restore.

      if Lock /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Lock);
      end if;
   end Start_Trellis;

   ------------------
   -- Toolbar_Test --
   ------------------

   function Toolbar_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean
   is
      use Ada.Streams;
      use Rose.Surface_Events;
      use all type Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;

      package Directory_Client renames
        Rose.Interfaces.Files.Writable_Directory.Client;

      package Toolbar_Client renames
        Rose.Interfaces.Screens.Toolbar_Display.Client;

      subtype Directory_Class is
        Rose.Interfaces.Files.Writable_Directory
          .Writable_Directory_Object'Class;

      LF : constant Character := Character'Val (10);

      Low_Strip  : constant := 24;
      High_Strip : constant := 40;
      --  The strip's height: from the settings at start, along the
      --  bottom, and after they change, along the top.

      Low_Tiles  : constant := Height - Low_Strip - Gutter;
      High_Tiles : constant := Height - High_Strip - Gutter;
      --  The tiles' height beside each.

      Clock_Width : constant := 48;
      Fill_Width  : constant := Width - Clock_Width - Gutter;
      --  A surface at the right end, and the most that the left end then
      --  has room for.

      Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class
                   renames Tests.Registry.Launcher ("memory_surface").all;
      Settings : Directory_Client.Writable_Directory_Client;
      Root     : Rose.Interfaces.Screens.Test_Surface.Client
        .Test_Surface_Client;
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
      Display  : Rose.Interfaces.Screens.Display.Client.Display_Client;
      Bar      : Toolbar_Client.Toolbar_Display_Client;
      Passed   : Boolean := True;

      function Bytes (Item : String) return Stream_Element_Array;
      --  Item, as bytes.

      procedure Chord (Code : Word);
      --  Type Code with Control and Alt, as the root's keyboard.

      function Refused
        (W      : Word;
         At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
         return Boolean;
      --  True if a toolbar surface W wide at At_End is refused. One that
      --  isn't is released.

      function Sized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean;
      --  True if one of Surface's next few events is a Size event for W
      --  by H, and Get_Size agrees. The events before it are read and
      --  left.

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : String);
      --  Make a file Name in Directory that holds Data.

      -----------
      -- Bytes --
      -----------

      function Bytes (Item : String) return Stream_Element_Array is
         Result : Stream_Element_Array (1 .. Item'Length);
      begin
         for I in Item'Range loop
            Result (Stream_Element_Offset (I - Item'First + 1)) :=
              Character'Pos (Item (I));
         end loop;
         return Result;
      end Bytes;

      -----------
      -- Chord --
      -----------

      procedure Chord (Code : Word) is
      begin
         Root.Inject (Key_Event, Code, Rose.Keys.Control + Rose.Keys.Alt, 0);
      end Chord;

      -------------
      -- Refused --
      -------------

      function Refused
        (W      : Word;
         At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
         return Boolean
      is
      begin
         declare
            Surface : Surface_Class := Bar.Create_Toolbar_Surface (W, At_End);
         begin
            Surface.Release;
            return False;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            return True;
      end Refused;

      -----------
      -- Sized --
      -----------

      function Sized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean
      is
         Events : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Surface.Events;
         Buffer : Stream_Element_Array (1 .. Event_Bytes);
         Last   : Stream_Element_Offset;
         Got_W  : Word;
         Got_H  : Word;
      begin
         for Event in 1 .. 8 loop
            Events.Read (Buffer, Last);
            exit when Last /= Buffer'Last;
            if Word_At (Buffer, 1) = Size_Event
              and then Word_At (Buffer, 5) = Word_32 (W)
              and then Word_At (Buffer, 9) = Word_32 (H)
            then
               Surface.Get_Size (Got_W, Got_H);
               return Got_W = W and then Got_H = H;
            end if;
         end loop;
         return False;
      end Sized;

      -----------
      -- Write --
      -----------

      procedure Write
        (Directory : in out Directory_Class;
         Name      : String;
         Data      : String)
      is
         File : Rose.Interfaces.Files.Writable_File
           .Writable_File_Object'Class := Directory.Create_File (Name);
      begin
         Tests.Files.Append (File, Bytes (Data));
         Rose.Interfaces.Files.Writable_File.Client.Close
           (Rose.Interfaces.Files.Writable_File.Client
              .Writable_File_Client (File));
      end Write;

   begin
      Settings.Open (Tests.Registry.Launch_Directory (In_Bank));
      if Settings.Writable_Directory_Cap
        = Rose.Capabilities.Null_Capability
      then
         return Fail ("no directory server");
      end if;

      declare
         Toolbar : Directory_Class := Settings.Create_Directory ("toolbar");
         Process : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
      begin
         Write (Toolbar, "edge", "bottom" & LF);
         Write (Toolbar, "height", "24" & LF);

         Rose.Interfaces.Screens.Test_Surface.Client.Open
           (Root, Process.Published_Interface);
         Start_Trellis
           (Root.Surface_Cap, In_Bank, Served, Control,
            Settings => Settings.Tree_Cap);

         if Served = Rose.Capabilities.Null_Capability
           or else Control = Rose.Capabilities.Null_Capability
         then
            Passed := Fail ("trellis didn't start for the toolbar");
         else
            Rose.Interfaces.Screens.Display.Client.Open (Display, Served);
            Toolbar_Client.Open (Bar, Served);

            declare
               Root_Buffer  : Rose.Interfaces.Storage.Region_Access
                 .Region_Access_Object'Class := Root.Get_Buffer;
               Root_Address : constant System.Address :=
                                Rose.Shared_Regions.Map (Root_Buffer);
               Screen       : Pixel_Array
                 with Import, Address => Root_Address;

               A : Surface_Class := Display.Create_Surface (1, 1);
               T : Surface_Class :=
                     Bar.Create_Toolbar_Surface (Clock_Width, Right);
               W, H : Word;
            begin

               --  Step 31: A is first alone, with the focus. T takes the
               --  strip along the bottom, the settings' 24 pixels high and
               --  as wide as it asked, at the right end; A has the rest
               --  above it and its gutter, and keeps the focus (ADR 0058,
               --  sections 1 and 2). The rest of the strip, and the gutter,
               --  show the background.

               T.Get_Size (W, H);
               if not Next_Event (A, Focus_Event, 1, 0)
                 or else not Sized (A, Width, Low_Tiles)
               then
                  Passed := Fail ("the strip didn't take the bottom");
               elsif W /= Clock_Width or else H /= Low_Strip then
                  Passed := Fail ("the toolbar surface's size is wrong");
               else
                  Draw (T, 0, 0, Clock_Width, Low_Strip, Drawn);
                  Draw (A, 0, 0, Width, Low_Tiles, Other);
                  if Screen (Width * Height - 1) /= Drawn
                    or else Screen ((Height - Low_Strip) * Width
                                    + Width - Clock_Width) /= Drawn
                  then
                     Passed := Fail ("the toolbar surface isn't bottom right");
                  elsif Screen ((Height - 1) * Width + 10)
                    /= Weave (10, Height - 1)
                  then
                     Passed := Fail ("the strip isn't the background");
                  elsif Screen ((Low_Tiles + 1) * Width + 10)
                    /= Weave (10, Low_Tiles + 1)
                  then
                     Passed := Fail ("the gutter isn't the background");
                  elsif Screen ((Low_Tiles - 1) * Width + 10) /= Other then
                     Passed := Fail ("the tile doesn't reach the gutter");
                  end if;
               end if;

               --  Step 32: a key goes to A. A button going down over T
               --  gives it the keys, and A loses the focus; T has the
               --  pointer's events in its own pixels, and the next key.

               if Passed then
                  Root.Inject (Key_Event, 16#78#, 0, 0);
                  Root.Inject (Pointer_Event, Width - 8, Height - 8, 1);
                  Root.Inject (Pointer_Event, Width - 8, Height - 8, 0);
                  Root.Inject (Key_Event, 16#79#, 0, 0);
                  if not Next_Event (A, Key_Event, 16#78#, 0)
                    or else not Next_Event (A, Focus_Event, 0, 0)
                  then
                     Passed := Fail ("the click didn't take A's focus");
                  elsif not Next_Event (T, Focus_Event, 1, 0)
                    or else not Next_Event
                      (T, Pointer_Event, Clock_Width - 8, Low_Strip - 8)
                    or else not Next_Event
                      (T, Pointer_Event, Clock_Width - 8, Low_Strip - 8)
                  then
                     Passed := Fail ("the click didn't reach T");
                  elsif not Next_Event (T, Key_Event, 16#79#, 0) then
                     Passed := Fail ("the key didn't follow the click");
                  end if;
               end if;

               --  Step 33: Ctrl+Alt+W asks T's client to close it, since T
               --  has the keys. Ctrl+Alt+Down moves the focus on the
               --  workspace, and gives the keys back to A.

               if Passed then
                  Chord (Character'Pos ('w'));
                  Chord (Rose.Keys.Down);
                  if not Next_Event (T, Close_Event, 0, 0) then
                     Passed := Fail ("Ctrl+Alt+W didn't ask T to close");
                  elsif not Next_Event (T, Focus_Event, 0, 0)
                    or else not Next_Event (A, Focus_Event, 1, 0)
                  then
                     Passed := Fail ("Ctrl+Alt+Down didn't give A the keys");
                  end if;
               end if;

               --  Step 34: a width of 0 is refused, as is one that the
               --  strip hasn't room for. One that fits exactly goes at the
               --  left end, and then the strip is full.

               if Passed then
                  if not Refused (0, Left) then
                     Passed := Fail ("a width of 0 wasn't refused");
                  elsif not Refused (Fill_Width + 1, Left) then
                     Passed := Fail ("a width with no room wasn't refused");
                  end if;
               end if;

               if Passed then
                  declare
                     L : Surface_Class :=
                           Bar.Create_Toolbar_Surface (Fill_Width, Left);
                  begin
                     L.Get_Size (W, H);
                     if W /= Fill_Width or else H /= Low_Strip then
                        Passed := Fail ("the left surface's size is wrong");
                     elsif not Refused (1, Right) then
                        Passed := Fail ("a full strip took another");
                     else
                        Draw (L, 0, 0, Fill_Width, Low_Strip, Other);
                        if Screen ((Height - 1) * Width) /= Other then
                           Passed := Fail ("the left surface isn't left");
                        end if;
                     end if;

                     --  Step 35: the settings change to 40 pixels along
                     --  the top, and Ctrl+Alt+Q reads them again: the strip
                     --  moves at once, T and L take its height, and A the
                     --  rest below it (ADR 0058, section 5).

                     if Passed then
                        Toolbar.Delete_File ("edge");
                        Toolbar.Delete_File ("height");
                        Write (Toolbar, "edge", "top" & LF);
                        Write (Toolbar, "height", "40" & LF);
                        Chord (Character'Pos ('q'));
                        if not Sized (T, Clock_Width, High_Strip)
                          or else not Sized (L, Fill_Width, High_Strip)
                          or else not Sized (A, Width, High_Tiles)
                        then
                           Passed := Fail ("a reload didn't move the strip");
                        else
                           Draw (T, 0, 0, Clock_Width, High_Strip, Drawn);
                           Draw (A, 0, 0, Width, High_Tiles, Other);
                           if Screen (Width - 1) /= Drawn then
                              Passed := Fail ("the strip isn't at the top");
                           elsif Screen ((High_Strip + Gutter) * Width)
                             /= Other
                           then
                              Passed := Fail ("the tiles aren't below it");
                           end if;
                        end if;
                     end if;

                     --  Step 36: a new version takes over with the toolbar
                     --  (format 8). T keeps its size and its place, and the
                     --  keys stay with A.

                     if Passed
                       and then Tests.Registry.Replacer
                         = Rose.Capabilities.Null_Capability
                     then
                        Ada.Text_IO.Put
                          (" (toolbar not taken over: no Replacer)");
                     elsif Passed then
                        if not Replace_Trellis (Control) then
                           Passed := Fail
                             ("the new version didn't take the toolbar over");
                        else
                           T.Get_Size (W, H);
                           Draw (T, 0, 0, Clock_Width, High_Strip, Other);
                           Root.Inject (Key_Event, 16#7A#, 0, 0);
                           if W /= Clock_Width or else H /= High_Strip then
                              Passed := Fail ("the handover changed T's size");
                           elsif Screen (Width - 1) /= Other then
                              Passed := Fail ("the new version lost T");
                           elsif not Next_Event (A, Key_Event, 16#7A#, 0) then
                              Passed := Fail ("the handover moved the keys");
                           end if;
                        end if;
                     end if;

                     L.Release;
                  end;
               end if;

               --  Step 37: when its last surface goes, the strip goes,
               --  and A has the whole root again.

               T.Release;
               if Passed and then not Sized (A, Width, Height) then
                  Passed := Fail ("the strip didn't go with its last surface");
               end if;

               A.Release;
               Rose.Shared_Regions.Unmap (Root_Address);
               Rose.Interfaces.Storage.Region_Access.Client.Close
                 (Rose.Interfaces.Storage.Region_Access.Client
                    .Region_Access_Client (Root_Buffer));
            end;

            Toolbar_Client.Close (Bar);
            Rose.Interfaces.Screens.Display.Client.Close (Display);
            Rose.System_Calls.Delete_Cap (Control);
         end if;

         Directory_Client.Close
           (Directory_Client.Writable_Directory_Client (Toolbar));
         Rose.Interfaces.Screens.Test_Surface.Client.Close (Root);
         Rose.Interfaces.Processes.Process_Control.Client.Close
           (Rose.Interfaces.Processes.Process_Control.Client
              .Process_Control_Client (Process));
      end;

      Directory_Client.Close (Settings);
      return Passed;
   end Toolbar_Test;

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

   ---------------------
   -- Workspaces_Test --
   ---------------------

   function Workspaces_Test
     (In_Bank : Rose.Capabilities.Capability)
      return Boolean
   is
      use Rose.Surface_Events;

      Surfaces : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
                   Tests.Registry.Launcher ("memory_surface").all;
      Process  : Rose.Interfaces.Processes.Process_Control
        .Process_Control_Object'Class := Surfaces.Launch (In_Bank);
      Root     : Rose.Interfaces.Screens.Test_Surface.Client
        .Test_Surface_Client;
      Served   : Rose.Capabilities.Capability;
      Control  : Rose.Capabilities.Capability;
      Display  : Rose.Interfaces.Screens.Display.Client.Display_Client;
      Passed   : Boolean := True;

      Ctrl_Alt : constant Word := Rose.Keys.Control + Rose.Keys.Alt;

      Stacked : constant := (Height - Gutter) / 2;
      --  The height of each of two surfaces that share the right.

      Wider : constant := (Width - Gutter) * 55 / 100;
      Rest  : constant := Width - Gutter - Wider;
      --  The master's width and the others', once Ctrl+Alt+] has given
      --  the master a twentieth more.

      procedure Chord
        (Code    : Word;
         Shifted : Boolean := False);
      --  Type Code with Control and Alt, and Shift if Shifted, as the
      --  root's keyboard.

      function Sized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean;
      --  True if Surface's next event is a Size event for W by H, and
      --  Get_Size agrees.

      -----------
      -- Chord --
      -----------

      procedure Chord
        (Code    : Word;
         Shifted : Boolean := False)
      is
      begin
         Root.Inject
           (Key_Event, Code,
            Ctrl_Alt + (if Shifted then Rose.Keys.Shift else 0), 0);
      end Chord;

      -----------
      -- Sized --
      -----------

      function Sized
        (Surface : in out Surface_Class;
         W, H    : Word)
         return Boolean
      is
         Got_W, Got_H : Word;
      begin
         if not Next_Event (Surface, Size_Event, Word_32 (W), Word_32 (H))
         then
            return False;
         end if;
         Surface.Get_Size (Got_W, Got_H);
         return Got_W = W and then Got_H = H;
      end Sized;

   begin
      Rose.Interfaces.Screens.Test_Surface.Client.Open
        (Root, Process.Published_Interface);
      Start_Trellis (Root.Surface_Cap, In_Bank, Served, Control);
      if Served = Rose.Capabilities.Null_Capability then
         return Fail ("trellis didn't start for the workspaces");
      end if;
      Rose.Interfaces.Screens.Display.Client.Open (Display, Served);

      declare
         Root_Buffer  : Rose.Interfaces.Storage.Region_Access
           .Region_Access_Object'Class := Root.Get_Buffer;
         Root_Address : constant System.Address :=
                          Rose.Shared_Regions.Map (Root_Buffer);
         Screen       : Pixel_Array with Import, Address => Root_Address;

         A : Surface_Class := Display.Create_Surface (1, 1);
         B : Surface_Class := Display.Create_Surface (1, 1);
         C : Surface_Class := Display.Create_Surface (1, 1);
         W, H : Word;
         A_Released : Boolean := False;
      begin

         --  Step 21: each new surface goes in front of the focused one,
         --  as the master, on the left, and takes the focus; the others
         --  share the right, one above the other (#1474). The surfaces
         --  are C, then B, then A. A's first Size event is an old one by
         --  the time it is read: Get_Size gives the size C's left it.

         if not Next_Event (A, Focus_Event, 1, 0)
           or else not Next_Event (A, Size_Event, Half, Height)
           or else not Next_Event (A, Focus_Event, 0, 0)
           or else not Sized (A, Half, Stacked)
         then
            Passed := Fail ("the first didn't go to the right");
         elsif not Next_Event (B, Focus_Event, 1, 0)
           or else not Sized (B, Half, Stacked)
           or else not Next_Event (B, Focus_Event, 0, 0)
         then
            Passed := Fail ("the second didn't go to the right");
         elsif not Next_Event (C, Focus_Event, 1, 0) then
            Passed := Fail ("the third didn't take the focus");
         else
            C.Get_Size (W, H);
            if W /= Half or else H /= Height then
               Passed := Fail ("the third isn't the master");
            end if;
         end if;

         --  The gutter shows the background.

         if Passed then
            Draw (C, 0, 0, Half, Height, Drawn);
            if Screen (50 * Width + Half - 1) /= Drawn then
               Passed := Fail ("the master isn't drawn up to its edge");
            elsif (for some X in Half .. Right_X - 1 =>
                     Screen (50 * Width + X) /= Weave (X, 50))
            then
               Passed := Fail ("the gutter isn't the background");
            end if;
         end if;

         --  Step 22: Ctrl+Alt+Down moves the focus from C to the next,
         --  B, and goes to neither; the next key goes to B. Ctrl+Alt+D
         --  isn't one of trellis's bindings, and goes to B as typed.

         if Passed then
            Chord (Rose.Keys.Down);
            Root.Inject (Key_Event, 16#78#, 0, 0);
            Chord (Character'Pos ('d') mod 32);
            if not Next_Event (B, Focus_Event, 1, 0)
              or else not Next_Event (C, Focus_Event, 0, 0)
            then
               Passed := Fail ("Ctrl+Alt+Down didn't move the focus");
            elsif not Next_Event (B, Key_Event, 16#78#, 0) then
               Passed := Fail ("the key after a binding didn't follow it");
            elsif not Next_Event (B, Key_Event, 4, Word_32 (Ctrl_Alt)) then
               Passed := Fail ("Ctrl+Alt+D didn't reach the surface");
            end if;
         end if;

         --  Step 23: Ctrl+Alt+Shift+Return swaps B with the master, C.

         if Passed then
            Chord (10, Shifted => True);
            if not Sized (B, Half, Height)
              or else not Sized (C, Half, Stacked)
            then
               Passed := Fail ("Ctrl+Alt+Shift+Return didn't swap");
            end if;
         end if;

         --  Step 24: Ctrl+Alt+] gives the master a twentieth more of the
         --  width.

         if Passed then
            Chord (Character'Pos (']'));
            if not Sized (B, Wider, Height)
              or else not Sized (C, Rest, Stacked)
              or else not Sized (A, Rest, Stacked)
            then
               Passed := Fail ("Ctrl+Alt+] didn't widen the master");
            end if;
         end if;

         --  Step 25: Ctrl+Alt+Space shows the focused surface alone,
         --  with the whole root; the focus moves as before, and the
         --  surface that has it is shown. Ctrl+Alt+Space again goes back
         --  to the master and the others, and A, whose size is the same,
         --  is told of none.

         if Passed then
            Chord (Character'Pos (' '));
            if not Sized (B, Width, Height) then
               Passed := Fail ("Ctrl+Alt+Space didn't show one alone");
            end if;
         end if;

         if Passed then
            Chord (Rose.Keys.Down);
            if not Sized (C, Width, Height)
              or else not Next_Event (C, Focus_Event, 1, 0)
              or else not Next_Event (B, Focus_Event, 0, 0)
            then
               Passed := Fail ("the focused surface wasn't shown alone");
            end if;
         end if;

         if Passed then
            Chord (Character'Pos (' '));
            if not Sized (B, Wider, Height)
              or else not Sized (C, Rest, Stacked)
            then
               Passed := Fail ("Ctrl+Alt+Space didn't go back");
            end if;
         end if;

         --  Step 26: Ctrl+Alt+Shift+2 moves C to the second workspace;
         --  A takes the right and the focus. Ctrl+Alt+2 shows the second
         --  workspace, where C has the whole root, and the keys; B isn't
         --  drawn. Ctrl+Alt+1 shows the first again, as it was drawn.

         if Passed then
            Draw (B, 0, 0, 20, 20, Drawn);
            Chord (Character'Pos ('@'), Shifted => True);
            if not Sized (A, Rest, Height)
              or else not Next_Event (A, Focus_Event, 1, 0)
              or else not Next_Event (C, Focus_Event, 0, 0)
            then
               Passed := Fail ("Ctrl+Alt+Shift+2 didn't move the surface");
            end if;
         end if;

         if Passed then
            Chord (Character'Pos ('2'));
            Root.Inject (Key_Event, 16#79#, 0, 0);
            if not Sized (C, Width, Height)
              or else not Next_Event (C, Focus_Event, 1, 0)
              or else not Next_Event (A, Focus_Event, 0, 0)
            then
               Passed := Fail ("Ctrl+Alt+2 didn't show the second");
            elsif not Next_Event (C, Key_Event, 16#79#, 0) then
               Passed := Fail ("the key didn't go to the second's surface");
            else
               Draw (C, 0, 0, 5, 5, Other);
               if Screen (2 * Width + 2) /= Other then
                  Passed := Fail ("the second's surface isn't drawn");
               elsif Screen (10 * Width + 10) /= Weave (10, 10) then
                  Passed := Fail ("a hidden surface is drawn");
               end if;
            end if;
         end if;

         if Passed then
            Chord (Character'Pos ('1'));
            if not Next_Event (A, Focus_Event, 1, 0)
              or else not Next_Event (C, Focus_Event, 0, 0)
            then
               Passed := Fail ("Ctrl+Alt+1 didn't show the first");
            elsif Screen (10 * Width + 10) /= Drawn then
               Passed := Fail ("the first workspace wasn't drawn again");
            end if;
         end if;

         --  Step 27: Ctrl+Alt+W asks A's client to close it, and A stays
         --  until it is released; then B has the whole root and the
         --  focus.

         if Passed then
            Chord (Character'Pos ('w'));
            if not Next_Event (A, Close_Event, 0, 0) then
               Passed := Fail ("Ctrl+Alt+W didn't ask to close");
            elsif Display.Surface_Count /= 3 then
               Passed := Fail ("Ctrl+Alt+W closed the surface");
            end if;

            A.Release;
            A_Released := True;
            if Passed
              and then (not Sized (B, Width, Height)
                        or else not Next_Event (B, Focus_Event, 1, 0))
            then
               Passed := Fail ("closing gave nothing back");
            end if;
         end if;

         C.Release;
         B.Release;
         if not A_Released then
            A.Release;
         end if;
         Rose.Shared_Regions.Unmap (Root_Address);
      end;

      return Passed;
   end Workspaces_Test;

end Tests.Display;
