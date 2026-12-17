with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Rose.Drawing;
with Rose.UI.Controls;
with Rose.UI.Events;
with Rose.UI.Pages;
with Rose.UI.Windows;

package body Notes_Page is

   use Ada.Strings.Unbounded;
   use type Rose.UI.Events.Event_Kind;

   Max_Notes : constant := 64;

   type Note is
      record
         Title  : Unbounded_String;
         Text   : Unbounded_String;
         Pinned : Boolean := False;
         Serial : Positive := 1;
      end record;
   --  A note: its title, as the list shows it, its text, whether it is
   --  pinned, and the number in the id of its <option>, note-SERIAL.

   Notes   : array (1 .. Max_Notes) of Note;
   Count   : Natural := 0;
   Current : Natural := 0;
   Serial  : Positive := 1;
   --  The notes, in the list's order; the one that is chosen, or 0; and
   --  the number for the next note's id.

   Paper : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (255, 253, 240);
   Ink   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (40, 40, 48);
   --  The sketch's colours.

   The_Window : Rose.UI.Windows.Window;

   procedure Clear_Sketch (Item : in out Rose.UI.Pages.Page'Class);
   --  Fill the sketch with Paper.

   function Escape (Text : String) return String;
   --  Text, with the characters that HTML's text gives meaning to written
   --  as entities.

   function Option_Id (Index : Positive) return String;
   --  The id of the <option> of note Index.

   procedure On_Add
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Add: a click on Add, or Enter in the title. Add a note with the
   --  title's text, choose it, and empty the title.

   procedure On_Clear
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Clear: empty the sketch.

   procedure On_Delete
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Delete: take the chosen note out of the list.

   procedure On_Pick
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  The list: show the note that is chosen.

   procedure On_Pinned
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Pinned: mark the chosen note, which the list shows in bold.

   procedure On_Sketch
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  The sketch: draw where the pointer goes with its button down.

   procedure On_Text
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  The text area: keep what is typed as the chosen note's text.

   procedure Show (Item : in out Rose.UI.Pages.Page'Class);
   --  Show the chosen note's text and mark, or none.

   ------------------
   -- Clear_Sketch --
   ------------------

   procedure Clear_Sketch (Item : in out Rose.UI.Pages.Page'Class) is
      Sketch : constant Rose.UI.Controls.Canvas := Item.Canvas ("sketch");
      Pixels : constant Rose.Drawing.Bitmap := Sketch.Pixels;
   begin
      Rose.Drawing.Fill
        (Pixels, (0, 0, Pixels.Width, Pixels.Height), Paper);
      Sketch.Changed;
   end Clear_Sketch;

   ------------
   -- Escape --
   ------------

   function Escape (Text : String) return String is
      Result : Unbounded_String;
   begin
      for Ch of Text loop
         case Ch is
            when '&' =>
               Append (Result, "&amp;");
            when '<' =>
               Append (Result, "&lt;");
            when '>' =>
               Append (Result, "&gt;");
            when '"' =>
               Append (Result, "&quot;");
            when others =>
               Append (Result, Ch);
         end case;
      end loop;
      return To_String (Result);
   end Escape;

   ------------
   -- On_Add --
   ------------

   procedure On_Add
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
      Title : constant Rose.UI.Controls.Text_Input :=
                Item.Text_Input ("title");
      Text  : constant String := Title.Text;
   begin
      if Event.Kind not in Rose.UI.Events.Click | Rose.UI.Events.Enter
        or else Text = ""
        or else Count = Max_Notes
      then
         return;
      end if;

      Count := Count + 1;
      Notes (Count) :=
        (Title  => To_Unbounded_String (Text),
         Text   => Null_Unbounded_String,
         Pinned => False,
         Serial => Serial);
      Serial := Serial + 1;

      Item.Select_Box ("notes").Append_Html
        ("<option id=""" & Option_Id (Count) & """>"
         & Escape (Text) & "</option>");
      Item.Select_Box ("notes").Set_Selected (Count);
      Current := Count;
      Title.Set_Text ("");
      Show (Item);
   end On_Add;

   --------------
   -- On_Clear --
   --------------

   procedure On_Clear
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
   begin
      if Event.Kind = Rose.UI.Events.Click then
         Clear_Sketch (Item);
      end if;
   end On_Clear;

   ---------------
   -- On_Delete --
   ---------------

   procedure On_Delete
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
   begin
      if Event.Kind /= Rose.UI.Events.Click or else Current = 0 then
         return;
      end if;

      Item.Element (Option_Id (Current)).Remove;
      Notes (Current .. Count - 1) := Notes (Current + 1 .. Count);
      Count := Count - 1;
      Current := 0;
      Item.Select_Box ("notes").Set_Selected (0);
      Show (Item);
   end On_Delete;

   -------------
   -- On_Pick --
   -------------

   procedure On_Pick
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
   begin
      if Event.Kind = Rose.UI.Events.Selection_Changed then
         Current := Item.Select_Box ("notes").Selected;
         Show (Item);
      end if;
   end On_Pick;

   ---------------
   -- On_Pinned --
   ---------------

   procedure On_Pinned
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
      Pinned : constant Rose.UI.Controls.Check_Box :=
                 Item.Check_Box ("pinned");
   begin
      if Event.Kind /= Rose.UI.Events.Toggled then
         return;
      elsif Current = 0 then
         Pinned.Set_Checked (False);
         return;
      end if;

      Notes (Current).Pinned := Pinned.Is_Checked;
      if Pinned.Is_Checked then
         Item.Element (Option_Id (Current)).Add_Class ("pinned");
      else
         Item.Element (Option_Id (Current)).Remove_Class ("pinned");
      end if;
   end On_Pinned;

   ---------------
   -- On_Sketch --
   ---------------

   procedure On_Sketch
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
   begin
      if Event.Kind = Rose.UI.Events.Canvas_Pointer
        and then Event.Buttons mod 2 = 1
      then
         declare
            Sketch : constant Rose.UI.Controls.Canvas :=
                       Item.Canvas ("sketch");
         begin
            Rose.Drawing.Fill
              (Sketch.Pixels, (Event.X - 1, Event.Y - 1, 3, 3), Ink);
            Sketch.Changed;
         end;
      end if;
   end On_Sketch;

   -------------
   -- On_Text --
   -------------

   procedure On_Text
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Item);
   begin
      if Event.Kind = Rose.UI.Events.Text_Changed and then Current > 0 then
         Notes (Current).Text := To_Unbounded_String (Control.Text);
      end if;
   end On_Text;

   ---------------
   -- Option_Id --
   ---------------

   function Option_Id (Index : Positive) return String is
   begin
      return "note-"
        & Ada.Strings.Fixed.Trim
            (Positive'Image (Notes (Index).Serial), Ada.Strings.Left);
   end Option_Id;

   ---------
   -- Run --
   ---------

   procedure Run
     (Surface : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class)
   is
   begin
      The_Window.Load (Page_Path);
      The_Window.Connect ("add", On_Add'Access);
      The_Window.Connect ("clear", On_Clear'Access);
      The_Window.Connect ("delete", On_Delete'Access);
      The_Window.Connect ("pick", On_Pick'Access);
      The_Window.Connect ("pinned", On_Pinned'Access);
      The_Window.Connect ("sketch", On_Sketch'Access);
      The_Window.Connect ("text", On_Text'Access);
      Clear_Sketch (The_Window);
      Show (The_Window);
      The_Window.Text_Input ("title").Focus;
      The_Window.Run (Surface);
   end Run;

   ----------
   -- Show --
   ----------

   procedure Show (Item : in out Rose.UI.Pages.Page'Class) is
      Text   : constant Rose.UI.Controls.Text_Area := Item.Text_Area ("text");
      Pinned : constant Rose.UI.Controls.Check_Box :=
                 Item.Check_Box ("pinned");
   begin
      if Current = 0 then
         Text.Set_Text ("");
         Text.Set_Disabled (True);
         Pinned.Set_Checked (False);
         Pinned.Set_Disabled (True);
      else
         Text.Set_Text (To_String (Notes (Current).Text));
         Text.Set_Disabled (False);
         Pinned.Set_Checked (Notes (Current).Pinned);
         Pinned.Set_Disabled (False);
      end if;
      Item.Button ("delete").Set_Disabled (Current = 0);
   end Show;

end Notes_Page;
