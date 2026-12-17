with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

package body UI_Test_Handlers is

   use Ada.Strings.Unbounded;
   use all type Rose.UI.Events.Event_Kind;

   Recorded : Unbounded_String;

   function Image (Value : Integer) return String
   is (Ada.Strings.Fixed.Trim (Integer'Image (Value), Ada.Strings.Left));

   -----------
   -- Clear --
   -----------

   procedure Clear is
   begin
      Recorded := Null_Unbounded_String;
   end Clear;

   ---------
   -- Log --
   ---------

   function Log return String is
   begin
      return To_String (Recorded);
   end Log;

   ------------------
   -- Record_Event --
   ------------------

   procedure Record_Event
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Item);
   begin
      Append (Recorded, Control.Action & ":"
              & Rose.UI.Events.Event_Kind'Image (Event.Kind));
      case Event.Kind is
         when Canvas_Pointer =>
            Append (Recorded, " " & Image (Event.X) & "," & Image (Event.Y)
                    & " " & Image (Event.Buttons));
         when Canvas_Key =>
            Append (Recorded, " " & Image (Integer (Event.Key)));
         when others =>
            null;
      end case;
      Append (Recorded, ";");
   end Record_Event;

   --------------------
   -- Remove_Control --
   --------------------

   procedure Remove_Control
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
   begin
      Record_Event (Item, Control, Event);
      Control.Remove;
   end Remove_Control;

end UI_Test_Handlers;
