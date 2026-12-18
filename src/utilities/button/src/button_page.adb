with Ada.Strings.Unbounded;

with Rose.Interfaces.Commands.Interpreter.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.UI.Controls;
with Rose.UI.Events;
with Rose.UI.Pages;
with Rose.UI.Windows;

package body Button_Page is

   use Ada.Strings.Unbounded;
   use type Rose.UI.Events.Event_Kind;

   package Interpreters renames Rose.Interfaces.Commands.Interpreter;
   package Writers renames Rose.Interfaces.Streams.Writer;

   The_Window  : Rose.UI.Windows.Window;
   Petal       : Interpreters.Client.Interpreter_Client;
   Writer      : Writers.Client.Writer_Client;
   Button_Line : Unbounded_String;

   Style : constant String :=
     "body { height: 100%; display: flex; padding: 2px;"
     & " background-color: #181820 }"
     & " button { flex-grow: 1; padding: 5px 4px; color: #ecc448;"
     & " background-color: #2a2a36; border: 1px solid #ecc448 }"
     & " button:hover { background-color: #3a3a4c }"
     & " button:active { color: #181820; background-color: #ecc448 }";
   --  Gold on dark grey, as label is, and gold when pressed. test-screen
   --  counts the pixels of the gold: change them there too.

   function Escape (Text : String) return String;
   --  Text, with the characters that HTML's text gives meaning to written
   --  as entities.

   procedure On_Click
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  The button: run the line in petal.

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

   --------------
   -- On_Click --
   --------------

   procedure On_Click
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Item, Control);
   begin
      if Event.Kind /= Rose.UI.Events.Click then
         return;
      end if;

      --  Petal writes why a line failed to Output, so the result needs
      --  nothing more. Petal that has ended, as the petal of a start
      --  script does after its last job, can't be called: the button
      --  does nothing then.

      declare
         Result : constant Interpreters.Execute_Result :=
                    Petal.Execute (To_String (Button_Line), Writer);
         pragma Unreferenced (Result);
      begin
         null;
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end On_Click;

   ---------------
   -- Page_Text --
   ---------------

   function Page_Text (Label : String) return String is
   begin
      return "<!DOCTYPE html><html><head><style>" & Style
        & "</style></head><body><button id=""run"">" & Escape (Label)
        & "</button></body></html>";
   end Page_Text;

   ---------
   -- Run --
   ---------

   procedure Run
     (Surface     : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class;
      Interpreter : in out
        Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
      Output      : in out
        Rose.Interfaces.Streams.Writer.Writer_Object'Class;
      Label       : String;
      Line        : String)
   is
   begin
      Interpreters.Client.Open (Petal, Interpreter.Interpreter_Cap);
      Writers.Client.Open (Writer, Output.Writer_Cap);
      Button_Line := To_Unbounded_String (Line);

      The_Window.Load_String (Page_Text (Label), Source => "button");
      The_Window.Connect ("run", On_Click'Access);
      The_Window.Run (Surface);
   end Run;

end Button_Page;
