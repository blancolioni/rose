with Ada.Exceptions;
with Ada.Strings.Unbounded;

with Rose.Timer_Waits;
with Rose.Words;

with Rose.Interfaces.Time.Timer.Client;
with Rose.Interfaces.Users.Auth.Client;
with Rose.Interfaces.Users.User;

with Rose.UI.Controls;
with Rose.UI.Events;
with Rose.UI.Pages;
with Rose.UI.Windows;

with Login_Loop;

package body Login_Page is

   use Ada.Strings.Unbounded;
   use type Rose.Capabilities.Capability;
   use type Rose.UI.Events.Event_Kind;

   Failure_Delay : constant Rose.Words.Word := 3_000;
   --  Milliseconds to wait after a wrong name or password, as at the
   --  console.

   Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Auth  : Rose.Interfaces.Users.Auth.Client.Auth_Client;

   The_Window : Rose.UI.Windows.Window;

   Lock_Name : Unbounded_String;
   --  The lock prompt's user, or "" for a sign-in.

   Result : Rose.Capabilities.Capability := Rose.Capabilities.Null_Capability;
   --  The User interface of whoever signed in, once someone has.

   procedure On_Name
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Enter in the user name: go on to the password.

   procedure On_Sign_In
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Sign in, or Enter in the password: check the name and password.

   -------------
   -- On_Name --
   -------------

   procedure On_Name
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
   begin
      if Event.Kind = Rose.UI.Events.Enter then
         Item.Text_Input ("password").Focus;
      end if;
   end On_Name;

   ----------------
   -- On_Sign_In --
   ----------------

   procedure On_Sign_In
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event)
   is
      pragma Unreferenced (Control);
      Locked   : constant Boolean := Length (Lock_Name) > 0;
      Name     : constant Rose.UI.Controls.Text_Input :=
                   Item.Text_Input ("name");
      Field    : constant Rose.UI.Controls.Text_Input :=
                   Item.Text_Input ("password");
      Message  : constant Rose.UI.Controls.Element :=
                   Item.Element ("message");
   begin

      --  The keys typed after the right password, in the same batch of
      --  events, come here too, until the window stops reading.

      if Event.Kind not in Rose.UI.Events.Click | Rose.UI.Events.Enter
        or else Result /= Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      if Name.Text = "" then
         Name.Focus;
         return;
      end if;

      declare
         User_Name : constant String :=
                       (if Locked then To_String (Lock_Name) else Name.Text);
         Password  : String := Field.Text;
      begin

         --  The field is emptied before anything is drawn again, and the
         --  copy here as soon as Auth has it.

         Field.Set_Text ("");
         Message.Set_Text ("");

         declare
            User : Rose.Interfaces.Users.User.User_Object'Class :=
                     Auth.Login (User_Name, Password);
         begin
            Password := (others => ' ');
            if User.User_Cap /= Rose.Capabilities.Null_Capability then

               --  Both fields are emptied, and drawn so, before login
               --  completes (ADR 0067, section 4).

               Result := User.User_Cap;
               Name.Set_Text ("");
               Item.Close;
               return;
            end if;
         end;

         Rose.Timer_Waits.Wait (Timer, Failure_Delay);
         Message.Set_Text
           (if Locked then "Wrong password" else "Sign-in failed");

      exception
         when E : others =>

            --  Keep asking: an error that a login can raise, such as a
            --  name that is too long, is the person's to correct.

            Password := (others => ' ');
            Rose.Timer_Waits.Wait (Timer, Failure_Delay);
            Message.Set_Text (Ada.Exceptions.Exception_Message (E));
      end;

      if Locked then
         Field.Focus;
      else
         Name.Focus;
      end if;
   end On_Sign_In;

   ---------
   -- Run --
   ---------

   function Run
     (Surface   : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class;
      User_Name : String)
      return Rose.Capabilities.Capability
   is
   begin
      Lock_Name := To_Unbounded_String (User_Name);
      Result := Rose.Capabilities.Null_Capability;

      The_Window.Load (Page_Path);
      The_Window.Connect ("name", On_Name'Access);
      The_Window.Connect ("sign-in", On_Sign_In'Access);
      The_Window.Element ("banner").Set_Text (Login_Loop.Banner);

      if User_Name /= "" then
         The_Window.Element ("prompt").Set_Text
           ("The display is locked. Only " & User_Name
            & " can unlock it.");
         The_Window.Text_Input ("name").Set_Text (User_Name);
         The_Window.Text_Input ("name").Set_Disabled;
         The_Window.Button ("sign-in").Set_Text ("Unlock");
         The_Window.Text_Input ("password").Focus;
      else
         The_Window.Text_Input ("name").Focus;
      end if;

      --  Handle_Events returns once the page is closed: when someone has
      --  signed in, or if the surface asked to be closed, which trellis
      --  doesn't while the display is locked. Only the first ends login.

      The_Window.Attach (Surface);
      while Result = Rose.Capabilities.Null_Capability loop
         The_Window.Handle_Events;
      end loop;
      The_Window.Detach;

      return Result;
   end Run;

   --------------
   -- Set_Caps --
   --------------

   procedure Set_Caps
     (Timer : Rose.Capabilities.Capability;
      Auth  : Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Time.Timer.Client.Open (Login_Page.Timer, Timer);
      Rose.Interfaces.Users.Auth.Client.Open (Login_Page.Auth, Auth);
   end Set_Caps;

end Login_Page;
