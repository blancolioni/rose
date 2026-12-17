limited with Rose.UI.Pages;

with Rose.Drawing;
with Rose.UI.Documents;

package Rose.UI.Controls is

   --  The controls of a page, as a program finds them by id (ADR 0066,
   --  section 1, #1675):
   --
   --     Title : constant Rose.UI.Controls.Text_Input :=
   --       Page.Text_Input ("title");
   --     ...
   --     Title.Set_Text ("Untitled");
   --
   --  A control is a handle on an element of a page: copying one copies
   --  the handle, and each copy changes the same element. A handle is
   --  good while the page lives and its element is on it. Each change
   --  restyles the element, lays the page out again, and damages what
   --  moved or changed, as Rose.UI.Pages does; none calls a handler.

   type Page_Access is access all Rose.UI.Pages.Page'Class;

   type Element is tagged private;
   --  Any element, as Page.Element gives it.

   function Make
     (Page : Page_Access;
      Node : Rose.UI.Documents.Node_Id)
      return Element;
   --  The handle on Node, an element of Page. Rose.UI.Pages makes them.

   function Node (Item : Element) return Rose.UI.Documents.Node_Id;
   --  The element.

   function Id (Item : Element) return String;
   --  The element's id, or "".

   function Action (Item : Element) return String;
   --  The element's action (ADR 0066, section 4): its data-action, or
   --  its id if it has none.

   function Text (Item : Element) return String;
   --  The element's text: all the text in it, in document order.

   procedure Set_Text (Item : Element; Text : String);
   --  Replace what is in the element with Text, which is UTF-8 and is
   --  text, not HTML.

   function Is_Disabled (Item : Element) return Boolean;
   procedure Set_Disabled (Item : Element; Disabled : Boolean := True);
   --  The disabled attribute, and :disabled. A disabled control takes no
   --  input and loses the focus.

   function Is_Hidden (Item : Element) return Boolean;
   procedure Set_Hidden (Item : Element; Hidden : Boolean := True);
   --  The hidden attribute, which hides the element as display: none
   --  does.

   function Has_Class (Item : Element; Name : String) return Boolean;
   procedure Add_Class (Item : Element; Name : String);
   procedure Remove_Class (Item : Element; Name : String);
   --  The element's classes.

   procedure Append_Html (Item : Element; Html : String);
   --  Read Html, a fragment of a page, as more content of the element,
   --  after what it has: a list of notes grows by an <option>
   --  (Rose.UI.Html.Parse_Fragment). Raises Load_Error, and changes
   --  nothing, if the fragment isn't in the subset there.

   procedure Remove (Item : Element);
   --  Take the element, and everything in it, off the page. Handles on
   --  them are no good afterwards.

   procedure Focus (Item : Element);
   --  Give the element the focus, if it takes it.

   type Button is new Element with private;
   --  A <button>.

   type Text_Input is new Element with private;
   --  An <input> whose text is typed: one with no type, or with type
   --  text or password.

   overriding function Text (Item : Text_Input) return String;
   overriding procedure Set_Text (Item : Text_Input; Text : String);
   --  The field's value.

   type Text_Area is new Element with private;
   --  A <textarea>. Its text is its value.

   type Check_Box is new Element with private;
   --  An <input> of type checkbox or radio.

   function Is_Checked (Item : Check_Box) return Boolean;
   procedure Set_Checked (Item : Check_Box; Checked : Boolean := True);
   --  Whether it is checked. Checking a radio button clears the others of
   --  its group: the radio buttons with the same name.

   type Select_Box is new Element with private;
   --  A <select>. Its options are numbered from 1, in document order.
   --  (Select is a reserved word in Ada.)

   function Option_Count (Item : Select_Box) return Natural;
   --  How many options it has.

   function Selected (Item : Select_Box) return Natural;
   --  The option that is chosen, or 0 if none is.

   procedure Set_Selected (Item : Select_Box; Index : Natural);
   --  Choose option Index, or none for 0.

   function Selected_Value (Item : Select_Box) return String;
   --  The chosen option's value attribute, or its text if it has none;
   --  "" if none is chosen.

   type Image is new Element with private;
   --  An <img>.

   procedure Set_Source (Item : Image; Path : String);
   --  Show the QOI image in the file Path, relative to the page. Raises
   --  Load_Error, and leaves the image as it was, if it can't be read.

   type Canvas is new Element with private;
   --  A <canvas>, whose pixels the program draws.

   function Pixels (Item : Canvas) return Rose.Drawing.Bitmap;
   --  Its pixels (Rose.UI.Pages.Canvas).

   procedure Changed (Item : Canvas);
   --  The program has drawn in it: draw it again.

private

   type Element is tagged record
      Page : Page_Access;
      Node : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
   end record;

   type Button is new Element with null record;
   type Text_Input is new Element with null record;
   type Text_Area is new Element with null record;
   type Check_Box is new Element with null record;
   type Select_Box is new Element with null record;
   type Image is new Element with null record;
   type Canvas is new Element with null record;

end Rose.UI.Controls;
