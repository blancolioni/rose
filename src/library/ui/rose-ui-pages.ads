with Rose.Drawing;

with Rose.UI.Boxes;
with Rose.UI.Controls;
with Rose.UI.Css;
with Rose.UI.Documents;
with Rose.UI.Events;
with Rose.UI.Styles;

private with Ada.Containers.Indefinite_Ordered_Maps;
private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Vectors;
private with Ada.Finalization;
private with Ada.Strings.Unbounded;
private with Rose.Line_Editors.Lines;
private with Rose.UI.Cascade;
private with Rose.UI.Layout;

package Rose.UI.Pages is

   --  A page (ADR 0066, section 1, #1672): its document, its stylesheets,
   --  each element's state, each node's computed style, and, once it has
   --  a size, each node's box (#1673). Every change restyles and lays
   --  out what it affects, and adds the rectangles of the surface that
   --  have to be drawn again to the page's damage.
   --
   --  A page takes its surface's input through Handle (#1675): it moves
   --  the focus, edits its fields, follows the pointer, and calls the
   --  program's handlers. Handle works anywhere, the host included, and
   --  is how the tests drive a page. On Rose, Rose.UI.Windows.Window, a
   --  page with a surface, reads the input from the surface and draws
   --  what changed into it.

   type Page is tagged limited private;

   procedure Load (Item : in out Page; Path : String);
   --  Read the page in the file Path, then its stylesheets: each <link>
   --  and <style>, in document order, and its images: each <img>'s src,
   --  which is a QOI file (Rose.Images.QOI). An href or a src is relative
   --  to the page's directory, unless it starts with "/". Raises
   --  Load_Error if the page isn't in the subset, if a file can't be
   --  opened, or if an image isn't a QOI image. Below the page's own
   --  stylesheets is default.css, from the directory that
   --  Rose.UI.Library names (ADR 0066, section 5): if it can't be opened,
   --  the UI.Html library isn't installed, and Load raises Load_Error
   --  saying so.

   procedure Load_String
     (Item   : in out Page;
      Text   : String;
      Source : String;
      Base   : String := "");
   --  As Load, for the page Text, which Source names in messages. A
   --  <link>'s href is relative to the directory Base, if it isn't "".

   function Warnings (Item : Page) return Warning_List;
   --  What the stylesheets dropped, from the last Load.

   type Document_Reference
     (Element : not null access constant Rose.UI.Documents.Document)
   is null record
     with Implicit_Dereference => Element;

   function Doc (Item : aliased Page) return Document_Reference;
   --  The page's document.

   function Element_By_Id
     (Item : Page;
      Id   : String)
      return Rose.UI.Documents.Node_Id;
   --  The element whose id is Id, or No_Node.

   function Style
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Styles.Computed_Style;
   --  Node's computed style. A text node's is its element's, inherited.

   function State
     (Item  : Page;
      Node  : Rose.UI.Documents.Node_Id;
      Which : Rose.UI.Css.Pseudo_Class)
      return Boolean;
   --  True if Node is in the state Which. At Load, an element is
   --  :disabled if it has the disabled attribute and is a control, and
   --  :checked if it is an input with checked or an option with selected.

   procedure Set_State
     (Item  : in out Page;
      Node  : Rose.UI.Documents.Node_Id;
      Which : Rose.UI.Css.Pseudo_Class;
      On    : Boolean);
   --  Put Node in the state Which, or take it out, and restyle it and its
   --  descendants.

   procedure Add_Class
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Name : String);
   --  Give Node the class Name, if it hasn't it, and restyle it and its
   --  descendants.

   procedure Remove_Class
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Name : String);
   --  Take the class Name from Node, if it has it, and restyle it and its
   --  descendants.

   procedure Set_Text
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String);
   --  Replace the text of the text node Node with Text, which is UTF-8.

   procedure Set_Size
     (Item   : in out Page;
      Width  : Natural;
      Height : Natural);
   --  Lay the page out in Width by Height pixels, as for a surface of that
   --  size, and damage all of it. Nothing is laid out until the page has
   --  a size; a Load keeps the size, and lays the new page out in it.

   function Width (Item : Page) return Natural;
   function Height (Item : Page) return Natural;
   --  The size given to Set_Size, or 0.

   function Box
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Box;
   --  Where Node was laid out, before scrolling (Rose.UI.Boxes). A node
   --  that isn't shown, or a page with no size, has an empty box.

   function Screen_Box
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Rectangle;
   --  Where Node is on the surface, after scrolling, and cut to what can
   --  be seen (Rose.UI.Layout.Screen_Box).

   function Element_At
     (Item : Page;
      X, Y : Integer)
      return Rose.UI.Documents.Node_Id;
   --  The element at X, Y on the surface, or No_Node
   --  (Rose.UI.Layout.Element_At).

   procedure Scroll
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      X, Y : Integer);
   --  Scroll the element Node, which clips (overflow: auto or hidden, or a
   --  list box), to X, Y, cut to the range its contents allow, and damage
   --  it if it moved.

   function Canvas
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.Drawing.Bitmap;
   --  The pixels of the <canvas> Node: as many as its width and height
   --  attributes say, or 300 by 150, white when the page is loaded. The
   --  program draws in them with Rose.Drawing, then calls Canvas_Changed.
   --  They stay where they are until the page is loaded again or ends.
   --  Raises Constraint_Error if Node isn't a canvas.

   procedure Canvas_Changed
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id);
   --  The program has drawn in the canvas Node: damage it.

   procedure Take_Damage
     (Item   : in out Page;
      Damage : out Rose.UI.Boxes.Rectangle_List);
   --  The rectangles of the surface that have changed since the last
   --  Take_Damage, which forgets them. They are cut to the page's size,
   --  and a long list is merged into the rectangle around it.

   --------------------------------------------
   -- Controls by id (ADR 0066, section 1) --
   --------------------------------------------

   --  Each of these finds the element whose id is Id, and raises
   --  Control_Error, naming Id, if there is none, or if it is another
   --  kind of element.

   function Element
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Element;
   --  Any element.

   function Button
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Button;
   --  A <button>.

   function Text_Input
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Text_Input;
   --  An <input> of type text or password.

   function Text_Area
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Text_Area;
   --  A <textarea>.

   function Check_Box
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Check_Box;
   --  An <input> of type checkbox or radio.

   function Select_Box
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Select_Box;
   --  A <select>.

   function Image
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Image;
   --  An <img>.

   function Canvas
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Canvas;
   --  A <canvas>.

   ----------------------
   -- Changing controls --
   ----------------------

   --  What the controls of Rose.UI.Controls do, by node. Each restyles,
   --  lays out and damages what it changes, and calls no handler.

   function Element_Text
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return String;
   --  All the text in Node, in document order.

   procedure Set_Content
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String);
   --  Replace what is in the element Node with the text Text.

   function Value
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return String;
   --  The value of the <input> Node.

   procedure Set_Value
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String);
   --  Make Text the value of the <input> Node.

   procedure Set_Disabled
     (Item     : in out Page;
      Node     : Rose.UI.Documents.Node_Id;
      Disabled : Boolean);
   --  Give the element Node the disabled attribute, or take it away, and
   --  put a control in :disabled, or take it out. A control that has the
   --  focus loses it when it is disabled.

   procedure Set_Hidden
     (Item   : in out Page;
      Node   : Rose.UI.Documents.Node_Id;
      Hidden : Boolean);
   --  Give the element Node the hidden attribute, or take it away.

   procedure Set_Checked
     (Item    : in out Page;
      Node    : Rose.UI.Documents.Node_Id;
      Checked : Boolean);
   --  Check or clear the check box or radio button Node. Checking a radio
   --  button clears the others with its name.

   function Selected_Option
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Documents.Node_Id;
   --  The option of the <select> Node that is chosen: the first that is
   --  :checked, or No_Node.

   procedure Select_Option
     (Item   : in out Page;
      Node   : Rose.UI.Documents.Node_Id;
      Option : Rose.UI.Documents.Node_Id);
   --  Choose Option, one of the options of the <select> Node, or none if
   --  it is No_Node.

   procedure Set_Source
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Path : String);
   --  Show the QOI image in Path, relative to the page, in the <img>
   --  Node. Raises Load_Error, and changes nothing, if it can't be read.

   procedure Append_Html
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Html : String);
   --  Read Html, a fragment of a page, as more content of the element
   --  Node (Rose.UI.Html.Parse_Fragment), with its styles, states and
   --  images as Load gives them. Raises Load_Error, and changes nothing,
   --  if it isn't in the subset there.

   procedure Remove
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id);
   --  Take Node, and everything in it, off the page.

   ---------------------------------------------
   -- Input, focus and handlers (sections 4, 6) --
   ---------------------------------------------

   type Handler is access procedure
     (Item    : in out Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  What a program does when a control does something: Control is the
   --  control, and Event says what it did.

   procedure Connect
     (Item     : in out Page;
      Action   : String;
      Callback : Handler);
   --  Call Callback for the events of each control whose action is
   --  Action: its data-action, or its id if it has none (ADR 0066,
   --  section 4). A later Connect of the same action replaces Callback,
   --  and null takes it away. Connections last through a Load.

   procedure Handle
     (Item  : in out Page;
      Input : Rose.UI.Events.Input);
   --  Act on one of the surface's events, then call the handlers of the
   --  events that it gave, in order:
   --
   --  * Tab moves the focus to the next control that takes it, in
   --    document order, and Shift+Tab to the one before. Buttons,
   --    fields, text areas, check boxes, radio buttons, selects and
   --    canvases take the focus, unless they are disabled or not shown.
   --  * Enter or Space clicks a focused button, Space toggles a check
   --    box and chooses a radio button, arrow keys choose among the
   --    radio buttons with the same name and the options of a select.
   --  * A text field is edited as Rose.Line_Editors.Lines edits a line,
   --    and Enter in it is an Enter event. A text area is edited as
   --    lines: Enter breaks a line, and Up and Down move between them.
   --  * A canvas with the focus gets each key as a Canvas_Key event.
   --  * The pointer puts what it is over in :hover, and a button that
   --    is down on a control in :active. A press focuses the control
   --    that it lands on, or, on a <label>, its control, or takes the
   --    focus away from the page; a release over the same control
   --    clicks it. A press on an option chooses it. A press on a
   --    scroll bar's thumb drags it, and one on its track scrolls by a
   --    page. A canvas gets the pointer's movements and presses over it
   --    as Canvas_Pointer events, and all of them while a button that
   --    went down on it is held.
   --  * The wheel scrolls the nearest element with overflow: auto, or
   --    list box, under the pointer, by three lines a step.
   --  * Focus shows the focus, as :focus, while the surface has the
   --    keyboard, Size lays the page out in the new size, and Close
   --    closes the page.

   function Focus (Item : Page) return Rose.UI.Documents.Node_Id;
   --  The control with the focus, or No_Node.

   procedure Set_Focus
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id);
   --  Give Node the focus, or take it away from the page if Node is
   --  No_Node or doesn't take the focus.

   function Caret (Item : Page) return Natural;
   --  Where the cursor is in the focused text field or text area: the
   --  number of bytes of its text before it.

   function Cursor (Item : Page) return Rose.UI.Css.Keyword;
   --  The cursor property of what the pointer is over, for the surface's
   --  cursor: Default, Text, Crosshair or Wait.

   function Is_Closed (Item : Page) return Boolean;
   --  True once Handle has had a Close event, or the program has called
   --  Close, until the next Load.

   procedure Close (Item : in out Page);
   --  Close the page, as a Close event does, from a handler: a window's
   --  Run and Handle_Events return once what changed is drawn, as login
   --  does when someone signs in (ADR 0067). The surface stays.

private

   package Inline_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.UI.Css.Declaration_List,
        Rose.UI.Css.Declaration_Vectors."=");

   type Pixel_Array is array (Positive range <>) of Rose.Drawing.Pixel;

   type Raster (Size : Natural) is record
      Width  : Natural := 0;
      Height : Natural := 0;
      Alpha  : Boolean := False;
      Pixels : Pixel_Array (1 .. Size);
   end record;
   --  An image's or a canvas's pixels, row by row from the top left. An
   --  image's have alpha in the top byte, as Rose.Images.QOI gives it; a
   --  canvas's top byte is unused.

   type Raster_Access is access Raster;

   package Raster_Maps is
     new Ada.Containers.Ordered_Maps
       (Rose.UI.Documents.Node_Id, Raster_Access, Rose.UI.Documents."<");

   package Handler_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, Handler);

   type Pending_Event is record
      Node  : Rose.UI.Documents.Node_Id;
      Event : Rose.UI.Events.Event;
   end record;

   package Pending_Vectors is
     new Ada.Containers.Vectors (Positive, Pending_Event);

   Max_Field : constant := 2000;
   --  The longest value of a text field, in bytes.

   type Page is new Ada.Finalization.Limited_Controlled with record
      Doc          : aliased Rose.UI.Documents.Document;
      Source       : Ada.Strings.Unbounded.Unbounded_String;
      Base         : Ada.Strings.Unbounded.Unbounded_String;
      Defaults     : Rose.UI.Css.Stylesheet;
      Author       : Rose.UI.Css.Stylesheet;
      Inline       : Inline_Vectors.Vector;
      States       : Rose.UI.Cascade.State_List;
      Styles       : Rose.UI.Styles.Style_List;
      Warnings     : Warning_List;
      Boxes        : Rose.UI.Boxes.Box_List;
      Width        : Natural := 0;
      Height       : Natural := 0;
      Laid_Out     : Boolean := False;
      Damage       : Rose.UI.Boxes.Rectangle_List;
      Rasters      : Raster_Maps.Map;
      Images       : Rose.UI.Layout.Image_Size_List;
      Handlers     : Handler_Maps.Map;
      Pending      : Pending_Vectors.Vector;
      Focused      : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
      Has_Keyboard : Boolean := True;
      Field        : Rose.Line_Editors.Lines.Line_Buffer (Max_Field);
      Caret        : Natural := 0;
      Hovered      : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
      Pressed      : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
      Captured     : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
      Dragged      : Rose.UI.Documents.Node_Id := Rose.UI.Documents.No_Node;
      Drag_Across  : Boolean := False;
      Drag_From    : Integer := 0;
      Drag_Scroll  : Natural := 0;
      Pointer_X    : Integer := 0;
      Pointer_Y    : Integer := 0;
      Buttons      : Natural := 0;
      Closed       : Boolean := False;
   end record;
   --  Source and Base are the page's name in messages and the directory
   --  of its links, for fragments that are added later.
   --
   --  Handlers holds the handlers by action, and Pending the events that
   --  Handle has found and not yet given to them.
   --
   --  Focused has the focus, and is in :focus while Has_Keyboard. A text
   --  field with the focus is edited in Field, and its value is Field's
   --  text; Caret is the cursor in it, or in a focused text area.
   --
   --  Hovered is the element under the pointer, which with its ancestors
   --  is in :hover; Pressed is the control that a button went down on,
   --  in :active; Captured is a canvas that a button went down on. While
   --  a scroll bar's thumb is dragged, Dragged is its element, Drag_Across
   --  is True for its horizontal bar, and Drag_From and Drag_Scroll are
   --  where the pointer and the scroll offset were when it went down.
   --  Pointer_X, Pointer_Y and Buttons are the pointer's last position
   --  and buttons.

   overriding procedure Finalize (Item : in out Page);
   --  Free the pixels of the page's images and canvases.

   --  For Rose.UI.Pages.Interaction, which handles the input, and
   --  Rose.UI.Pages.Painting:

   function Attribute_Number
     (Doc       : Rose.UI.Documents.Document;
      Node      : Rose.UI.Documents.Node_Id;
      Attribute : Rose.UI.Documents.Attribute_Kind;
      Default   : Natural)
      return Natural;
   --  Node's attribute as a whole number, or Default if it hasn't it, or
   --  it isn't one.

   function Input_Type
     (Doc  : Rose.UI.Documents.Document;
      Node : Rose.UI.Documents.Node_Id)
      return String
   is (if Doc.Has_Attribute (Node, Rose.UI.Documents.Type_Attribute)
       then Doc.Attribute (Node, Rose.UI.Documents.Type_Attribute)
       else "text");
   --  The type of the <input> Node.

   function Is_Text_Field
     (Doc  : Rose.UI.Documents.Document;
      Node : Rose.UI.Documents.Node_Id)
      return Boolean
   is (Doc.Is_Element (Node)
       and then Rose.UI.Documents."=" (Doc.Kind (Node),
                                      Rose.UI.Documents.Input_Element)
       and then Input_Type (Doc, Node) in "text" | "password");
   --  Node is an <input> whose text is typed.

   function Is_List_Box
     (Doc  : Rose.UI.Documents.Document;
      Node : Rose.UI.Documents.Node_Id)
      return Boolean
   is (Attribute_Number (Doc, Node, Rose.UI.Documents.Size_Attribute, 0)
       > 1);
   --  Node, a <select>, has a size of 2 or more, and shows its options.

   function Takes_Focus
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Boolean;
   --  Node is a control that the focus can move to: a button, an input,
   --  a text area, a select or a canvas, on the page and shown, and not
   --  disabled.

   procedure Add_Damage (Item : in out Page; Area : Rose.UI.Boxes.Rectangle);
   --  Add Area, cut to the page, to its damage.

   procedure Changed
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id);
   --  Lay the page out again, if it has a size, after a change to Node
   --  and its descendants, or to the whole page if Node is No_Node, and
   --  damage what moved or changed.

   procedure Restyle
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id);
   --  Compute the style of Node and its descendants again.

   procedure Queue
     (Item  : in out Page;
      Node  : Rose.UI.Documents.Node_Id;
      Event : Rose.UI.Events.Event);
   --  Give Event, which Node did, to its handler when Handle is done.

   package Node_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.UI.Documents.Node_Id, Rose.UI.Documents."=");

   procedure Changed_Nodes
     (Item  : in out Page;
      Nodes : Node_Vectors.Vector);
   --  As Changed, once, after changes to each of Nodes and their
   --  descendants.

   procedure Put_State
     (Item    : in out Page;
      Node    : Rose.UI.Documents.Node_Id;
      Which   : Rose.UI.Css.Pseudo_Class;
      On      : Boolean;
      Changed : in out Node_Vectors.Vector);
   --  As Set_State, but add Node to Changed, if its state changed,
   --  rather than laying the page out.

end Rose.UI.Pages;
