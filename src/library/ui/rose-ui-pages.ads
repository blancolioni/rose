with Rose.Drawing;

with Rose.UI.Boxes;
with Rose.UI.Css;
with Rose.UI.Documents;
with Rose.UI.Styles;

private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Vectors;
private with Ada.Finalization;
private with Rose.UI.Cascade;
private with Rose.UI.Layout;

package Rose.UI.Pages is

   --  A page (ADR 0066, section 1, #1672): its document, its stylesheets,
   --  each element's state, each node's computed style, and, once it has
   --  a size, each node's box (#1673). Every change restyles and lays
   --  out what it affects, and adds the rectangles of the surface that
   --  have to be drawn again to the page's damage.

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

   type Page is new Ada.Finalization.Limited_Controlled with record
      Doc      : aliased Rose.UI.Documents.Document;
      Defaults : Rose.UI.Css.Stylesheet;
      Author   : Rose.UI.Css.Stylesheet;
      Inline   : Inline_Vectors.Vector;
      States   : Rose.UI.Cascade.State_List;
      Styles   : Rose.UI.Styles.Style_List;
      Warnings : Warning_List;
      Boxes    : Rose.UI.Boxes.Box_List;
      Width    : Natural := 0;
      Height   : Natural := 0;
      Laid_Out : Boolean := False;
      Damage   : Rose.UI.Boxes.Rectangle_List;
      Rasters  : Raster_Maps.Map;
      Images   : Rose.UI.Layout.Image_Size_List;
   end record;

   overriding procedure Finalize (Item : in out Page);
   --  Free the pixels of the page's images and canvases.

end Rose.UI.Pages;
