with Rose.UI.Css;
with Rose.UI.Documents;
with Rose.UI.Styles;

private with Ada.Containers.Vectors;
private with Rose.UI.Cascade;

package Rose.UI.Pages is

   --  A page (ADR 0066, section 1, #1672): its document, its stylesheets,
   --  each element's state, and each node's computed style.

   type Page is tagged limited private;

   procedure Load (Item : in out Page; Path : String);
   --  Read the page in the file Path, then its stylesheets: each <link>
   --  and <style>, in document order. A <link>'s href is relative to the
   --  page's directory, unless it starts with "/". Raises Load_Error if
   --  the page isn't in the subset, or a file can't be opened.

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

private

   package Style_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.UI.Styles.Computed_Style, Rose.UI.Styles."=");

   package Inline_Vectors is
     new Ada.Containers.Vectors
       (Positive, Rose.UI.Css.Declaration_List,
        Rose.UI.Css.Declaration_Vectors."=");

   type Page is tagged limited record
      Doc      : aliased Rose.UI.Documents.Document;
      Defaults : Rose.UI.Css.Stylesheet;
      Author   : Rose.UI.Css.Stylesheet;
      Inline   : Inline_Vectors.Vector;
      States   : Rose.UI.Cascade.State_List;
      Styles   : Style_Vectors.Vector;
      Warnings : Warning_List;
   end record;

end Rose.UI.Pages;
