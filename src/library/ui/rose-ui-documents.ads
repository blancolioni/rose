private with Ada.Containers.Indefinite_Ordered_Maps;
private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;

package Rose.UI.Documents is

   --  A page's tree of elements and text (ADR 0066, section 1), as
   --  Rose.UI.Html reads it. Each node has a Node_Id, which stays the same
   --  while the document lives. The elements and attributes are those of
   --  ADR 0066, section 2, and their names are HTML's.

   type Element_Kind is
     (Html_Element, Head_Element, Body_Element, Title_Element,
      Meta_Element, Link_Element, Style_Element,
      Div_Element, Section_Element, Header_Element, Footer_Element,
      Nav_Element, Main_Element,
      P_Element, H1_Element, H2_Element, H3_Element,
      Span_Element, B_Element, I_Element, Br_Element, Label_Element,
      Button_Element, Input_Element, Textarea_Element,
      Select_Element, Option_Element, Progress_Element,
      Img_Element, Canvas_Element);

   function Tag_Name (Kind : Element_Kind) return String;
   --  The element's name in HTML, in lower case: "div" for Div_Element.

   procedure Find_Element
     (Name  : String;
      Found : out Boolean;
      Kind  : out Element_Kind);
   --  The element whose Tag_Name is Name, which is in lower case.

   function Is_Void (Kind : Element_Kind) return Boolean
   is (Kind in Meta_Element | Link_Element | Br_Element | Input_Element
         | Img_Element);
   --  An element that has no content and no end tag.

   function Is_Raw_Text (Kind : Element_Kind) return Boolean
   is (Kind in Title_Element | Style_Element | Textarea_Element);
   --  An element whose content is text up to its end tag, with no
   --  elements in it.

   type Attribute_Kind is
     (Id_Attribute, Class_Attribute, Style_Attribute, Hidden_Attribute,
      Title_Attribute, Data_Action_Attribute, Lang_Attribute,
      Charset_Attribute, Rel_Attribute, Href_Attribute, For_Attribute,
      Disabled_Attribute, Type_Attribute, Name_Attribute,
      Value_Attribute, Checked_Attribute, Selected_Attribute,
      Placeholder_Attribute, Maxlength_Attribute, Size_Attribute,
      Max_Attribute, Src_Attribute, Alt_Attribute,
      Width_Attribute, Height_Attribute);

   function Attribute_Name (Kind : Attribute_Kind) return String;
   --  The attribute's name in HTML: "data-action" for
   --  Data_Action_Attribute.

   procedure Find_Attribute
     (Name  : String;
      Found : out Boolean;
      Kind  : out Attribute_Kind);
   --  The attribute whose Attribute_Name is Name, which is in lower case.

   function Is_Boolean (Kind : Attribute_Kind) return Boolean
   is (Kind in Hidden_Attribute | Disabled_Attribute | Checked_Attribute
         | Selected_Attribute);
   --  An attribute that is either there or not, and may be written
   --  without a value.

   type Node_Id is new Natural;
   No_Node : constant Node_Id := 0;

   type Document is tagged private;

   function Root (Doc : Document) return Node_Id;
   --  The html element, or No_Node if the document is empty.

   function Last_Node (Doc : Document) return Node_Id;
   --  The highest Node_Id in the document, or No_Node if it is empty.
   --  Every Node_Id from 1 to Last_Node is a node.

   function Is_Element (Doc : Document; Node : Node_Id) return Boolean
     with Pre => Node /= No_Node;
   --  True for an element, False for text.

   function Kind (Doc : Document; Node : Node_Id) return Element_Kind
     with Pre => Is_Element (Doc, Node);

   function Text (Doc : Document; Node : Node_Id) return String
     with Pre => not Is_Element (Doc, Node);
   --  A text node's text, in UTF-8, with its entities replaced.

   function Line (Doc : Document; Node : Node_Id) return Positive
     with Pre => Node /= No_Node;
   --  The line of the page that the node starts on.

   function Parent (Doc : Document; Node : Node_Id) return Node_Id
     with Pre => Node /= No_Node;

   function First_Child (Doc : Document; Node : Node_Id) return Node_Id
     with Pre => Node /= No_Node;

   function Last_Child (Doc : Document; Node : Node_Id) return Node_Id
     with Pre => Node /= No_Node;

   function Next_Sibling (Doc : Document; Node : Node_Id) return Node_Id
     with Pre => Node /= No_Node;

   function Child_Element
     (Doc  : Document;
      Node : Node_Id;
      Kind : Element_Kind)
      return Node_Id
     with Pre => Is_Element (Doc, Node);
   --  The first child of Node that is a Kind element, or No_Node.

   function Has_Attribute
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
      return Boolean
     with Pre => Is_Element (Doc, Node);

   function Attribute
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
      return String
     with Pre => Is_Element (Doc, Node);
   --  The attribute's value, or "" if the element hasn't the attribute.

   function Has_Class
     (Doc  : Document;
      Node : Node_Id;
      Name : String)
      return Boolean
     with Pre => Is_Element (Doc, Node);
   --  True if Name is one of the words of Node's class attribute.

   function Element_By_Id (Doc : Document; Id : String) return Node_Id;
   --  The element whose id is Id, or No_Node.

   procedure Append_Element
     (Doc    : in out Document;
      Parent : Node_Id;
      Kind   : Element_Kind;
      Line   : Positive;
      Node   : out Node_Id)
     with Pre => (if Parent = No_Node then Root (Doc) = No_Node
                  else Is_Element (Doc, Parent));
   --  A new element, as the last child of Parent, or as the root if Parent
   --  is No_Node.

   procedure Append_Text
     (Doc    : in out Document;
      Parent : Node_Id;
      Text   : String;
      Line   : Positive)
     with Pre => Is_Element (Doc, Parent);
   --  New text, as the last child of Parent.

   procedure Set_Attribute
     (Doc       : in out Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Value     : String)
     with Pre => Is_Element (Doc, Node)
     and then (if Attribute = Id_Attribute
               then Element_By_Id (Doc, Value) in No_Node | Node);
   --  Give Node the attribute, with Value, which is "" for a boolean
   --  attribute. An id must not be another element's.

   procedure Set_Text
     (Doc  : in out Document;
      Node : Node_Id;
      Text : String)
     with Pre => not Is_Element (Doc, Node);
   --  Replace the text of the text node Node with Text, which is UTF-8.

   procedure Remove_Attribute
     (Doc       : in out Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
     with Pre => Is_Element (Doc, Node);
   --  Take the attribute from Node, if it has it.

   procedure Remove
     (Doc  : in out Document;
      Node : Node_Id)
     with Pre => Node /= No_Node and then Node /= Root (Doc);
   --  Take Node, and everything in it, out of the tree (#1675). Its
   --  Node_Ids are never used again, and it keeps its own children, but
   --  it has no parent, and no id of an element in it is found any more.

   procedure Remove_Children
     (Doc  : in out Document;
      Node : Node_Id)
     with Pre => Is_Element (Doc, Node);
   --  Remove each child of Node.

   function Is_In_Tree (Doc : Document; Node : Node_Id) return Boolean;
   --  True if Node is the root or inside it: it hasn't been removed, nor
   --  has an element that contains it.

private

   use Ada.Strings.Unbounded;

   type Attribute_Values is array (Attribute_Kind) of Unbounded_String;
   type Attribute_Flags is array (Attribute_Kind) of Boolean;

   type Node_Record is record
      Element      : Boolean := True;
      Kind         : Element_Kind := Div_Element;
      Text         : Unbounded_String;
      Present      : Attribute_Flags := (others => False);
      Values       : Attribute_Values;
      Line         : Positive := 1;
      Parent       : Node_Id := No_Node;
      First_Child  : Node_Id := No_Node;
      Last_Child   : Node_Id := No_Node;
      Next_Sibling : Node_Id := No_Node;
   end record;

   subtype Real_Node_Id is Node_Id range 1 .. Node_Id'Last;

   package Node_Vectors is
     new Ada.Containers.Vectors (Real_Node_Id, Node_Record);

   package Id_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, Node_Id);

   type Document is tagged record
      Nodes : Node_Vectors.Vector;
      Ids   : Id_Maps.Map;
   end record;

   function Root (Doc : Document) return Node_Id
   is (if Doc.Nodes.Is_Empty then No_Node else 1);

   function Last_Node (Doc : Document) return Node_Id
   is (if Doc.Nodes.Is_Empty then No_Node else Doc.Nodes.Last_Index);

   function Is_Element (Doc : Document; Node : Node_Id) return Boolean
   is (Doc.Nodes (Node).Element);

   function Kind (Doc : Document; Node : Node_Id) return Element_Kind
   is (Doc.Nodes (Node).Kind);

   function Text (Doc : Document; Node : Node_Id) return String
   is (To_String (Doc.Nodes (Node).Text));

   function Line (Doc : Document; Node : Node_Id) return Positive
   is (Doc.Nodes (Node).Line);

   function Parent (Doc : Document; Node : Node_Id) return Node_Id
   is (Doc.Nodes (Node).Parent);

   function First_Child (Doc : Document; Node : Node_Id) return Node_Id
   is (Doc.Nodes (Node).First_Child);

   function Last_Child (Doc : Document; Node : Node_Id) return Node_Id
   is (Doc.Nodes (Node).Last_Child);

   function Next_Sibling (Doc : Document; Node : Node_Id) return Node_Id
   is (Doc.Nodes (Node).Next_Sibling);

   function Has_Attribute
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
      return Boolean
   is (Doc.Nodes (Node).Present (Attribute));

   function Attribute
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
      return String
   is (To_String (Doc.Nodes (Node).Values (Attribute)));

end Rose.UI.Documents;
