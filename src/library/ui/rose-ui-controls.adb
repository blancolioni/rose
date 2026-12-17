with Rose.UI.Css;
with Rose.UI.Pages;

package body Rose.UI.Controls is

   use Rose.UI.Documents;

   function Option_At
     (Item  : Select_Box;
      Index : Positive)
      return Node_Id;
   --  The option numbered Index, or No_Node if there are fewer.

   ------------
   -- Action --
   ------------

   function Action (Item : Element) return String is
      Doc : Document renames Item.Page.Doc.Element.all;
   begin
      if Doc.Has_Attribute (Item.Node, Data_Action_Attribute) then
         return Doc.Attribute (Item.Node, Data_Action_Attribute);
      end if;
      return Doc.Attribute (Item.Node, Id_Attribute);
   end Action;

   ---------------
   -- Add_Class --
   ---------------

   procedure Add_Class (Item : Element; Name : String) is
   begin
      Item.Page.Add_Class (Item.Node, Name);
   end Add_Class;

   -----------------
   -- Append_Html --
   -----------------

   procedure Append_Html (Item : Element; Html : String) is
   begin
      Item.Page.Append_Html (Item.Node, Html);
   end Append_Html;

   -------------
   -- Changed --
   -------------

   procedure Changed (Item : Canvas) is
   begin
      Item.Page.Canvas_Changed (Item.Node);
   end Changed;

   -----------
   -- Focus --
   -----------

   procedure Focus (Item : Element) is
   begin
      Item.Page.Set_Focus (Item.Node);
   end Focus;

   ---------------
   -- Has_Class --
   ---------------

   function Has_Class (Item : Element; Name : String) return Boolean is
   begin
      return Item.Page.Doc.Has_Class (Item.Node, Name);
   end Has_Class;

   --------
   -- Id --
   --------

   function Id (Item : Element) return String is
   begin
      return Item.Page.Doc.Attribute (Item.Node, Id_Attribute);
   end Id;

   ----------------
   -- Is_Checked --
   ----------------

   function Is_Checked (Item : Check_Box) return Boolean is
   begin
      return Item.Page.State (Item.Node, Rose.UI.Css.Checked);
   end Is_Checked;

   -----------------
   -- Is_Disabled --
   -----------------

   function Is_Disabled (Item : Element) return Boolean is
   begin
      return Item.Page.State (Item.Node, Rose.UI.Css.Disabled);
   end Is_Disabled;

   ---------------
   -- Is_Hidden --
   ---------------

   function Is_Hidden (Item : Element) return Boolean is
   begin
      return Item.Page.Doc.Has_Attribute (Item.Node, Hidden_Attribute);
   end Is_Hidden;

   ----------
   -- Make --
   ----------

   function Make
     (Page : Page_Access;
      Node : Rose.UI.Documents.Node_Id)
      return Element
   is
   begin
      return (Page => Page, Node => Node);
   end Make;

   ----------
   -- Node --
   ----------

   function Node (Item : Element) return Rose.UI.Documents.Node_Id is
   begin
      return Item.Node;
   end Node;

   ---------------
   -- Option_At --
   ---------------

   function Option_At
     (Item  : Select_Box;
      Index : Positive)
      return Node_Id
   is
      Doc   : Document renames Item.Page.Doc.Element.all;
      Child : Node_Id := Doc.First_Child (Item.Node);
      Count : Natural := 0;
   begin
      while Child /= No_Node loop
         if Doc.Is_Element (Child) and then Doc.Kind (Child) = Option_Element
         then
            Count := Count + 1;
            if Count = Index then
               return Child;
            end if;
         end if;
         Child := Doc.Next_Sibling (Child);
      end loop;
      return No_Node;
   end Option_At;

   ------------------
   -- Option_Count --
   ------------------

   function Option_Count (Item : Select_Box) return Natural is
      Doc   : Document renames Item.Page.Doc.Element.all;
      Child : Node_Id := Doc.First_Child (Item.Node);
      Count : Natural := 0;
   begin
      while Child /= No_Node loop
         if Doc.Is_Element (Child) and then Doc.Kind (Child) = Option_Element
         then
            Count := Count + 1;
         end if;
         Child := Doc.Next_Sibling (Child);
      end loop;
      return Count;
   end Option_Count;

   ------------
   -- Pixels --
   ------------

   function Pixels (Item : Canvas) return Rose.Drawing.Bitmap is
   begin
      return Item.Page.Canvas (Item.Node);
   end Pixels;

   ------------
   -- Remove --
   ------------

   procedure Remove (Item : Element) is
   begin
      Item.Page.Remove (Item.Node);
   end Remove;

   ------------------
   -- Remove_Class --
   ------------------

   procedure Remove_Class (Item : Element; Name : String) is
   begin
      Item.Page.Remove_Class (Item.Node, Name);
   end Remove_Class;

   --------------
   -- Selected --
   --------------

   function Selected (Item : Select_Box) return Natural is
      Chosen : constant Node_Id := Item.Page.Selected_Option (Item.Node);
   begin
      if Chosen /= No_Node then
         for Index in 1 .. Option_Count (Item) loop
            if Option_At (Item, Index) = Chosen then
               return Index;
            end if;
         end loop;
      end if;
      return 0;
   end Selected;

   --------------------
   -- Selected_Value --
   --------------------

   function Selected_Value (Item : Select_Box) return String is
      Doc    : Document renames Item.Page.Doc.Element.all;
      Chosen : constant Node_Id := Item.Page.Selected_Option (Item.Node);
   begin
      if Chosen = No_Node then
         return "";
      elsif Doc.Has_Attribute (Chosen, Value_Attribute) then
         return Doc.Attribute (Chosen, Value_Attribute);
      else
         return Item.Page.Element_Text (Chosen);
      end if;
   end Selected_Value;

   -----------------
   -- Set_Checked --
   -----------------

   procedure Set_Checked (Item : Check_Box; Checked : Boolean := True) is
   begin
      Item.Page.Set_Checked (Item.Node, Checked);
   end Set_Checked;

   ------------------
   -- Set_Disabled --
   ------------------

   procedure Set_Disabled (Item : Element; Disabled : Boolean := True) is
   begin
      Item.Page.Set_Disabled (Item.Node, Disabled);
   end Set_Disabled;

   ----------------
   -- Set_Hidden --
   ----------------

   procedure Set_Hidden (Item : Element; Hidden : Boolean := True) is
   begin
      Item.Page.Set_Hidden (Item.Node, Hidden);
   end Set_Hidden;

   ------------------
   -- Set_Selected --
   ------------------

   procedure Set_Selected (Item : Select_Box; Index : Natural) is
   begin
      Item.Page.Select_Option
        (Item.Node, (if Index = 0 then No_Node else Option_At (Item, Index)));
   end Set_Selected;

   ----------------
   -- Set_Source --
   ----------------

   procedure Set_Source (Item : Image; Path : String) is
   begin
      Item.Page.Set_Source (Item.Node, Path);
   end Set_Source;

   --------------
   -- Set_Text --
   --------------

   procedure Set_Text (Item : Element; Text : String) is
   begin
      Item.Page.Set_Content (Item.Node, Text);
   end Set_Text;

   --------------
   -- Set_Text --
   --------------

   overriding procedure Set_Text (Item : Text_Input; Text : String) is
   begin
      Item.Page.Set_Value (Item.Node, Text);
   end Set_Text;

   ----------
   -- Text --
   ----------

   function Text (Item : Element) return String is
   begin
      return Item.Page.Element_Text (Item.Node);
   end Text;

   ----------
   -- Text --
   ----------

   overriding function Text (Item : Text_Input) return String is
   begin
      return Item.Page.Value (Item.Node);
   end Text;

end Rose.UI.Controls;
