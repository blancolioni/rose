package body Rose.UI.Documents is

   procedure Link
     (Doc    : in out Document;
      Parent : Node_Id;
      Item   : Node_Record;
      Node   : out Node_Id);
   --  Append Item to the document, as the last child of Parent, if Parent
   --  isn't No_Node.

   procedure Forget_Ids (Doc : in out Document; Node : Node_Id);
   --  Forget the ids of Node and the elements in it.

   --------------------
   -- Append_Element --
   --------------------

   procedure Append_Element
     (Doc    : in out Document;
      Parent : Node_Id;
      Kind   : Element_Kind;
      Line   : Positive;
      Node   : out Node_Id)
   is
      Item : Node_Record;
   begin
      Item.Element := True;
      Item.Kind := Kind;
      Item.Line := Line;
      Link (Doc, Parent, Item, Node);
   end Append_Element;

   -----------------
   -- Append_Text --
   -----------------

   procedure Append_Text
     (Doc    : in out Document;
      Parent : Node_Id;
      Text   : String;
      Line   : Positive)
   is
      Item : Node_Record;
      Node : Node_Id;
   begin
      Item.Element := False;
      Item.Text := To_Unbounded_String (Text);
      Item.Line := Line;
      Link (Doc, Parent, Item, Node);
   end Append_Text;

   --------------------
   -- Attribute_Name --
   --------------------

   function Attribute_Name (Kind : Attribute_Kind) return String is
   begin
      case Kind is
         when Id_Attribute          => return "id";
         when Class_Attribute       => return "class";
         when Style_Attribute       => return "style";
         when Hidden_Attribute      => return "hidden";
         when Title_Attribute       => return "title";
         when Data_Action_Attribute => return "data-action";
         when Lang_Attribute        => return "lang";
         when Charset_Attribute     => return "charset";
         when Rel_Attribute         => return "rel";
         when Href_Attribute        => return "href";
         when For_Attribute         => return "for";
         when Disabled_Attribute    => return "disabled";
         when Type_Attribute        => return "type";
         when Name_Attribute        => return "name";
         when Value_Attribute       => return "value";
         when Checked_Attribute     => return "checked";
         when Selected_Attribute    => return "selected";
         when Placeholder_Attribute => return "placeholder";
         when Maxlength_Attribute   => return "maxlength";
         when Size_Attribute        => return "size";
         when Max_Attribute         => return "max";
         when Src_Attribute         => return "src";
         when Alt_Attribute         => return "alt";
         when Width_Attribute       => return "width";
         when Height_Attribute      => return "height";
      end case;
   end Attribute_Name;

   -------------------
   -- Child_Element --
   -------------------

   function Child_Element
     (Doc  : Document;
      Node : Node_Id;
      Kind : Element_Kind)
      return Node_Id
   is
      Child : Node_Id := Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Doc.Is_Element (Child) and then Doc.Kind (Child) = Kind then
            return Child;
         end if;
         Child := Doc.Next_Sibling (Child);
      end loop;
      return No_Node;
   end Child_Element;

   -------------------
   -- Element_By_Id --
   -------------------

   function Element_By_Id (Doc : Document; Id : String) return Node_Id is
      Position : constant Id_Maps.Cursor := Doc.Ids.Find (Id);
   begin
      if Id_Maps.Has_Element (Position) then
         return Id_Maps.Element (Position);
      else
         return No_Node;
      end if;
   end Element_By_Id;

   --------------------
   -- Find_Attribute --
   --------------------

   procedure Find_Attribute
     (Name  : String;
      Found : out Boolean;
      Kind  : out Attribute_Kind)
   is
   begin
      for K in Attribute_Kind loop
         if Attribute_Name (K) = Name then
            Found := True;
            Kind := K;
            return;
         end if;
      end loop;
      Found := False;
      Kind := Attribute_Kind'First;
   end Find_Attribute;

   ------------------
   -- Find_Element --
   ------------------

   procedure Find_Element
     (Name  : String;
      Found : out Boolean;
      Kind  : out Element_Kind)
   is
   begin
      for K in Element_Kind loop
         if Tag_Name (K) = Name then
            Found := True;
            Kind := K;
            return;
         end if;
      end loop;
      Found := False;
      Kind := Element_Kind'First;
   end Find_Element;

   ----------------
   -- Forget_Ids --
   ----------------

   procedure Forget_Ids (Doc : in out Document; Node : Node_Id) is
      Child : Node_Id := Doc.Nodes (Node).First_Child;
   begin
      if Doc.Nodes (Node).Element
        and then Doc.Nodes (Node).Present (Id_Attribute)
      then
         Doc.Ids.Exclude (To_String (Doc.Nodes (Node).Values (Id_Attribute)));
      end if;

      while Child /= No_Node loop
         Forget_Ids (Doc, Child);
         Child := Doc.Nodes (Child).Next_Sibling;
      end loop;
   end Forget_Ids;

   ---------------
   -- Has_Class --
   ---------------

   function Has_Class
     (Doc  : Document;
      Node : Node_Id;
      Name : String)
      return Boolean
   is
      Classes : constant String := Doc.Attribute (Node, Class_Attribute);
      First   : Positive := Classes'First;
   begin
      if Name = "" then
         return False;
      end if;

      while First <= Classes'Last loop
         if Classes (First) in ' ' | ASCII.HT | ASCII.LF | ASCII.CR
           | ASCII.FF
         then
            First := First + 1;
         else
            declare
               Last : Positive := First;
            begin
               while Last < Classes'Last
                 and then Classes (Last + 1) not in
                   ' ' | ASCII.HT | ASCII.LF | ASCII.CR | ASCII.FF
               loop
                  Last := Last + 1;
               end loop;

               if Classes (First .. Last) = Name then
                  return True;
               end if;

               exit when Last = Classes'Last;
               First := Last + 1;
            end;
         end if;
      end loop;
      return False;
   end Has_Class;

   ----------------
   -- Is_In_Tree --
   ----------------

   function Is_In_Tree (Doc : Document; Node : Node_Id) return Boolean is
      Current : Node_Id := Node;
   begin
      if Node = No_Node or else Node > Doc.Last_Node then
         return False;
      end if;

      while Doc.Nodes (Current).Parent /= No_Node loop
         Current := Doc.Nodes (Current).Parent;
      end loop;
      return Current = Doc.Root;
   end Is_In_Tree;

   ----------
   -- Link --
   ----------

   procedure Link
     (Doc    : in out Document;
      Parent : Node_Id;
      Item   : Node_Record;
      Node   : out Node_Id)
   is
      New_Item : Node_Record := Item;
   begin
      New_Item.Parent := Parent;
      Doc.Nodes.Append (New_Item);
      Node := Doc.Nodes.Last_Index;

      if Parent /= No_Node then
         declare
            Last : constant Node_Id := Doc.Nodes (Parent).Last_Child;
         begin
            if Last = No_Node then
               Doc.Nodes (Parent).First_Child := Node;
            else
               Doc.Nodes (Last).Next_Sibling := Node;
            end if;
            Doc.Nodes (Parent).Last_Child := Node;
         end;
      end if;
   end Link;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (Doc  : in out Document;
      Node : Node_Id)
   is
      Parent : constant Node_Id := Doc.Nodes (Node).Parent;
   begin
      if Parent = No_Node then
         return;
      end if;

      Forget_Ids (Doc, Node);

      declare
         Next     : constant Node_Id := Doc.Nodes (Node).Next_Sibling;
         Previous : Node_Id := No_Node;
         Child    : Node_Id := Doc.Nodes (Parent).First_Child;
      begin
         while Child /= Node loop
            Previous := Child;
            Child := Doc.Nodes (Child).Next_Sibling;
         end loop;

         if Previous = No_Node then
            Doc.Nodes (Parent).First_Child := Next;
         else
            Doc.Nodes (Previous).Next_Sibling := Next;
         end if;

         if Doc.Nodes (Parent).Last_Child = Node then
            Doc.Nodes (Parent).Last_Child := Previous;
         end if;
      end;

      Doc.Nodes (Node).Parent := No_Node;
      Doc.Nodes (Node).Next_Sibling := No_Node;
   end Remove;

   ----------------------
   -- Remove_Attribute --
   ----------------------

   procedure Remove_Attribute
     (Doc       : in out Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind)
   is
   begin
      if not Doc.Nodes (Node).Present (Attribute) then
         return;
      end if;

      if Attribute = Id_Attribute then
         Doc.Ids.Exclude (To_String (Doc.Nodes (Node).Values (Id_Attribute)));
      end if;

      Doc.Nodes (Node).Present (Attribute) := False;
      Doc.Nodes (Node).Values (Attribute) := Null_Unbounded_String;
   end Remove_Attribute;

   ---------------------
   -- Remove_Children --
   ---------------------

   procedure Remove_Children
     (Doc  : in out Document;
      Node : Node_Id)
   is
   begin
      while Doc.Nodes (Node).First_Child /= No_Node loop
         Remove (Doc, Doc.Nodes (Node).First_Child);
      end loop;
   end Remove_Children;

   -------------------
   -- Set_Attribute --
   -------------------

   procedure Set_Attribute
     (Doc       : in out Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Value     : String)
   is
   begin
      if Attribute = Id_Attribute and then Doc.Nodes (Node).Present
        (Id_Attribute)
      then
         Doc.Ids.Exclude (To_String (Doc.Nodes (Node).Values (Id_Attribute)));
      end if;

      Doc.Nodes (Node).Present (Attribute) := True;
      Doc.Nodes (Node).Values (Attribute) := To_Unbounded_String (Value);

      if Attribute = Id_Attribute then
         Doc.Ids.Include (Value, Node);
      end if;
   end Set_Attribute;

   --------------
   -- Set_Text --
   --------------

   procedure Set_Text
     (Doc  : in out Document;
      Node : Node_Id;
      Text : String)
   is
      Item : Node_Record := Doc.Nodes (Node);
   begin
      Item.Text := To_Unbounded_String (Text);
      Doc.Nodes.Replace_Element (Node, Item);
   end Set_Text;

   --------------
   -- Tag_Name --
   --------------

   function Tag_Name (Kind : Element_Kind) return String is
   begin
      case Kind is
         when Html_Element     => return "html";
         when Head_Element     => return "head";
         when Body_Element     => return "body";
         when Title_Element    => return "title";
         when Meta_Element     => return "meta";
         when Link_Element     => return "link";
         when Style_Element    => return "style";
         when Div_Element      => return "div";
         when Section_Element  => return "section";
         when Header_Element   => return "header";
         when Footer_Element   => return "footer";
         when Nav_Element      => return "nav";
         when Main_Element     => return "main";
         when P_Element        => return "p";
         when H1_Element       => return "h1";
         when H2_Element       => return "h2";
         when H3_Element       => return "h3";
         when Span_Element     => return "span";
         when B_Element        => return "b";
         when I_Element        => return "i";
         when Br_Element       => return "br";
         when Label_Element    => return "label";
         when Button_Element   => return "button";
         when Input_Element    => return "input";
         when Textarea_Element => return "textarea";
         when Select_Element   => return "select";
         when Option_Element   => return "option";
         when Progress_Element => return "progress";
         when Img_Element      => return "img";
         when Canvas_Element   => return "canvas";
      end case;
   end Tag_Name;

end Rose.UI.Documents;
