with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;

with Rose.Images.QOI;

with Rose.UI.Css_Parser;
with Rose.UI.Html;
with Rose.UI.Library;
with Rose.UI.Pages.Interaction;

package body Rose.UI.Pages is

   use Rose.UI.Boxes;
   use Rose.UI.Documents;
   use Rose.UI.Styles;

   Max_Damage : constant := 32;
   --  The most rectangles that damage keeps apart.

   Max_Canvas_Side : constant := 4096;
   --  The widest and tallest canvas, as for an image.

   White : constant Rose.Drawing.Pixel := 16#FF_FFFF#;

   procedure Free is
     new Ada.Unchecked_Deallocation (Raster, Raster_Access);

   procedure Clear_Rasters (Item : in out Page);
   --  Free the pixels of the page's images and canvases, and forget them.

   procedure Load_Image
     (Item   : in out Page;
      Node   : Node_Id;
      Path   : String;
      Source : String);
   --  Read the QOI image in the file Path for the <img> Node, which is on
   --  a line of Source.

   procedure New_Canvas (Item : in out Page; Node : Node_Id);
   --  White pixels for the <canvas> Node.

   function Directory_Of (Path : String) return String;
   --  The directory of the file Path, or "" if Path has no "/".

   function Image (Value : Natural) return String
   is (Ada.Strings.Fixed.Trim (Natural'Image (Value), Ada.Strings.Left));

   function Join (Base, Href : String) return String;
   --  Href, relative to the directory Base, unless it starts with "/" or
   --  Base is "".

   procedure Load_Document
     (Item   : in out Page;
      Text   : String;
      Source : String;
      Base   : String);
   --  Load the page Text, whose links are relative to Base.

   function Read_File (Path : String) return String;
   --  The contents of the file Path. Raises Name_Error, Use_Error or
   --  Device_Error if it can't be read.

   function Is_Within (Doc : Document; Node, Ancestor : Node_Id)
      return Boolean;
   --  Node is Ancestor or one of its descendants.

   type Control_Kind is
     (Any_Control, Button_Control, Text_Control, Area_Control,
      Check_Control, Select_Control, Image_Control, Canvas_Control);
   --  What a lookup by id wants.

   procedure Dispatch (Item : in out Page'Class);
   --  Give each pending event to its control's handler, if it has one.

   procedure Forget_Removed (Item : in out Page);
   --  After nodes are removed: forget the focus, the pointer's targets
   --  and the pixels of what is no longer on the page.

   procedure Grow (Item : in out Page);
   --  Give each node that was added a place in the page's lists.

   function Lookup
     (Item : Page;
      Id   : String;
      Kind : Control_Kind)
      return Node_Id;
   --  The element whose id is Id, if it is a Kind control. Raises
   --  Control_Error otherwise.

   procedure Prepare
     (Item     : in out Page;
      From, To : Node_Id;
      Source   : String;
      Base     : String);
   --  Read the stylesheets, style attributes, images and canvases of the
   --  elements from From to To, and give them their first states.

   ---------------
   -- Add_Class --
   ---------------

   procedure Add_Class
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Name : String)
   is
      Classes : constant String :=
        Item.Doc.Attribute (Node, Class_Attribute);
   begin
      if Name = "" or else Item.Doc.Has_Class (Node, Name) then
         return;
      end if;

      Item.Doc.Set_Attribute
        (Node, Class_Attribute,
         (if Classes = "" then Name else Classes & " " & Name));
      Restyle (Item, Node);
      Changed (Item, Node);
   end Add_Class;

   ----------------
   -- Add_Damage --
   ----------------

   procedure Add_Damage (Item : in out Page; Area : Rectangle) is
      Cut : constant Rectangle :=
        Intersection (Area, (0, 0, Item.Width, Item.Height));
   begin
      if Is_Empty (Cut) then
         return;
      end if;

      for Old of Item.Damage loop
         if Intersection (Old, Cut) = Cut then
            return;
         end if;
      end loop;

      declare
         Index : Positive := 1;
      begin
         while Index <= Item.Damage.Last_Index loop
            if Intersection (Item.Damage (Index), Cut) = Item.Damage (Index)
            then
               Item.Damage.Delete (Index);
            else
               Index := Index + 1;
            end if;
         end loop;
      end;

      if Natural (Item.Damage.Length) >= Max_Damage then
         declare
            All_Of : Rectangle := Cut;
         begin
            for Old of Item.Damage loop
               All_Of := Union (All_Of, Old);
            end loop;
            Item.Damage.Clear;
            Item.Damage.Append (All_Of);
         end;
      else
         Item.Damage.Append (Cut);
      end if;
   end Add_Damage;

   -----------------
   -- Append_Html --
   -----------------

   procedure Append_Html
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Html : String)
   is
      Old_Last : constant Node_Id := Item.Doc.Last_Node;
      Previous : constant Node_Id := Item.Doc.Last_Child (Node);
   begin
      Rose.UI.Html.Parse_Fragment (Item.Doc, Node, Html, "fragment");
      Grow (Item);

      begin
         Prepare (Item, Old_Last + 1, Item.Doc.Last_Node,
                  Ada.Strings.Unbounded.To_String (Item.Source),
                  Ada.Strings.Unbounded.To_String (Item.Base));
      exception
         when Load_Error =>

            --  An image in the fragment can't be read: take the fragment
            --  away again.

            while Item.Doc.Last_Child (Node) /= Previous loop
               Item.Doc.Remove (Item.Doc.Last_Child (Node));
            end loop;
            Forget_Removed (Item);
            raise;
      end;

      Restyle (Item, Node);
      Changed (Item, Node);
   end Append_Html;
   ----------------------
   -- Attribute_Number --
   ----------------------

   function Attribute_Number
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Default   : Natural)
      return Natural
   is
      Text   : constant String := Doc.Attribute (Node, Attribute);
      Result : Natural := 0;
   begin
      if Text'Length = 0 or else Text'Length > 6 then
         return Default;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Result := Result * 10 + Character'Pos (Ch) - Character'Pos ('0');
      end loop;
      return Result;
   end Attribute_Number;

   ---------
   -- Box --
   ---------

   function Box
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Box
   is
   begin
      if not Item.Laid_Out or else Integer (Node) > Item.Boxes.Last_Index
      then
         return (others => <>);
      end if;
      return Item.Boxes (Positive (Node));
   end Box;

   ------------
   -- Button --
   ------------

   function Button
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Button
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Button_Control));
   end Button;
   ------------
   -- Canvas --
   ------------

   function Canvas
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.Drawing.Bitmap
   is
   begin
      if Node = No_Node or else not Item.Rasters.Contains (Node)
        or else Item.Doc.Kind (Node) /= Canvas_Element
      then
         raise Constraint_Error with "not a canvas";
      end if;

      declare
         Picture : constant Raster_Access := Item.Rasters.Element (Node);
      begin
         if Picture.Size = 0 then
            return (others => <>);
         end if;
         return Rose.Drawing.To_Bitmap
           (Picture.Pixels (1)'Address, Picture.Width, Picture.Height);
      end;
   end Canvas;

   ------------
   -- Canvas --
   ------------

   function Canvas
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Canvas
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Canvas_Control));
   end Canvas;
   --------------------
   -- Canvas_Changed --
   --------------------

   procedure Canvas_Changed
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
   is
   begin
      Add_Damage (Item, Screen_Box (Item, Node));
   end Canvas_Changed;

   -----------
   -- Caret --
   -----------

   function Caret (Item : Page) return Natural is
   begin
      return Item.Caret;
   end Caret;
   -------------
   -- Changed --
   -------------

   procedure Changed
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
   is
      Nodes : Node_Vectors.Vector;
   begin
      if Node = No_Node then
         if Item.Laid_Out then
            Rose.UI.Layout.Lay_Out
              (Item.Doc, Item.Styles, Item.Images, Item.Width, Item.Height,
               Item.Boxes);
            Add_Damage (Item, (0, 0, Item.Width, Item.Height));
         end if;
      else
         Nodes.Append (Node);
         Changed_Nodes (Item, Nodes);
      end if;
   end Changed;

   -------------------
   -- Changed_Nodes --
   -------------------

   procedure Changed_Nodes
     (Item  : in out Page;
      Nodes : Node_Vectors.Vector)
   is
   begin
      if not Item.Laid_Out then
         return;
      end if;

      declare
         Old : constant Box_List := Item.Boxes;
      begin
         Rose.UI.Layout.Lay_Out
           (Item.Doc, Item.Styles, Item.Images, Item.Width, Item.Height,
            Item.Boxes);

         for N in 1 .. Item.Boxes.Last_Index loop
            if N > Old.Last_Index
              or else Old (N) /= Item.Boxes (N)
              or else (for some Node of Nodes =>
                         Is_Within (Item.Doc, Node_Id (N), Node))
            then
               if N <= Old.Last_Index then
                  Add_Damage
                    (Item,
                     Rose.UI.Layout.Screen_Box (Item.Doc, Old, Node_Id (N)));
               end if;
               Add_Damage
                 (Item,
                  Rose.UI.Layout.Screen_Box
                    (Item.Doc, Item.Boxes, Node_Id (N)));
            end if;
         end loop;
      end;
   end Changed_Nodes;

   ---------------
   -- Check_Box --
   ---------------

   function Check_Box
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Check_Box
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Check_Control));
   end Check_Box;
   -------------------
   -- Clear_Rasters --
   -------------------

   procedure Clear_Rasters (Item : in out Page) is
   begin
      for Picture of Item.Rasters loop
         declare
            Old : Raster_Access := Picture;
         begin
            Free (Old);
         end;
      end loop;
      Item.Rasters.Clear;
   end Clear_Rasters;

   -----------
   -- Close --
   -----------

   procedure Close (Item : in out Page) is
   begin
      Item.Closed := True;
   end Close;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Item     : in out Page;
      Action   : String;
      Callback : Handler)
   is
   begin
      if Callback = null then
         Item.Handlers.Exclude (Action);
      else
         Item.Handlers.Include (Action, Callback);
      end if;
   end Connect;
   ------------
   -- Cursor --
   ------------

   function Cursor (Item : Page) return Rose.UI.Css.Keyword is
      Node : constant Node_Id :=
        Item.Element_At (Item.Pointer_X, Item.Pointer_Y);
   begin
      if Node = No_Node then
         return Rose.UI.Css.Default;
      end if;
      return Item.Styles (Positive (Node)).Cursor;
   end Cursor;
   ------------------
   -- Directory_Of --
   ------------------

   function Directory_Of (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (Path'First .. I - 1);
         end if;
      end loop;
      return "";
   end Directory_Of;

   --------------
   -- Dispatch --
   --------------

   procedure Dispatch (Item : in out Page'Class) is
   begin
      while not Item.Pending.Is_Empty loop
         declare
            Next : constant Pending_Event := Item.Pending.First_Element;
         begin
            Item.Pending.Delete_First;
            if Item.Doc.Is_In_Tree (Next.Node) then
               declare
                  Control : constant Rose.UI.Controls.Element :=
                    Rose.UI.Controls.Make
                      (Item'Unchecked_Access, Next.Node);
                  Action  : constant String := Control.Action;
               begin
                  if Action /= "" and then Item.Handlers.Contains (Action)
                  then
                     Item.Handlers.Element (Action).all
                       (Item, Control, Next.Event);
                  end if;
               end;
            end if;
         end;
      end loop;
   end Dispatch;
   ---------
   -- Doc --
   ---------

   function Doc (Item : aliased Page) return Document_Reference is
   begin
      return (Element => Item.Doc'Access);
   end Doc;

   -------------
   -- Element --
   -------------

   function Element
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Element
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Any_Control));
   end Element;
   ----------------
   -- Element_At --
   ----------------

   function Element_At
     (Item : Page;
      X, Y : Integer)
      return Rose.UI.Documents.Node_Id
   is
   begin
      if not Item.Laid_Out then
         return No_Node;
      end if;
      return Rose.UI.Layout.Element_At
        (Item.Doc, Item.Styles, Item.Boxes, X, Y);
   end Element_At;

   -------------------
   -- Element_By_Id --
   -------------------

   function Element_By_Id
     (Item : Page;
      Id   : String)
      return Rose.UI.Documents.Node_Id
   is
   begin
      return Item.Doc.Element_By_Id (Id);
   end Element_By_Id;

   ------------------
   -- Element_Text --
   ------------------

   function Element_Text
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return String
   is
      Result : Ada.Strings.Unbounded.Unbounded_String;

      procedure Add (Current : Node_Id);
      --  Add the text in Current to Result.

      ---------
      -- Add --
      ---------

      procedure Add (Current : Node_Id) is
         Child : Node_Id;
      begin
         if not Item.Doc.Is_Element (Current) then
            Ada.Strings.Unbounded.Append (Result, Item.Doc.Text (Current));
            return;
         end if;

         Child := Item.Doc.First_Child (Current);
         while Child /= No_Node loop
            Add (Child);
            Child := Item.Doc.Next_Sibling (Child);
         end loop;
      end Add;

   begin
      Add (Node);
      return Ada.Strings.Unbounded.To_String (Result);
   end Element_Text;
   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Item : in out Page) is
   begin
      Clear_Rasters (Item);
   end Finalize;

   -----------
   -- Focus --
   -----------

   function Focus (Item : Page) return Rose.UI.Documents.Node_Id is
   begin
      return Item.Focused;
   end Focus;
   --------------------
   -- Forget_Removed --
   --------------------

   procedure Forget_Removed (Item : in out Page) is
      Gone : Node_Vectors.Vector;
   begin
      if not Item.Doc.Is_In_Tree (Item.Focused) then
         Item.Focused := No_Node;
      end if;
      if not Item.Doc.Is_In_Tree (Item.Pressed) then
         Item.Pressed := No_Node;
      end if;
      if not Item.Doc.Is_In_Tree (Item.Captured) then
         Item.Captured := No_Node;
      end if;
      if not Item.Doc.Is_In_Tree (Item.Dragged) then
         Item.Dragged := No_Node;
      end if;

      --  The elements around one that was under the pointer are still in
      --  :hover: take it away from all of them, and let the next pointer
      --  event find what is under it.

      if not Item.Doc.Is_In_Tree (Item.Hovered) then
         Item.Hovered := No_Node;
         for Index in 1 .. Item.States.Last_Index loop
            if Item.States (Index) (Rose.UI.Css.Hover) then
               declare
                  States : Rose.UI.Css.Pseudo_Class_Set :=
                    Item.States (Index);
               begin
                  States (Rose.UI.Css.Hover) := False;
                  Item.States.Replace_Element (Index, States);
               end;
            end if;
         end loop;
         Restyle (Item, Item.Doc.Root);
      end if;

      for Position in Item.Rasters.Iterate loop
         if not Item.Doc.Is_In_Tree (Raster_Maps.Key (Position)) then
            Gone.Append (Raster_Maps.Key (Position));
         end if;
      end loop;

      for Node of Gone loop
         declare
            Old : Raster_Access := Item.Rasters.Element (Node);
         begin
            Free (Old);
            Item.Rasters.Delete (Node);
         end;
      end loop;
   end Forget_Removed;
   ----------
   -- Grow --
   ----------

   procedure Grow (Item : in out Page) is
      use type Ada.Containers.Count_Type;
      Count : constant Ada.Containers.Count_Type :=
        Ada.Containers.Count_Type (Item.Doc.Last_Node);
   begin
      if Item.Inline.Length < Count then
         Item.Inline.Append
           (Rose.UI.Css.Declaration_Vectors.Empty_Vector,
            Count - Item.Inline.Length);
      end if;
      if Item.States.Length < Count then
         Item.States.Append ((others => False), Count - Item.States.Length);
      end if;
      if Item.Styles.Length < Count then
         Item.Styles.Append (Initial, Count - Item.Styles.Length);
      end if;
      if Item.Images.Length < Count then
         Item.Images.Append ((others => <>), Count - Item.Images.Length);
      end if;
   end Grow;
   ------------
   -- Handle --
   ------------

   procedure Handle
     (Item  : in out Page;
      Input : Rose.UI.Events.Input)
   is
   begin
      Rose.UI.Pages.Interaction.Handle (Item, Input);
      Dispatch (Page'Class (Item));
   end Handle;
   ------------
   -- Height --
   ------------

   function Height (Item : Page) return Natural is
   begin
      return Item.Height;
   end Height;

   -----------
   -- Image --
   -----------

   function Image
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Image
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Image_Control));
   end Image;
   ---------------
   -- Is_Closed --
   ---------------

   function Is_Closed (Item : Page) return Boolean is
   begin
      return Item.Closed;
   end Is_Closed;
   ---------------
   -- Is_Within --
   ---------------

   function Is_Within (Doc : Document; Node, Ancestor : Node_Id)
      return Boolean
   is
      Current : Node_Id := Node;
   begin
      while Current /= No_Node loop
         if Current = Ancestor then
            return True;
         end if;
         Current := Doc.Parent (Current);
      end loop;
      return False;
   end Is_Within;

   ----------
   -- Join --
   ----------

   function Join (Base, Href : String) return String is
   begin
      if Base = "" or else (Href'Length > 0 and then Href (Href'First) = '/')
      then
         return Href;
      else
         return Base & "/" & Href;
      end if;
   end Join;

   ----------
   -- Load --
   ----------

   procedure Load (Item : in out Page; Path : String) is
      Text : Ada.Strings.Unbounded.Unbounded_String;
   begin
      begin
         Text := Ada.Strings.Unbounded.To_Unbounded_String
           (Read_File (Path));
      exception
         when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error
            | Ada.IO_Exceptions.Device_Error =>
            raise Load_Error with Path & ": the page can't be opened";
      end;

      Load_Document (Item, Ada.Strings.Unbounded.To_String (Text), Path,
                     Directory_Of (Path));
   end Load;

   -------------------
   -- Load_Document --
   -------------------

   procedure Load_Document
     (Item   : in out Page;
      Text   : String;
      Source : String;
      Base   : String)
   is
      Count    : Ada.Containers.Count_Type;
      Doc      : Document renames Item.Doc;
      Defaults : Ada.Strings.Unbounded.Unbounded_String;
   begin
      Doc := Rose.UI.Html.Parse (Text, Source);

      begin
         Defaults := Ada.Strings.Unbounded.To_Unbounded_String
           (Read_File (Rose.UI.Library.Default_Stylesheet));
      exception
         when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error
            | Ada.IO_Exceptions.Device_Error =>
            raise Load_Error with
              "the UI.Html library isn't installed: "
              & Rose.UI.Library.Default_Stylesheet & " can't be opened";
      end;
      Count := Ada.Containers.Count_Type (Doc.Last_Node);

      Item.Warnings.Clear;
      Item.Author.Clear;
      Item.Defaults := Rose.UI.Css_Parser.Parse_Stylesheet
        (Ada.Strings.Unbounded.To_String (Defaults),
         Rose.UI.Library.Default_Stylesheet, Item.Warnings);
      Item.Inline := Inline_Vectors.To_Vector
        (Rose.UI.Css.Declaration_Vectors.Empty_Vector, Count);
      Item.States := Rose.UI.Cascade.State_Vectors.To_Vector
        ((others => False), Count);
      Item.Styles := Style_Vectors.To_Vector (Initial, Count);
      Clear_Rasters (Item);
      Item.Images := Rose.UI.Layout.Image_Size_Vectors.To_Vector
        ((others => <>), Count);

      Item.Source := Ada.Strings.Unbounded.To_Unbounded_String (Source);
      Item.Base := Ada.Strings.Unbounded.To_Unbounded_String (Base);
      Item.Pending.Clear;
      Item.Focused := No_Node;
      Item.Hovered := No_Node;
      Item.Pressed := No_Node;
      Item.Captured := No_Node;
      Item.Dragged := No_Node;
      Item.Closed := False;
      Item.Caret := 0;
      Rose.Line_Editors.Lines.Clear (Item.Field);

      Prepare (Item, 1, Doc.Last_Node, Source, Base);

      Restyle (Item, Doc.Root);
      Item.Boxes.Clear;
      Item.Damage.Clear;
      Changed (Item, No_Node);
   end Load_Document;

   ----------------
   -- Load_Image --
   ----------------

   procedure Load_Image
     (Item   : in out Page;
      Node   : Node_Id;
      Path   : String;
      Source : String)
   is
      use Ada.Streams;

      Where    : constant String :=
        Source & ":" & Image (Item.Doc.Line (Node)) & ": " & Path;
      Data     : Ada.Strings.Unbounded.Unbounded_String;
      Position : Natural := 0;
      Picture  : Raster_Access;

      procedure Put_Row
        (Y   : Natural;
         Row : Rose.Images.QOI.Pixel_Row);

      procedure Read
        (Buffer : out Stream_Element_Array;
         Last   : out Stream_Element_Offset);

      procedure Start (Header : Rose.Images.QOI.Image_Header);

      procedure Decode is
        new Rose.Images.QOI.Decode (Read, Start, Put_Row);

      -------------
      -- Put_Row --
      -------------

      procedure Put_Row
        (Y   : Natural;
         Row : Rose.Images.QOI.Pixel_Row)
      is
      begin
         for X in Row'Range loop
            Picture.Pixels (Y * Picture.Width + X + 1) :=
              Rose.Drawing.Pixel (Row (X));
         end loop;
      end Put_Row;

      ----------
      -- Read --
      ----------

      procedure Read
        (Buffer : out Stream_Element_Array;
         Last   : out Stream_Element_Offset)
      is
         Count : constant Natural :=
           Natural'Min
             (Buffer'Length,
              Ada.Strings.Unbounded.Length (Data) - Position);
      begin
         for I in 1 .. Count loop
            Buffer (Buffer'First + Stream_Element_Offset (I - 1)) :=
              Stream_Element'Val
                (Character'Pos
                   (Ada.Strings.Unbounded.Element (Data, Position + I)));
         end loop;
         Position := Position + Count;
         Last := Buffer'First + Stream_Element_Offset (Count) - 1;
      end Read;

      -----------
      -- Start --
      -----------

      procedure Start (Header : Rose.Images.QOI.Image_Header) is
      begin
         Picture := new Raster (Header.Width * Header.Height);
         Picture.Width := Header.Width;
         Picture.Height := Header.Height;
         Picture.Alpha := True;
      end Start;

   begin
      begin
         Data := Ada.Strings.Unbounded.To_Unbounded_String
           (Read_File (Path));
      exception
         when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error
            | Ada.IO_Exceptions.Device_Error =>
            raise Load_Error with Where & " can't be opened";
      end;

      begin
         Decode;
      exception
         when E : Rose.Images.QOI.Format_Error =>
            if Picture /= null then
               Free (Picture);
            end if;
            raise Load_Error with
              Where & " isn't a QOI image: "
              & Ada.Exceptions.Exception_Message (E);
      end;

      Item.Rasters.Insert (Node, Picture);
      Item.Images.Replace_Element
        (Positive (Node), (True, Picture.Width, Picture.Height));
   end Load_Image;

   -----------------
   -- Load_String --
   -----------------

   procedure Load_String
     (Item   : in out Page;
      Text   : String;
      Source : String;
      Base   : String := "")
   is
   begin
      Load_Document (Item, Text, Source, Base);
   end Load_String;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Item : Page;
      Id   : String;
      Kind : Control_Kind)
      return Node_Id
   is
      Doc  : Document renames Item.Doc;
      Node : constant Node_Id := Doc.Element_By_Id (Id);
   begin
      if Node = No_Node then
         raise Control_Error with "no element has the id """ & Id & """";
      end if;

      declare
         Element : constant Element_Kind := Doc.Kind (Node);
         Is_Input : constant Boolean := Element = Input_Element;
         Matches : constant Boolean :=
           (case Kind is
               when Any_Control    => True,
               when Button_Control => Element = Button_Element,
               when Text_Control   => Is_Text_Field (Doc, Node),
               when Area_Control   => Element = Textarea_Element,
               when Check_Control  =>
                  Is_Input
                    and then Input_Type (Doc, Node) in "checkbox" | "radio",
               when Select_Control => Element = Select_Element,
               when Image_Control  => Element = Img_Element,
               when Canvas_Control => Element = Canvas_Element);
         Wanted : constant String :=
           (case Kind is
               when Any_Control    => "an element",
               when Button_Control => "a button",
               when Text_Control   => "a text field",
               when Area_Control   => "a text area",
               when Check_Control  => "a check box or radio button",
               when Select_Control => "a select",
               when Image_Control  => "an image",
               when Canvas_Control => "a canvas");
      begin
         if not Matches then
            raise Control_Error with
              "the element whose id is """ & Id & """ is <"
              & Tag_Name (Element)
              & (if Is_Input
                 then " type=""" & Input_Type (Doc, Node) & """"
                 else "")
              & ">, not " & Wanted;
         end if;
      end;
      return Node;
   end Lookup;
   ----------------
   -- New_Canvas --
   ----------------

   procedure New_Canvas (Item : in out Page; Node : Node_Id) is
      Width   : constant Natural :=
        Natural'Min
          (Attribute_Number (Item.Doc, Node, Width_Attribute, 300),
           Max_Canvas_Side);
      Height  : constant Natural :=
        Natural'Min
          (Attribute_Number (Item.Doc, Node, Height_Attribute, 150),
           Max_Canvas_Side);
      Picture : constant Raster_Access := new Raster (Width * Height);
   begin
      Picture.Width := Width;
      Picture.Height := Height;
      for P of Picture.Pixels loop
         P := White;
      end loop;
      Item.Rasters.Insert (Node, Picture);
   end New_Canvas;

   -------------
   -- Prepare --
   -------------

   procedure Prepare
     (Item     : in out Page;
      From, To : Node_Id;
      Source   : String;
      Base     : String)
   is
      Doc : Document renames Item.Doc;
   begin
      for Node in From .. To loop
         if Doc.Is_Element (Node) then
            declare
               Kind  : constant Element_Kind := Doc.Kind (Node);
               Index : constant Positive := Positive (Node);
            begin
               if Kind = Link_Element then
                  declare
                     Href : constant String :=
                       Doc.Attribute (Node, Href_Attribute);
                     Path : constant String := Join (Base, Href);
                     Sheet : Ada.Strings.Unbounded.Unbounded_String;
                  begin
                     begin
                        Sheet := Ada.Strings.Unbounded.To_Unbounded_String
                          (Read_File (Path));
                     exception
                        when Ada.IO_Exceptions.Name_Error
                           | Ada.IO_Exceptions.Use_Error
                           | Ada.IO_Exceptions.Device_Error =>
                           raise Load_Error with
                             Source & ":" & Image (Doc.Line (Node)) & ": "
                             & Path & " can't be opened";
                     end;

                     Item.Author.Append
                       (Rose.UI.Css_Parser.Parse_Stylesheet
                          (Ada.Strings.Unbounded.To_String (Sheet), Path,
                           Item.Warnings));
                  end;

               elsif Kind = Img_Element then
                  Load_Image
                    (Item, Node,
                     Join (Base, Doc.Attribute (Node, Src_Attribute)),
                     Source);

               elsif Kind = Canvas_Element then
                  New_Canvas (Item, Node);

               elsif Kind = Style_Element
                 and then Doc.First_Child (Node) /= No_Node
               then
                  declare
                     Content : constant Node_Id := Doc.First_Child (Node);
                  begin
                     Item.Author.Append
                       (Rose.UI.Css_Parser.Parse_Stylesheet
                          (Doc.Text (Content), Source, Item.Warnings,
                           First_Line => Doc.Line (Content)));
                  end;
               end if;

               if Doc.Has_Attribute (Node, Style_Attribute) then
                  Item.Inline.Replace_Element
                    (Index,
                     Rose.UI.Css_Parser.Parse_Declarations
                       (Doc.Attribute (Node, Style_Attribute), Source,
                        Doc.Line (Node), Item.Warnings));
               end if;

               declare
                  States : Rose.UI.Css.Pseudo_Class_Set := (others => False);
               begin
                  States (Rose.UI.Css.Disabled) :=
                    Kind in Button_Element | Input_Element
                      | Textarea_Element | Select_Element | Option_Element
                    and then Doc.Has_Attribute (Node, Disabled_Attribute);
                  States (Rose.UI.Css.Checked) :=
                    (Kind = Input_Element
                     and then Doc.Has_Attribute (Node, Checked_Attribute))
                    or else
                      (Kind = Option_Element
                       and then Doc.Has_Attribute (Node, Selected_Attribute));
                  Item.States.Replace_Element (Index, States);
               end;
            end;
         end if;
      end loop;
   end Prepare;
   ---------------
   -- Put_State --
   ---------------

   procedure Put_State
     (Item    : in out Page;
      Node    : Rose.UI.Documents.Node_Id;
      Which   : Rose.UI.Css.Pseudo_Class;
      On      : Boolean;
      Changed : in out Node_Vectors.Vector)
   is
      States : Rose.UI.Css.Pseudo_Class_Set :=
        Item.States (Positive (Node));
   begin
      if States (Which) /= On then
         States (Which) := On;
         Item.States.Replace_Element (Positive (Node), States);
         Restyle (Item, Node);
         Changed.Append (Node);
      end if;
   end Put_State;
   -----------
   -- Queue --
   -----------

   procedure Queue
     (Item  : in out Page;
      Node  : Rose.UI.Documents.Node_Id;
      Event : Rose.UI.Events.Event)
   is
   begin
      Item.Pending.Append ((Node, Event));
   end Queue;
   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return String is
      use Ada.Streams;
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      Result : Ada.Strings.Unbounded.Unbounded_String;
      Buffer : Stream_Element_Array (1 .. 4096);
      Last   : Stream_Element_Offset;
   begin
      Open (File, In_File, Path);
      loop
         Read (File, Buffer, Last);
         exit when Last < Buffer'First;
         for Element of Buffer (Buffer'First .. Last) loop
            Ada.Strings.Unbounded.Append
              (Result, Character'Val (Element));
         end loop;
      end loop;
      Close (File);
      return Ada.Strings.Unbounded.To_String (Result);
   exception
      when others =>
         if Is_Open (File) then
            Close (File);
         end if;
         raise;
   end Read_File;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
   is
   begin
      Item.Doc.Remove (Node);
      Forget_Removed (Item);
      Changed (Item, Node);
   end Remove;
   ------------------
   -- Remove_Class --
   ------------------

   procedure Remove_Class
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Name : String)
   is
      use Ada.Strings.Unbounded;
      Classes : constant String :=
        Item.Doc.Attribute (Node, Class_Attribute);
      Result  : Unbounded_String;
      First   : Positive := Classes'First;
   begin
      if not Item.Doc.Has_Class (Node, Name) then
         return;
      end if;

      while First <= Classes'Last loop
         if Classes (First) = ' ' or else Classes (First) < ' ' then
            First := First + 1;
         else
            declare
               Last : Positive := First;
            begin
               while Last < Classes'Last
                 and then Classes (Last + 1) > ' '
               loop
                  Last := Last + 1;
               end loop;

               if Classes (First .. Last) /= Name then
                  if Ada.Strings.Unbounded.Length (Result) > 0 then
                     Append (Result, ' ');
                  end if;
                  Append (Result, Classes (First .. Last));
               end if;
               First := Last + 1;
            end;
         end if;
      end loop;

      Item.Doc.Set_Attribute (Node, Class_Attribute, To_String (Result));
      Restyle (Item, Node);
      Changed (Item, Node);
   end Remove_Class;

   -------------
   -- Restyle --
   -------------

   procedure Restyle (Item : in out Page; Node : Node_Id) is
      Parent       : constant Node_Id := Item.Doc.Parent (Node);
      Parent_Style : constant Computed_Style :=
        (if Parent = No_Node then Initial
         else Item.Styles (Positive (Parent)));
      Child        : Node_Id := Item.Doc.First_Child (Node);
   begin
      if Item.Doc.Is_Element (Node) then
         Item.Styles.Replace_Element
           (Positive (Node),
            Rose.UI.Cascade.Compute
              (Item.Doc, Item.States, Item.Defaults, Item.Author,
               Item.Inline (Positive (Node)), Node, Parent_Style));
      else
         Item.Styles.Replace_Element (Positive (Node),
                                      Inherit (Parent_Style));
      end if;

      while Child /= No_Node loop
         Restyle (Item, Child);
         Child := Item.Doc.Next_Sibling (Child);
      end loop;
   end Restyle;

   ----------------
   -- Screen_Box --
   ----------------

   function Screen_Box
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Boxes.Rectangle
   is
   begin
      if not Item.Laid_Out then
         return Empty;
      end if;
      return Rose.UI.Layout.Screen_Box (Item.Doc, Item.Boxes, Node);
   end Screen_Box;

   ------------
   -- Scroll --
   ------------

   procedure Scroll
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      X, Y : Integer)
   is
   begin
      if not Item.Laid_Out or else not Item.Boxes (Positive (Node)).Clips
      then
         return;
      end if;

      declare
         Old_X : constant Natural := Item.Boxes (Positive (Node)).Scroll_X;
         Old_Y : constant Natural := Item.Boxes (Positive (Node)).Scroll_Y;
      begin
         Rose.UI.Layout.Scroll_To (Item.Boxes, Node, X, Y);
         if Item.Boxes (Positive (Node)).Scroll_X /= Old_X
           or else Item.Boxes (Positive (Node)).Scroll_Y /= Old_Y
         then
            Add_Damage (Item, Screen_Box (Item, Node));
         end if;
      end;
   end Scroll;

   ----------------
   -- Select_Box --
   ----------------

   function Select_Box
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Select_Box
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Select_Control));
   end Select_Box;
   -------------------
   -- Select_Option --
   -------------------

   procedure Select_Option
     (Item   : in out Page;
      Node   : Rose.UI.Documents.Node_Id;
      Option : Rose.UI.Documents.Node_Id)
   is
      Changed : Node_Vectors.Vector;
      Child   : Node_Id := Item.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Item.Doc.Is_Element (Child)
           and then Item.Doc.Kind (Child) = Option_Element
         then
            Put_State (Item, Child, Rose.UI.Css.Checked, Child = Option,
                       Changed);
         end if;
         Child := Item.Doc.Next_Sibling (Child);
      end loop;
      Changed_Nodes (Item, Changed);
   end Select_Option;
   ---------------------
   -- Selected_Option --
   ---------------------

   function Selected_Option
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Documents.Node_Id
   is
      Child : Node_Id := Item.Doc.First_Child (Node);
   begin
      while Child /= No_Node loop
         if Item.Doc.Is_Element (Child)
           and then Item.Doc.Kind (Child) = Option_Element
           and then Item.States (Positive (Child)) (Rose.UI.Css.Checked)
         then
            return Child;
         end if;
         Child := Item.Doc.Next_Sibling (Child);
      end loop;
      return No_Node;
   end Selected_Option;
   -----------------
   -- Set_Checked --
   -----------------

   procedure Set_Checked
     (Item    : in out Page;
      Node    : Rose.UI.Documents.Node_Id;
      Checked : Boolean)
   is
      Changed : Node_Vectors.Vector;
      Name    : constant String := Item.Doc.Attribute (Node, Name_Attribute);
   begin
      if Checked and then Input_Type (Item.Doc, Node) = "radio"
        and then Name /= ""
      then
         for Other in 1 .. Item.Doc.Last_Node loop
            if Other /= Node
              and then Item.Doc.Is_Element (Other)
              and then Item.Doc.Kind (Other) = Input_Element
              and then Input_Type (Item.Doc, Other) = "radio"
              and then Item.Doc.Attribute (Other, Name_Attribute) = Name
              and then Item.Doc.Is_In_Tree (Other)
            then
               Put_State (Item, Other, Rose.UI.Css.Checked, False, Changed);
            end if;
         end loop;
      end if;

      Put_State (Item, Node, Rose.UI.Css.Checked, Checked, Changed);
      Changed_Nodes (Item, Changed);
   end Set_Checked;
   -----------------
   -- Set_Content --
   -----------------

   procedure Set_Content
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String)
   is
      First : constant Node_Id := Item.Doc.First_Child (Node);
   begin
      if Is_Void (Item.Doc.Kind (Node))
        or else Item.Doc.Kind (Node) = Select_Element
      then
         raise Constraint_Error with
           Tag_Name (Item.Doc.Kind (Node)) & " has no text";
      end if;

      --  An element that holds just one text node keeps it, so that a
      --  text area that is typed in doesn't add a node for each key.

      if First /= No_Node and then not Item.Doc.Is_Element (First)
        and then Item.Doc.Next_Sibling (First) = No_Node
      then
         Item.Doc.Set_Text (First, Text);
      else
         Item.Doc.Remove_Children (Node);
         Forget_Removed (Item);
         if Text /= "" then
            Item.Doc.Append_Text (Node, Text, Item.Doc.Line (Node));
            Grow (Item);
         end if;
      end if;

      if Item.Focused = Node then
         Item.Caret := Text'Length;
      end if;

      Restyle (Item, Node);
      Changed (Item, Node);
   end Set_Content;
   ------------------
   -- Set_Disabled --
   ------------------

   procedure Set_Disabled
     (Item     : in out Page;
      Node     : Rose.UI.Documents.Node_Id;
      Disabled : Boolean)
   is
      Changed : Node_Vectors.Vector;
   begin
      if Disabled then
         Item.Doc.Set_Attribute (Node, Disabled_Attribute, "");
      else
         Item.Doc.Remove_Attribute (Node, Disabled_Attribute);
      end if;

      if Item.Doc.Kind (Node) in Button_Element | Input_Element
        | Textarea_Element | Select_Element | Option_Element
      then
         Put_State (Item, Node, Rose.UI.Css.Disabled, Disabled, Changed);
         Changed_Nodes (Item, Changed);
      end if;

      if Disabled and then Item.Focused /= No_Node
        and then Is_Within (Item.Doc, Item.Focused, Node)
      then
         Set_Focus (Item, No_Node);
      end if;
   end Set_Disabled;
   ---------------
   -- Set_Focus --
   ---------------

   procedure Set_Focus
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id)
   is
      Target  : constant Node_Id :=
        (if Takes_Focus (Item, Node) then Node else No_Node);
      Changed : Node_Vectors.Vector;
   begin
      if Target = Item.Focused then
         return;
      end if;

      if Item.Focused /= No_Node then
         Put_State (Item, Item.Focused, Rose.UI.Css.Focus, False, Changed);
      end if;

      Item.Focused := Target;
      Item.Caret := 0;

      if Target /= No_Node then
         if Item.Has_Keyboard then
            Put_State (Item, Target, Rose.UI.Css.Focus, True, Changed);
         end if;

         if Is_Text_Field (Item.Doc, Target) then
            Rose.Line_Editors.Lines.Set
              (Item.Field, Item.Value (Target), Natural'Last);
            Item.Caret := Rose.Line_Editors.Lines.Cursor (Item.Field);
         elsif Item.Doc.Kind (Target) = Textarea_Element then
            Item.Caret := Item.Element_Text (Target)'Length;
         end if;
      end if;

      Changed_Nodes (Item, Changed);
   end Set_Focus;
   ----------------
   -- Set_Hidden --
   ----------------

   procedure Set_Hidden
     (Item   : in out Page;
      Node   : Rose.UI.Documents.Node_Id;
      Hidden : Boolean)
   is
   begin
      if Hidden then
         Item.Doc.Set_Attribute (Node, Hidden_Attribute, "");
      else
         Item.Doc.Remove_Attribute (Node, Hidden_Attribute);
      end if;
      Restyle (Item, Node);
      Changed (Item, Node);

      if Hidden and then Item.Focused /= No_Node
        and then Is_Within (Item.Doc, Item.Focused, Node)
      then
         Set_Focus (Item, No_Node);
      end if;
   end Set_Hidden;
   --------------
   -- Set_Size --
   --------------

   procedure Set_Size
     (Item   : in out Page;
      Width  : Natural;
      Height : Natural)
   is
   begin
      Item.Width := Width;
      Item.Height := Height;
      Item.Laid_Out := True;
      Item.Damage.Clear;
      Changed (Item, No_Node);
   end Set_Size;

   ----------------
   -- Set_Source --
   ----------------

   procedure Set_Source
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Path : String)
   is
      Old : Raster_Access := null;
   begin
      if Item.Rasters.Contains (Node) then
         Old := Item.Rasters.Element (Node);
         Item.Rasters.Delete (Node);
      end if;

      begin
         Load_Image
           (Item, Node,
            Join (Ada.Strings.Unbounded.To_String (Item.Base), Path),
            Ada.Strings.Unbounded.To_String (Item.Source));
      exception
         when Load_Error =>
            if Old /= null then
               Item.Rasters.Insert (Node, Old);
            end if;
            raise;
      end;

      if Old /= null then
         Free (Old);
      end if;
      Item.Doc.Set_Attribute (Node, Src_Attribute, Path);
      Changed (Item, Node);
   end Set_Source;
   ---------------
   -- Set_State --
   ---------------

   procedure Set_State
     (Item  : in out Page;
      Node  : Rose.UI.Documents.Node_Id;
      Which : Rose.UI.Css.Pseudo_Class;
      On    : Boolean)
   is
      States : Rose.UI.Css.Pseudo_Class_Set :=
        Item.States (Positive (Node));
   begin
      if States (Which) /= On then
         States (Which) := On;
         Item.States.Replace_Element (Positive (Node), States);
         Restyle (Item, Node);
         Changed (Item, Node);
      end if;
   end Set_State;

   --------------
   -- Set_Text --
   --------------

   procedure Set_Text
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String)
   is
   begin
      Item.Doc.Set_Text (Node, Text);
      Changed (Item, Node);
   end Set_Text;

   ---------------
   -- Set_Value --
   ---------------

   procedure Set_Value
     (Item : in out Page;
      Node : Rose.UI.Documents.Node_Id;
      Text : String)
   is
   begin
      Item.Doc.Set_Attribute (Node, Value_Attribute, Text);
      if Item.Focused = Node then
         Rose.Line_Editors.Lines.Set (Item.Field, Text, Natural'Last);
         Item.Caret := Rose.Line_Editors.Lines.Cursor (Item.Field);
      end if;
      Changed (Item, Node);
   end Set_Value;
   -----------
   -- State --
   -----------

   function State
     (Item  : Page;
      Node  : Rose.UI.Documents.Node_Id;
      Which : Rose.UI.Css.Pseudo_Class)
      return Boolean
   is
   begin
      return Item.States (Positive (Node)) (Which);
   end State;

   -----------
   -- Style --
   -----------

   function Style
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Rose.UI.Styles.Computed_Style
   is
   begin
      return Item.Styles (Positive (Node));
   end Style;

   -----------------
   -- Take_Damage --
   -----------------

   procedure Take_Damage
     (Item   : in out Page;
      Damage : out Rose.UI.Boxes.Rectangle_List)
   is
   begin
      Damage := Item.Damage;
      Item.Damage.Clear;
   end Take_Damage;

   -----------------
   -- Takes_Focus --
   -----------------

   function Takes_Focus
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return Boolean
   is
   begin
      return Node /= No_Node
        and then Item.Doc.Is_In_Tree (Node)
        and then Item.Doc.Is_Element (Node)
        and then Item.Doc.Kind (Node) in Button_Element | Input_Element
                   | Textarea_Element | Select_Element | Canvas_Element
        and then not Item.States (Positive (Node)) (Rose.UI.Css.Disabled)
        and then (not Item.Laid_Out
                  or else (Integer (Node) <= Item.Boxes.Last_Index
                           and then Item.Boxes (Positive (Node)).Shown));
   end Takes_Focus;
   ---------------
   -- Text_Area --
   ---------------

   function Text_Area
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Text_Area
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Area_Control));
   end Text_Area;
   ----------------
   -- Text_Input --
   ----------------

   function Text_Input
     (Item : in out Page;
      Id   : String)
      return Rose.UI.Controls.Text_Input
   is
   begin
      return Rose.UI.Controls.Make
        (Item'Unchecked_Access, Lookup (Item, Id, Text_Control));
   end Text_Input;
   -----------
   -- Value --
   -----------

   function Value
     (Item : Page;
      Node : Rose.UI.Documents.Node_Id)
      return String
   is
   begin
      return Item.Doc.Attribute (Node, Value_Attribute);
   end Value;
   --------------
   -- Warnings --
   --------------

   function Warnings (Item : Page) return Warning_List is
   begin
      return Item.Warnings;
   end Warnings;

   -----------
   -- Width --
   -----------

   function Width (Item : Page) return Natural is
   begin
      return Item.Width;
   end Width;

end Rose.UI.Pages;
