with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;

with Rose.Images.QOI;

with Rose.UI.Css_Parser;
with Rose.UI.Html;
with Rose.UI.Library;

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

   function Attribute_Number
     (Doc       : Document;
      Node      : Node_Id;
      Attribute : Attribute_Kind;
      Default   : Natural)
      return Natural;
   --  Node's attribute as a whole number, or Default if it hasn't it, or
   --  it isn't one.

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

   procedure Add_Damage (Item : in out Page; Area : Rectangle);
   --  Add Area, cut to the page, to its damage.

   procedure Changed (Item : in out Page; Node : Node_Id);
   --  Lay the page out again, if it has a size, after a change to Node
   --  and its descendants, or to the whole page if Node is No_Node, and
   --  damage what moved or changed.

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

   procedure Restyle (Item : in out Page; Node : Node_Id);
   --  Compute the style of Node and its descendants again.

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

   -------------
   -- Changed --
   -------------

   procedure Changed (Item : in out Page; Node : Node_Id) is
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

         if Node = No_Node then
            Add_Damage (Item, (0, 0, Item.Width, Item.Height));
            return;
         end if;

         for N in 1 .. Item.Boxes.Last_Index loop
            if N > Old.Last_Index
              or else Old (N) /= Item.Boxes (N)
              or else Is_Within (Item.Doc, Node_Id (N), Node)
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
   end Changed;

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

   ---------
   -- Doc --
   ---------

   function Doc (Item : aliased Page) return Document_Reference is
   begin
      return (Element => Item.Doc'Access);
   end Doc;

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

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Item : in out Page) is
   begin
      Clear_Rasters (Item);
   end Finalize;

   ------------
   -- Height --
   ------------

   function Height (Item : Page) return Natural is
   begin
      return Item.Height;
   end Height;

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

      for Node in 1 .. Doc.Last_Node loop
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
