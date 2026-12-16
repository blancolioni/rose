with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Rose.UI.Css_Parser;
with Rose.UI.Default_Stylesheet;
with Rose.UI.Html;

package body Rose.UI.Pages is

   use Rose.UI.Documents;
   use Rose.UI.Styles;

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
   end Add_Class;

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
      Count : Ada.Containers.Count_Type;
      Doc   : Document renames Item.Doc;
   begin
      Doc := Rose.UI.Html.Parse (Text, Source);
      Count := Ada.Containers.Count_Type (Doc.Last_Node);

      Item.Warnings.Clear;
      Item.Author.Clear;
      Item.Defaults := Rose.UI.Css_Parser.Parse_Stylesheet
        (Rose.UI.Default_Stylesheet.Text, Rose.UI.Default_Stylesheet.Source,
         Item.Warnings);
      Item.Inline := Inline_Vectors.To_Vector
        (Rose.UI.Css.Declaration_Vectors.Empty_Vector, Count);
      Item.States := Rose.UI.Cascade.State_Vectors.To_Vector
        ((others => False), Count);
      Item.Styles := Style_Vectors.To_Vector (Initial, Count);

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
   end Load_Document;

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
      end if;
   end Set_State;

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

   --------------
   -- Warnings --
   --------------

   function Warnings (Item : Page) return Warning_List is
   begin
      return Item.Warnings;
   end Warnings;

end Rose.UI.Pages;
