with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with Ada.Strings.Unbounded;

with Rose.Drawing;
with Rose.Keys;
with Rose.UI;                    use Rose.UI;
with Rose.UI.Boxes;
with Rose.UI.Css;                use Rose.UI.Css;
with Rose.UI.Css_Parser;
with Rose.UI.Controls;
with Rose.UI.Documents;          use Rose.UI.Documents;
with Rose.UI.Events;
with Rose.UI.Html;
with Rose.UI.Library;
with Rose.UI.Pages;
with Rose.UI.Pages.Painting;
with Rose.UI.Styles;
with Rose.UI.Text;

with UI_Test_Handlers;

procedure Test_UI is

   --  The tests of Rose.UI's parsers (#1671), run on the host. Each check
   --  is reported, and the exit status is 1 if any failed.

   LF : constant Character := ASCII.LF;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   procedure Center
     (Item : Rose.UI.Pages.Page;
      Node : Node_Id;
      X, Y : out Integer);
   --  The middle of Node's box on the surface.

   procedure Click_On
     (Item : in out Rose.UI.Pages.Page;
      Node : Node_Id);
   --  Move the pointer to the middle of Node, and press and release the
   --  first button there.

   procedure Type_Text
     (Item : in out Rose.UI.Pages.Page;
      Text : String);
   --  Give the page a key for each character of Text.

   type Pixel_Buffer is array (Natural range <>) of Rose.Drawing.Pixel;

   function Count
     (Target : Rose.Drawing.Bitmap;
      Area   : Rose.UI.Boxes.Rectangle;
      Colour : Rose.Drawing.Pixel)
      return Natural;
   --  The pixels of Area in Target that are Colour.

   function At_Pixel_Of
     (Target : Rose.Drawing.Bitmap;
      X, Y   : Natural)
      return Rose.Drawing.Pixel
   is (Rose.Drawing.Get (Target, X, Y));

   function Contains (Text, Part : String) return Boolean
   is (Ada.Strings.Fixed.Index (Text, Part) > 0);

   function Shade (Item : Colour) return String
   is (Image (Value'(Colour_Value, Item)));
   --  A colour as CSS writes it.

   procedure Write_File (Path, Text : String);
   --  Make the file Path, holding Text.

   function Count_Of
     (Items : Declaration_List;
      Name  : Property)
      return Natural;
   --  The declarations of Name in Items.

   function Find
     (Items : Declaration_List;
      Name  : Property)
      return String;
   --  The image of the last value of Name in Items, or "none".

   function Has_Warning
     (Warnings : Warning_List;
      Part     : String)
      return Boolean;
   --  True if a warning's image contains Part.

   function Page (Content : String) return String
   is ("<!DOCTYPE html><html><head><title>t</title></head><body>"
       & Content & "</body></html>");
   --  A page whose body is Content, which starts on line 1.

   procedure Refused (Name, Text, Expected : String);
   --  Text must be refused, with a message that contains Expected.

   function Pieces
     (Item : Rose.UI.Pages.Page;
      Node : Node_Id)
      return String;
   --  The fragments of the text node Node, each as "X,Y WxH:text;".

   function Rect
     (Item : Rose.UI.Pages.Page;
      Id   : String)
      return String;
   --  The border box of the element Id, as "X,Y WxH".

   function Sheet
     (Text     : String;
      Warnings : in out Warning_List)
      return Stylesheet
   is (Rose.UI.Css_Parser.Parse_Stylesheet (Text, "sheet", Warnings));

   ------------
   -- Center --
   ------------

   procedure Center
     (Item : Rose.UI.Pages.Page;
      Node : Node_Id;
      X, Y : out Integer)
   is
      Area : constant Rose.UI.Boxes.Rectangle := Item.Screen_Box (Node);
   begin
      X := Area.X + Area.Width / 2;
      Y := Area.Y + Area.Height / 2;
   end Center;

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   --------------
   -- Click_On --
   --------------

   procedure Click_On
     (Item : in out Rose.UI.Pages.Page;
      Node : Node_Id)
   is
      X, Y : Integer;
   begin
      Center (Item, Node, X, Y);
      Item.Handle (Rose.UI.Events.Pointer (X, Y, 0));
      Item.Handle (Rose.UI.Events.Pointer (X, Y, 1));
      Item.Handle (Rose.UI.Events.Pointer (X, Y, 0));
   end Click_On;

   -----------
   -- Count --
   -----------

   function Count
     (Target : Rose.Drawing.Bitmap;
      Area   : Rose.UI.Boxes.Rectangle;
      Colour : Rose.Drawing.Pixel)
      return Natural
   is
      use type Rose.Drawing.Pixel;
      Result : Natural := 0;
   begin
      for Y in Area.Y .. Area.Y + Area.Height - 1 loop
         for X in Area.X .. Area.X + Area.Width - 1 loop
            if Rose.Drawing.Get (Target, X, Y) = Colour then
               Result := Result + 1;
            end if;
         end loop;
      end loop;
      return Result;
   end Count;

   --------------
   -- Count_Of --
   --------------

   function Count_Of
     (Items : Declaration_List;
      Name  : Property)
      return Natural
   is
      Result : Natural := 0;
   begin
      for Item of Items loop
         if Item.Name = Name then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Count_Of;

   ----------
   -- Find --
   ----------

   function Find
     (Items : Declaration_List;
      Name  : Property)
      return String
   is
   begin
      for Index in reverse 1 .. Items.Last_Index loop
         if Items (Index).Name = Name then
            return Image (Items (Index).Item);
         end if;
      end loop;
      return "none";
   end Find;

   -----------------
   -- Has_Warning --
   -----------------

   function Has_Warning
     (Warnings : Warning_List;
      Part     : String)
      return Boolean
   is
   begin
      for Item of Warnings loop
         if Contains (Image (Item), Part) then
            return True;
         end if;
      end loop;
      return False;
   end Has_Warning;

   ------------
   -- Pieces --
   ------------

   function Pieces
     (Item : Rose.UI.Pages.Page;
      Node : Node_Id)
      return String
   is
      Result : Ada.Strings.Unbounded.Unbounded_String;
   begin
      for F of Item.Box (Node).Fragments loop
         Ada.Strings.Unbounded.Append
           (Result,
            Rose.UI.Boxes.Image (Rose.UI.Boxes.Bounds (F)) & ":"
            & Ada.Strings.Unbounded.To_String (F.Text) & ";");
      end loop;
      return Ada.Strings.Unbounded.To_String (Result);
   end Pieces;

   ----------
   -- Rect --
   ----------

   function Rect
     (Item : Rose.UI.Pages.Page;
      Id   : String)
      return String
   is
   begin
      return Rose.UI.Boxes.Image
        (Item.Box (Item.Element_By_Id (Id)).Border_Box);
   end Rect;

   -------------
   -- Refused --
   -------------

   procedure Refused (Name, Text, Expected : String) is
   begin
      declare
         Doc : constant Document := Rose.UI.Html.Parse (Text, "test");
      begin
         Check (Name & " (refused; read"
                & Node_Id'Image (Doc.Last_Node) & " nodes)", False);
      end;
   exception
      when E : Load_Error =>
         declare
            Message : constant String := Ada.Exceptions.Exception_Message (E);
         begin
            Check (Name, Contains (Message, Expected));
            if not Contains (Message, Expected) then
               Ada.Text_IO.Put_Line ("      message: " & Message);
               Ada.Text_IO.Put_Line ("      expected: " & Expected);
            end if;
         end;
   end Refused;

   ---------------
   -- Type_Text --
   ---------------

   procedure Type_Text
     (Item : in out Rose.UI.Pages.Page;
      Text : String)
   is
   begin
      for Ch of Text loop
         Item.Handle
           (Rose.UI.Events.Key (Rose.Keys.Key_Code (Character'Pos (Ch))));
      end loop;
   end Type_Text;

   ----------------
   -- Write_File --
   ----------------

   procedure Write_File (Path, Text : String) is
      File : Ada.Text_IO.File_Type;
   begin
      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Path);
      Ada.Text_IO.Put (File, Text);
      Ada.Text_IO.Close (File);
   end Write_File;

begin

   --  Rose.UI's files are in the source tree's share directory, as
   --  ADR 0062, section 5, lets a host program say.

   Rose.UI.Library.Set_Directory ("../share");

   --  UTF-8

   Check ("encode one byte", Rose.UI.Text.Encode (65) = "A");
   Check ("encode two bytes",
          Rose.UI.Text.Encode (16#E9#) =
            Character'Val (16#C3#) & Character'Val (16#A9#));
   Check ("encode four bytes",
          Rose.UI.Text.Encode (16#1F339#) =
            Character'Val (16#F0#) & Character'Val (16#9F#)
          & Character'Val (16#8C#) & Character'Val (16#B9#));
   Check ("well-formed UTF-8",
          Rose.UI.Text.First_Invalid
            ("caf" & Character'Val (16#C3#) & Character'Val (16#A9#)) = 0);
   Check ("a stray continuation byte",
          Rose.UI.Text.First_Invalid ("ab" & Character'Val (16#A9#)) = 3);
   Check ("an overlong form",
          Rose.UI.Text.First_Invalid
            (Character'Val (16#C0#) & Character'Val (16#80#)) = 1);
   Check ("a surrogate",
          Rose.UI.Text.First_Invalid
            (Character'Val (16#ED#) & Character'Val (16#A0#)
             & Character'Val (16#80#)) = 1);
   Check ("a character cut short",
          Rose.UI.Text.First_Invalid ("x" & Character'Val (16#E2#)) = 2);

   --  A whole page

   declare
      Text : constant String :=
        "<!DOCTYPE html>" & LF
        & "<!-- a comment -->" & LF
        & "<html lang=""en"">" & LF
        & "<head>" & LF
        & "  <meta charset=""UTF-8"">" & LF
        & "  <title>Notes &amp; things</title>" & LF
        & "  <link rel=""stylesheet"" href=""notes.css"">" & LF
        & "  <style>p > b { color: red } /* &amp; */</style>" & LF
        & "</head>" & LF
        & "<BODY class=""main dark"">" & LF
        & "  <h1 id=""heading"">Caf&#233; &lt;Rose&gt; AT&T</h1>" & LF
        & "  <label for=""title"">Title</label>" & LF
        & "  <input id=""title"" type=""TEXT"" placeholder=""&quot;x&quot;"""
        & " maxlength=""40"">" & LF
        & "  <input type=checkbox checked id=""done"">" & LF
        & "  <select id=""list"" size=""4"">" & LF
        & "    <option value=""a"" selected>A</option>" & LF
        & "    <option value='b'>B&nbsp;b</option>" & LF
        & "  </select>" & LF
        & "  <textarea id=""body"">" & LF
        & "line one" & LF
        & "</textarea>" & LF
        & "  <p>one<br>two<br/>three</p>" & LF
        & "  <button data-action=""save"" disabled>Save</button>" & LF
        & "  <progress value=""0.5"" max=""1""></progress>" & LF
        & "  <canvas id=""board"" width=""64"" height=""32""></canvas>" & LF
        & "  <img src=""rose.qoi"" alt=""a rose"">" & LF
        & "</BODY>" & LF
        & "</html>" & LF;
   begin
      Refused ("unquoted attribute values are refused",
               Text, "the value of type needs quotes");
   end;

   declare
      Text : constant String :=
        "<!DOCTYPE html>" & LF
        & "<!-- a comment -->" & LF
        & "<html lang=""en"">" & LF
        & "<head>" & LF
        & "  <meta charset=""UTF-8"">" & LF
        & "  <title>Notes &amp; things</title>" & LF
        & "  <link rel=""stylesheet"" href=""notes.css"">" & LF
        & "  <style>p > b { color: red } /* &amp; */</style>" & LF
        & "</head>" & LF
        & "<BODY class=""main dark"">" & LF
        & "  <h1 id=""heading"">Caf&#233; &lt;Rose&gt; AT&T</h1>" & LF
        & "  <label for=""title"">Title</label>" & LF
        & "  <input id=""title"" type=""TEXT"" placeholder=""&quot;x&quot;"""
        & " maxlength=""40"">" & LF
        & "  <input type=""checkbox"" checked id=""done"">" & LF
        & "  <select id=""list"" size=""4"">" & LF
        & "    <option value=""a"" selected>A</option>" & LF
        & "    <option value='b'>B&nbsp;b</option>" & LF
        & "  </select>" & LF
        & "  <textarea id=""body"">" & LF
        & "line one" & LF
        & "</textarea>" & LF
        & "  <p>one<br>two<br/>three</p>" & LF
        & "  <button data-action=""save"" disabled>Save</button>" & LF
        & "  <progress value=""0.5"" max=""1""></progress>" & LF
        & "  <canvas id=""board"" width=""64"" height=""32""></canvas>" & LF
        & "  <img src=""rose.qoi"" alt=""a rose"">" & LF
        & "</BODY>" & LF
        & "</html>" & LF;
      Doc   : constant Document := Rose.UI.Html.Parse (Text, "page");
      Root  : constant Node_Id := Doc.Root;
      Head  : constant Node_Id := Doc.Child_Element (Root, Head_Element);
      Bod   : constant Node_Id := Doc.Child_Element (Root, Body_Element);
      Title : constant Node_Id := Doc.Child_Element (Head, Title_Element);
      Style : constant Node_Id := Doc.Child_Element (Head, Style_Element);
      H1    : constant Node_Id := Doc.Element_By_Id ("heading");
      Input : constant Node_Id := Doc.Element_By_Id ("title");
      Box   : constant Node_Id := Doc.Element_By_Id ("done");
      List  : constant Node_Id := Doc.Element_By_Id ("list");
      Area  : constant Node_Id := Doc.Element_By_Id ("body");
   begin
      Check ("the root is <html>",
             Root /= No_Node and then Doc.Kind (Root) = Html_Element
             and then Doc.Attribute (Root, Lang_Attribute) = "en");
      Check ("<html> holds <head> then <body>",
             Doc.First_Child (Root) = Head
             and then Doc.Next_Sibling (Head) = Bod
             and then Doc.Next_Sibling (Bod) = No_Node);
      Check ("<head> holds four elements and no text",
             Doc.Is_Element (Doc.First_Child (Head))
             and then Doc.Kind (Doc.First_Child (Head)) = Meta_Element
             and then Doc.Kind (Doc.Last_Child (Head)) = Style_Element);
      Check ("the title's entities are replaced",
             Doc.Text (Doc.First_Child (Title)) = "Notes & things");
      Check ("a style's text is raw",
             Doc.Text (Doc.First_Child (Style)) =
               "p > b { color: red } /* &amp; */");
      Check ("the link's attributes",
             Doc.Attribute (Doc.Child_Element (Head, Link_Element),
                            Href_Attribute) = "notes.css");
      Check ("upper-case names are read",
             Doc.Kind (Bod) = Body_Element
             and then Doc.Has_Class (Bod, "main")
             and then Doc.Has_Class (Bod, "dark")
             and then not Doc.Has_Class (Bod, "mai")
             and then not Doc.Has_Class (Bod, "Main"));
      Check ("white space in <body> is kept",
             not Doc.Is_Element (Doc.First_Child (Bod)));
      Check ("entities in text",
             Doc.Text (Doc.First_Child (H1)) =
               "Caf" & Character'Val (16#C3#) & Character'Val (16#A9#)
             & " <Rose> AT&T");
      Check ("entities in an attribute",
             Doc.Attribute (Input, Placeholder_Attribute) = """x""");
      Check ("an input's type is in lower case",
             Doc.Attribute (Input, Type_Attribute) = "text"
             and then Doc.Attribute (Input, Maxlength_Attribute) = "40");
      Check ("a boolean attribute without a value",
             Doc.Has_Attribute (Box, Checked_Attribute)
             and then Doc.Attribute (Box, Checked_Attribute) = ""
             and then not Doc.Has_Attribute (Input, Checked_Attribute));
      Check ("a <select> holds only its options",
             Doc.Kind (Doc.First_Child (List)) = Option_Element
             and then Doc.Kind (Doc.Last_Child (List)) = Option_Element
             and then Doc.Next_Sibling (Doc.First_Child (List)) =
               Doc.Last_Child (List));
      Check ("single quotes and &nbsp;",
             Doc.Attribute (Doc.Last_Child (List), Value_Attribute) = "b"
             and then Doc.Text (Doc.First_Child (Doc.Last_Child (List))) =
               "B" & Character'Val (16#C2#) & Character'Val (16#A0#)
             & "b");
      Check ("a textarea's first newline is dropped",
             Doc.Text (Doc.First_Child (Area)) = "line one" & LF);
      Check ("lines are counted",
             Doc.Line (Root) = 3 and then Doc.Line (H1) = 11
             and then Doc.Line (Area) = 19
             and then Doc.Line (Doc.Element_By_Id ("board")) = 25);
      Check ("void elements have no content",
             Doc.First_Child (Input) = No_Node);
      declare
         P : constant Node_Id := Doc.Next_Sibling (Doc.Next_Sibling (Area));
      begin
         Check ("<br> and <br/> in a paragraph",
                Doc.Kind (P) = P_Element
                and then Doc.Kind (Doc.Next_Sibling (Doc.First_Child (P)))
                  = Br_Element);
      end;
      Check ("an unknown id", Doc.Element_By_Id ("nothing") = No_Node);
   end;

   declare
      Doc : constant Document :=
        Rose.UI.Html.Parse ("<html><body></body></html>", "bare");
   begin
      Check ("a page without <head> or a doctype",
             Doc.Child_Element (Doc.Root, Head_Element) = No_Node
             and then Doc.Child_Element (Doc.Root, Body_Element)
               /= No_Node);
   end;

   --  What is refused

   Refused ("an unknown element", Page ("<table></table>"),
            "test:1: unknown element <table>");
   Refused ("an unknown attribute", Page ("<div foo=""1""></div>"),
            "unknown attribute foo");
   Refused ("an attribute on the wrong element",
            Page ("<div href=""x""></div>"), "<div> has no href");
   Refused ("onclick", Page ("<button onclick=""go()"">x</button>"),
            "data-action");
   Refused ("an unquoted value", Page ("<div id=x></div>"),
            "needs quotes");
   Refused ("an attribute twice", Page ("<div id=""a"" id=""b""></div>"),
            "has id twice");
   Refused ("attributes run together",
            Page ("<div id=""a""class=""b""></div>"),
            "separated by spaces");
   Refused ("an element never closed",
            "<html><body>" & LF & "<div>" & LF & "</body></html>",
            "test:3: <div> on line 2 isn't closed before </body>");
   Refused ("an element still open at the end",
            "<html><body><div>", "<div> is never closed");
   Refused ("an end tag that closes nothing",
            Page ("</div>"), "</div> closes nothing");
   Refused ("an end tag for a void element", Page ("<br></br>"),
            "<br> has no end tag");
   Refused ("<div/>", Page ("<div/>"), "only void elements");
   Refused ("an id twice",
            Page ("<p id=""a"">x</p>" & LF & "<p id=""a"">y</p>"),
            "test:2: id=""a"" is already on line 1");
   Refused ("an id with a space", Page ("<p id=""a b"">x</p>"),
            "has a space");
   Refused ("an unknown entity", Page ("&copy;"), "&copy; isn't an entity");
   Refused ("an entity without its ;", Page ("&amp it"), "needs its ;");
   Refused ("a numeric entity for NUL", Page ("&#0;"), "no character");
   Refused ("a numeric entity past Unicode", Page ("&#x110000;"),
            "no character");
   Refused ("a bare <", Page ("a < b"), "starts no tag");
   Refused ("a page that isn't UTF-8",
            "<html><body>" & LF & "caf" & Character'Val (16#E9#)
            & "</body></html>",
            "test:2: the page isn't UTF-8");
   Refused ("a <div> in a <p>", Page ("<p><div></div></p>"),
            "<div> can't be inside <p>");
   Refused ("an <option> outside a <select>", Page ("<option>x</option>"),
            "<option> belongs in a <select>");
   Refused ("text in a <select>",
            Page ("<select>x<option>y</option></select>"),
            "text in a <select>");
   Refused ("an element in an <option>",
            Page ("<select><option><b>x</b></option></select>"),
            "an <option> holds only text");
   Refused ("a <button> in a <button>",
            Page ("<button><button>x</button></button>"),
            "<button> can't be inside a <button>");
   Refused ("a <label> in a <label>",
            Page ("<label><label>x</label></label>"),
            "<label> can't be inside a <label>");
   Refused ("a <link> in <body>",
            Page ("<link rel=""stylesheet"" href=""a.css"">"),
            "<link> belongs in <head>");
   Refused ("a <link> that isn't a stylesheet",
            "<html><head><link rel=""icon"" href=""a.png""></head>"
            & "<body></body></html>",
            "rel=""stylesheet""");
   Refused ("a <link> without href",
            "<html><head><link rel=""stylesheet""></head>"
            & "<body></body></html>",
            "<link> needs href");
   Refused ("a <meta> that isn't UTF-8",
            "<html><head><meta charset=""latin1""></head>"
            & "<body></body></html>",
            "a page is UTF-8");
   Refused ("two titles",
            "<html><head><title>a</title><title>b</title></head>"
            & "<body></body></html>",
            "a page has one <title>");
   Refused ("<head> after <body>",
            "<html><body></body><head></head></html>",
            "<head> comes first");
   Refused ("two bodies",
            "<html><body></body><body></body></html>",
            "a page has one <body>");
   Refused ("a <body> in a <div>", Page ("<div><body></body></div>"),
            "<body> belongs in <html>");
   Refused ("text in <html>", "<html>x<body></body></html>",
            "text in <html>");
   Refused ("text outside <html>", "<html><body></body></html>x",
            "text outside <html>");
   Refused ("no <body>", "<html><head></head></html>",
            "<html> has no <body>");
   Refused ("no <html>", "<!DOCTYPE html>", "has an <html>");
   Refused ("a doctype that isn't HTML", "<!DOCTYPE xml>",
            "<!DOCTYPE html>");
   Refused ("an input type outside the subset",
            Page ("<input type=""range"">"), "text, password, checkbox");
   Refused ("a radio button without a name",
            Page ("<input type=""radio"">"), "<input> needs name");
   Refused ("a checked text field", Page ("<input checked>"),
            "only a checkbox or a radio button can be checked");
   Refused ("a checkbox with a placeholder",
            Page ("<input type=""checkbox"" placeholder=""x"">"),
            "no placeholder");
   Refused ("a maxlength that isn't a number",
            Page ("<input maxlength=""ten"">"), "isn't a whole number");
   Refused ("a select of no rows",
            Page ("<select size=""0""><option>x</option></select>"),
            "at least one row");
   Refused ("a progress bar with a max of 0",
            Page ("<progress max=""0.0""></progress>"), "more than 0");
   Refused ("an <img> without src", Page ("<img alt=""x"">"),
            "<img> needs src");
   Refused ("a boolean attribute with a value",
            Page ("<button disabled=""no"">x</button>"),
            "is there or not");
   Refused ("a label for nothing",
            Page ("<label for=""none"">x</label>"),
            "names no element");
   Refused ("a label for a <div>",
            Page ("<label for=""d"">x</label><div id=""d""></div>"),
            "isn't a control");
   Refused ("a comment that never ends", Page ("<!-- x"),
            "a comment never ends");
   Refused ("<! that isn't a comment", Page ("<!x>"),
            "starts no comment");
   Refused ("a raw text element never closed",
            "<html><head><style>p {}", "<style> is never closed");
   Refused ("an empty data-action",
            Page ("<button data-action="""">x</button>"),
            "data-action is empty");

   declare
      Doc : constant Document :=
        Rose.UI.Html.Parse
          (Page ("<label for=""a"">A</label><input id=""a"">"), "ok");
   begin
      Check ("a label for a control",
             Doc.Element_By_Id ("a") /= No_Node);
   end;

   --  Selectors

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Sheet ("#a .b:hover button { color: red }" & LF
               & "* { color: blue }" & LF
               & "nav > button.primary.big:focus:disabled { color: lime }"
               & LF
               & "h1, h2,h3 { margin: 0 }",
               Warnings);
   begin
      Check ("four selectors read, no warnings",
             Natural (Rules.Length) = 6 and then Warnings.Is_Empty);
      Check ("specificity of an id, a class and a pseudo-class, and an "
             & "element",
             Rules (1).Weight = (1, 2, 1));
      Check ("specificity of *", Rules (2).Weight = (0, 0, 0));
      Check ("specificity of a compound",
             Rules (3).Weight = (0, 4, 2));
      Check ("a selector's image",
             Image (Rules (3).Match) =
               "nav > button.primary.big:focus:disabled"
             and then Image (Rules (1).Match) = "#a .b:hover button"
             and then Image (Rules (2).Match) = "*");
      Check ("a child combinator",
             Rules (3).Match (2).Relation = Child
             and then Rules (1).Match (2).Relation = Descendant);
      Check ("a list of selectors shares its declarations",
             Image (Rules (4).Match) = "h1"
             and then Image (Rules (6).Match) = "h3"
             and then Count_Of (Rules (5).Declarations, Margin_Left) = 1);
      Check ("rules keep their lines",
             Rules (1).Line = 1 and then Rules (4).Line = 4);
      Check ("specificities compare",
             Rules (2).Weight < Rules (3).Weight
             and then Rules (3).Weight < Rules (1).Weight
             and then not (Rules (1).Weight < Rules (1).Weight));
   end;

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Sheet ("a:hover { color: red }" & LF
               & "ul > li { color: red }" & LF
               & "p::before { color: red }" & LF
               & "input[type] { color: red }" & LF
               & "p + p { color: red }" & LF
               & "p:first-child { color: red }" & LF
               & "p, table { color: red }" & LF
               & "p { color: red }" & LF,
               Warnings);
   begin
      Check ("rules outside the subset are dropped",
             Natural (Rules.Length) = 1
             and then Image (Rules (1).Match) = "p");
      Check ("an unknown element",
             Has_Warning (Warnings, "sheet:1: a:hover: <a> isn't an "
                          & "element"));
      Check ("an element outside the subset",
             Has_Warning (Warnings, "sheet:2: ul > li: <ul>"));
      Check ("a pseudo-element",
             Has_Warning (Warnings, "sheet:3: p::before: pseudo-elements"));
      Check ("an attribute selector",
             Has_Warning (Warnings, "sheet:4: input[type]: attribute"));
      Check ("a + combinator",
             Has_Warning (Warnings, "sheet:5: p + p: the + combinator"));
      Check ("an unknown pseudo-class",
             Has_Warning (Warnings, "sheet:6: p:first-child: "
                          & ":first-child isn't a pseudo-class"));
      Check ("a list with one bad selector is dropped",
             Has_Warning (Warnings, "sheet:7: p, table: <table>"));
   end;

   --  Declarations

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Sheet ("div {" & LF
               & "  margin: 1px 2px 3px 4px;" & LF
               & "  padding: 5px 10%;" & LF
               & "  border: 1px solid red;" & LF
               & "  border-top: 2px;" & LF
               & "  border-color: #abc #A0B0C0 rgb(1, 2, 3) rgb(4 5 6);"
               & LF
               & "  gap: 4px 8px;" & LF
               & "  WIDTH: 50%;" & LF
               & "  max-height: none;" & LF
               & "  min-width: 0;" & LF
               & "  display: flex;" & LF
               & "  justify-content: space-between;" & LF
               & "  flex-grow: 1.5;" & LF
               & "  flex-basis: auto;" & LF
               & "  color: transparent;" & LF
               & "  background-color: Navy;" & LF
               & "  cursor: text;" & LF
               & "  font-family: monospace;" & LF
               & "  font-size: 16px;" & LF
               & "  margin-left: -4px;" & LF
               & "  margin-right: auto" & LF
               & "}",
               Warnings);
      D : constant Declaration_List := Rules (1).Declarations;
   begin
      Check ("no warnings for declarations in the subset",
             Warnings.Is_Empty);
      Check ("margin with four values",
             Find (D, Margin_Top) = "1px" and then Find (D, Margin_Bottom)
               = "3px");
      Check ("padding with two values",
             Find (D, Padding_Top) = "5px"
             and then Find (D, Padding_Right) = "10%"
             and then Find (D, Padding_Bottom) = "5px"
             and then Find (D, Padding_Left) = "10%");
      Check ("border sets every side",
             Count_Of (D, Border_Left_Width) = 1
             and then Find (D, Border_Left_Style) = "solid");
      Check ("border-top leaves out style and colour",
             Find (D, Border_Top_Width) = "2px"
             and then Find (D, Border_Top_Style) = "none"
             and then Count_Of (D, Border_Top_Color) = 3);
      Check ("colours",
             Find (D, Border_Top_Color) = "#aabbcc"
             and then Find (D, Border_Right_Color) = "#a0b0c0"
             and then Find (D, Border_Bottom_Color) = "#010203"
             and then Find (D, Border_Left_Color) = "#040506");
      Check ("gap with two values",
             Find (D, Row_Gap) = "4px" and then Find (D, Column_Gap)
               = "8px");
      Check ("names in any case",
             Find (D, Width) = "50%"
             and then Find (D, Background_Color) = "#000080");
      Check ("keywords",
             Find (D, Max_Height) = "none"
             and then Find (D, Display) = "flex"
             and then Find (D, Justify_Content) = "space-between"
             and then Find (D, Flex_Basis) = "auto"
             and then Find (D, Cursor) = "text"
             and then Find (D, Margin_Right) = "auto");
      Check ("numbers and lengths",
             Find (D, Min_Width) = "0px"
             and then Find (D, Flex_Grow) = "1.5"
             and then Find (D, Margin_Left) = "-4px");
      Check ("transparent", Find (D, Color) = "transparent");
      Check ("the one font", Find (D, Font_Size) = "16px"
             and then Find (D, Font_Family) = "monospace");
      Check ("declarations keep their lines",
             D (1).Line = 2 and then D (D.Last_Index).Line = 21);
   end;

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Sheet ("p {" & LF
               & "  float: left;" & LF
               & "  color: red !important;" & LF
               & "  display: inline;" & LF
               & "  padding: -1px;" & LF
               & "  font-size: 14px;" & LF
               & "  font-family: serif;" & LF
               & "  color: #ab;" & LF
               & "  color: rgb(300, 0, 0);" & LF
               & "  --main: red;" & LF
               & "  width;" & LF
               & "  flex-grow: -1;" & LF
               & "  width: 3em;" & LF
               & "  margin: 1px 2px 3px 4px 5px;" & LF
               & "  border: 1px 2px;" & LF
               & "  gap: 1px 2px 3px;" & LF
               & "  height:;" & LF
               & "  color: blue" & LF
               & "}" & LF
               & "}" & LF
               & "@media screen { p { color: red } }" & LF
               & "/* a comment" & LF
               & "over lines */ h1 { color: lime }" & LF
               & "h2 { color: navy",
               Warnings);
      D : constant Declaration_List := Rules (1).Declarations;
   begin
      Check ("only what is in the subset is kept",
             Natural (D.Length) = 1 and then Find (D, Color) = "#0000ff");
      Check ("an unknown property",
             Has_Warning (Warnings, "sheet:2: float isn't a property"));
      Check ("!important",
             Has_Warning (Warnings, "sheet:3: color: !important"));
      Check ("a keyword outside the subset",
             Has_Warning (Warnings, "sheet:4: display: inline isn't a "
                          & "value"));
      Check ("a negative padding",
             Has_Warning (Warnings, "sheet:5: padding: -1px"));
      Check ("a font size",
             Has_Warning (Warnings, "sheet:6: font-size: only 16px"));
      Check ("a font family",
             Has_Warning (Warnings, "sheet:7: font-family: only "
                          & "monospace"));
      Check ("a short hex colour",
             Has_Warning (Warnings, "sheet:8: color: #ab"));
      Check ("an rgb channel too large",
             Has_Warning (Warnings, "sheet:9: color: rgb(300, 0, 0)"));
      Check ("a custom property",
             Has_Warning (Warnings, "sheet:10: --main: custom"));
      Check ("a declaration with no colon",
             Has_Warning (Warnings, "sheet:11: ""width"" is no "
                          & "declaration"));
      Check ("a negative flex-grow",
             Has_Warning (Warnings, "sheet:12: flex-grow: -1"));
      Check ("a unit outside the subset",
             Has_Warning (Warnings, "sheet:13: width: 3em"));
      Check ("five values for margin",
             Has_Warning (Warnings, "sheet:14: margin:"));
      Check ("two widths for a border",
             Has_Warning (Warnings, "sheet:15: border: 1px 2px"));
      Check ("three values for gap",
             Has_Warning (Warnings, "sheet:16: gap:"));
      Check ("an empty value",
             Has_Warning (Warnings, "sheet:17: height has no value"));
      Check ("a } that closes nothing",
             Has_Warning (Warnings, "sheet:20: a } closes nothing"));
      Check ("an at-rule is skipped, block and all",
             Has_Warning (Warnings, "sheet:21: @media rules aren't")
             and then Natural (Rules.Length) = 3);
      Check ("a comment over lines keeps the lines",
             Rules (2).Line = 23
             and then Image (Rules (2).Match) = "h1");
      Check ("a rule never closed is read, with a warning",
             Has_Warning (Warnings, "sheet:24: the rule is never closed")
             and then Find (Rules (3).Declarations, Color) = "#000080");
   end;

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Rose.UI.Css_Parser.Parse_Stylesheet
          ("p { color: red }" & LF & "/* never ends", "page", Warnings,
           First_Line => 10);
   begin
      Check ("a stylesheet that starts on a later line",
             Rules (1).Line = 10
             and then Has_Warning (Warnings, "page:11: a comment never "
                                   & "ends"));
   end;

   declare
      Warnings : Warning_List;
      Rules    : constant Stylesheet :=
        Sheet ("p { content: ""a;b}""; color: red }", Warnings);
   begin
      Check ("quotes keep ; and } in a value",
             Natural (Rules.Length) = 1
             and then Find (Rules (1).Declarations, Color) = "#ff0000"
             and then Has_Warning (Warnings, "content isn't a property"));
   end;

   declare
      Warnings : Warning_List;
      D        : constant Declaration_List :=
        Rose.UI.Css_Parser.Parse_Declarations
          ("color: red; margin: 4px; float: left", "page", 7, Warnings);
   begin
      Check ("a style attribute's declarations",
             Natural (D.Length) = 5
             and then Find (D, Margin_Left) = "4px"
             and then D (1).Line = 7);
      Check ("a style attribute's warnings have its line",
             Has_Warning (Warnings, "page:7: float isn't a property"));
   end;

   --  The cascade (#1672)

   declare
      Text : constant String :=
        "<html><head><style>" & LF
        & "p { color: red }" & LF
        & "#x { color: blue }" & LF
        & ".c { color: lime }" & LF
        & "p.c { color: green }" & LF
        & "b { font-weight: normal }" & LF
        & "span { color: yellow }" & LF
        & "span { color: aqua }" & LF
        & "div > span.k { color: navy }" & LF
        & "div span.d { color: teal }" & LF
        & "button:hover { color: red }" & LF
        & "button:hover span { color: blue }" & LF
        & "input:checked { background-color: red }" & LF
        & ".on { padding: 1.5px }" & LF
        & "#bd { border: 1px solid; color: maroon }" & LF
        & "#h { display: flex }" & LF
        & "p.w { width: 50%; margin: auto; float: left }" & LF
        & "</style></head>" & LF
        & "<body style=""color: purple"">" & LF
        & "<p id=""x"" class=""c"">one <b>two</b></p>" & LF
        & "<span id=""s"">three</span>" & LF
        & "<div><span id=""k1"" class=""k"">four</span>"
        & "<p><span id=""k2"" class=""k d"">five</span></p></div>" & LF
        & "<button id=""go"">go <span id=""now"">now</span></button>" & LF
        & "<input type=""checkbox"" checked id=""box"">"
        & "<input type=""checkbox"" id=""box2"" disabled>" & LF
        & "<div id=""hid"" hidden></div><div id=""h"" hidden></div>" & LF
        & "<div id=""bd"">x</div>" & LF
        & "<p id=""w"" class=""w"" style=""color: olive; cursor: pointer"">"
        & "six</p>" & LF
        & "<textarea id=""ta""></textarea>" & LF
        & "</body></html>" & LF;
      Page : Rose.UI.Pages.Page;

      function Id (Name : String) return Node_Id
      is (Page.Element_By_Id (Name));

      function Colour_Of (Name : String) return String
      is (Shade (Page.Style (Id (Name)).Color));

   begin
      Page.Load_String (Text, "page");

      Check ("an id beats classes and elements",
             Colour_Of ("x") = "#0000ff");
      Check ("the page beats the default stylesheet",
             Page.Style (Page.Doc.First_Child (Id ("x"))).Color
               = Page.Style (Id ("x")).Color
             and then Page.Style
               (Page.Doc.Next_Sibling (Page.Doc.First_Child (Id ("x"))))
               .Font_Weight = Normal);
      Check ("a text node inherits its element's style",
             Shade (Page.Style (Page.Doc.First_Child (Id ("x"))).Color)
               = "#0000ff"
             and then Page.Style (Page.Doc.First_Child (Id ("x")))
               .Background_Color = Transparent);
      Check ("a style attribute beats every rule",
             Shade (Page.Style (Page.Doc.Child_Element
                    (Page.Doc.Root, Body_Element)).Color) = "#800080"
             and then Colour_Of ("w") = "#808000");
      Check ("of the same specificity, the later rule",
             Colour_Of ("s") = "#00ffff");
      Check ("a child combinator",
             Colour_Of ("k1") = "#000080");
      Check ("a descendant combinator",
             Colour_Of ("k2") = "#008080");
      Check ("color is inherited",
             Colour_Of ("go") = "#800080"
             and then Colour_Of ("now") = "#00ffff");

      Page.Set_State (Id ("go"), Hover, True);
      Check (":hover restyles the element and its descendants",
             Page.State (Id ("go"), Hover)
             and then Colour_Of ("go") = "#ff0000"
             and then Colour_Of ("now") = "#0000ff");
      Page.Set_State (Id ("go"), Hover, False);
      Check ("and back",
             Colour_Of ("go") = "#800080"
             and then Colour_Of ("now") = "#00ffff");

      Check (":checked from the checked attribute",
             Page.State (Id ("box"), Checked)
             and then Shade (Page.Style (Id ("box")).Background_Color)
               = "#ff0000"
             and then not Page.State (Id ("box2"), Checked)
             and then Shade (Page.Style (Id ("box2")).Background_Color)
               = "#ffffff");
      Check (":disabled from the disabled attribute",
             Page.State (Id ("box2"), Disabled)
             and then Colour_Of ("box2") = "#808080"
             and then not Page.State (Id ("box"), Disabled));

      Check ("hidden is display: none",
             Page.Style (Id ("hid")).Display = None);
      Check ("which the page can override",
             Page.Style (Id ("h")).Display = Flex);
      Check ("<head> isn't shown",
             Page.Style (Page.Doc.Child_Element
               (Page.Doc.Root, Head_Element)).Display = None);

      declare
         Box : constant Rose.UI.Styles.Computed_Style :=
           Page.Style (Id ("bd"));
      begin
         Check ("a border is currentcolor, the element's color",
             (for all S in Rose.UI.Styles.Side =>
                Box.Border_Width (S) = 1
                and then Shade (Box.Border_Color (S)) = "#800000"));
      end;

      Check ("a border with no style has no width",
             (for all S in Rose.UI.Styles.Side =>
                Page.Style (Id ("ta")).Border_Width (S) = 1
                and then Page.Style (Id ("x")).Border_Width (S) = 0));
      Check ("the default stylesheet's white space",
             Page.Style (Id ("ta")).White_Space = Pre
             and then Page.Style (Id ("x")).White_Space = Normal);
      Check ("percentages and auto are kept",
             Rose.UI.Styles.Image (Page.Style (Id ("w")).Width) = "50%"
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("w")).Margin (Rose.UI.Styles.Left))
               = "auto"
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("w")).Max_Width) = "none"
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("x")).Width) = "auto");

      Page.Add_Class (Id ("s"), "on");
      Check ("a class added restyles the element",
             Page.Doc.Attribute (Id ("s"), Class_Attribute) = "on"
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("s")).Padding (Rose.UI.Styles.Top))
               = "2px");
      Page.Add_Class (Id ("x"), "on");
      Page.Remove_Class (Id ("x"), "c");
      Check ("a class removed restyles the element",
             Page.Doc.Attribute (Id ("x"), Class_Attribute) = "on"
             and then Colour_Of ("x") = "#0000ff"
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("x")).Padding (Rose.UI.Styles.Top))
               = "2px");
      Page.Remove_Class (Id ("s"), "on");
      Check ("and the last class",
             Page.Doc.Attribute (Id ("s"), Class_Attribute) = ""
             and then Rose.UI.Styles.Image
               (Page.Style (Id ("s")).Padding (Rose.UI.Styles.Top))
               = "0px");

      Check ("a <style>'s warnings have the page's lines",
             Has_Warning (Page.Warnings, "page:17: float isn't a "
                          & "property"));
      Check ("a style attribute's warnings have its line",
             Has_Warning (Page.Warnings, "page:27: cursor: pointer"));
      Check ("the default stylesheet has no warnings",
             not Has_Warning (Page.Warnings, "default.css"));
   end;

   declare
      Page : Rose.UI.Pages.Page;
   begin
      Write_File ("build/page-1672.css",
                  "p { color: red }" & LF & "q { color: red }" & LF);
      Write_File ("build/page-1672.html",
                  "<html><head>" & LF
                  & "<link rel=""stylesheet"" href=""page-1672.css"">"
                  & LF & "</head><body><p id=""p"">x</p></body></html>");
      Page.Load ("build/page-1672.html");
      Check ("a linked stylesheet, relative to the page",
             Shade (Page.Style (Page.Element_By_Id ("p")).Color)
               = "#ff0000");
      Check ("its warnings name it",
             Has_Warning (Page.Warnings, "build/page-1672.css:2: "));
   end;

   declare
      Page : Rose.UI.Pages.Page;
   begin
      Page.Load_String
        ("<html><head>" & LF
         & "<link rel=""stylesheet"" href=""none.css""></head>"
         & "<body></body></html>",
         "page", Base => "build");
      Check ("a stylesheet that can't be opened (refused)", False);
   exception
      when E : Load_Error =>
         Check ("a stylesheet that can't be opened",
                Ada.Exceptions.Exception_Message (E)
                = "page:2: build/none.css can't be opened");
   end;

   declare
      Page : Rose.UI.Pages.Page;
   begin
      Page.Load ("build/none.html");
      Check ("a page that can't be opened (refused)", False);
   exception
      when E : Load_Error =>
         Check ("a page that can't be opened",
                Ada.Exceptions.Exception_Message (E)
                = "build/none.html: the page can't be opened");
   end;

   --  Layout (#1673)

   declare
      P      : Rose.UI.Pages.Page;
      Damage : Rose.UI.Boxes.Rectangle_List;

      function Root_Box return String
      is (Rose.UI.Boxes.Image (P.Box (P.Doc.Root).Border_Box));

   begin
      P.Load_String
        ("<html><body><div id=""a"" style=""height: 20px""></div>"
         & "<div id=""b"" style=""margin: 5px; padding: 3px; "
         & "border: 2px solid; height: 10px""></div>"
         & "<div id=""c"" style=""width: 50%; margin: 0 auto; "
         & "height: 4px""></div></body></html>", "blocks");
      Check ("nothing is laid out before the page has a size",
             not P.Box (P.Element_By_Id ("a")).Shown);

      P.Set_Size (200, 100);
      P.Take_Damage (Damage);
      Check ("a size damages the whole page",
             Natural (Damage.Length) = 1
             and then Rose.UI.Boxes.Image (Damage (1)) = "0,0 200x100");
      Check ("the root is as high as the surface",
             Root_Box = "0,0 200x100");
      Check ("a block is as high as its contents",
             Rose.UI.Boxes.Image
               (P.Box (P.Doc.Child_Element (P.Doc.Root, Body_Element))
                .Border_Box) = "0,0 200x54");
      Check ("blocks are stacked, as wide as their parent",
             Rect (P, "a") = "0,0 200x20");
      Check ("margins, borders and padding",
             Rect (P, "b") = "5,25 190x20"
             and then Rose.UI.Boxes.Image
               (Rose.UI.Boxes.Content_Box (P.Box (P.Element_By_Id ("b"))))
               = "10,30 180x10");
      Check ("a percentage width, centred by auto margins",
             Rect (P, "c") = "50,50 100x4");

      P.Set_Size (100, 50);
      Check ("a new size lays the page out again",
             Rect (P, "c") = "25,50 50x4" and then Root_Box = "0,0 100x50");
   end;

   declare
      P : Rose.UI.Pages.Page;

      function Text_Of (Id : String) return Node_Id
      is (P.Doc.First_Child (P.Element_By_Id (Id)));

   begin
      P.Load_String
        ("<html><body>"
         & "<p id=""p"" style=""width: 80px"">one two three four</p>"
         & "<p id=""q"" style=""width: 100px; text-align: center"">"
         & "ab <b id=""bb"">cd</b><br>e</p>"
         & "<p id=""pre"" style=""white-space: pre"">a  b" & LF & "c</p>"
         & "</body></html>", "text");
      P.Set_Size (200, 100);

      Check ("text wraps between words",
             Pieces (P, Text_Of ("p"))
               = "0,0 56x16:one two;0,16 80x16:three four;"
             and then Rect (P, "p") = "0,0 80x32");
      Check ("an inline element's text is on the line, centred",
             Pieces (P, Text_Of ("q")) = "30,32 16x16:ab;"
             and then Pieces (P, Text_Of ("bb")) = "54,32 16x16:cd;"
             and then Rect (P, "bb") = "54,32 16x16");
      Check ("<br> starts a line",
             Pieces (P, P.Doc.Last_Child (P.Element_By_Id ("q")))
               = "46,48 8x16:e;"
             and then Rect (P, "q") = "0,32 100x32");
      Check ("white-space: pre keeps spaces and line breaks",
             Pieces (P, Text_Of ("pre")) = "0,64 32x16:a  b;0,80 8x16:c;");
      Check ("the element at a point, in text",
             P.Element_At (40, 36) = P.Element_By_Id ("q")
             and then P.Element_At (60, 36) = P.Element_By_Id ("bb")
             and then P.Element_At (5, 5) = P.Element_By_Id ("p"));
      Check ("the element at a point, in blocks",
             P.Element_At (150, 5)
               = P.Doc.Child_Element (P.Doc.Root, Body_Element)
             and then P.Element_At (150, 99) = P.Doc.Root
             and then P.Element_At (150, 150) = No_Node);
   end;

   declare
      P : Rose.UI.Pages.Page;
   begin
      P.Load_String
        ("<html><body>" & LF
         & "<div id=""row"" style=""display: flex; gap: 10px; "
         & "width: 300px"">"
         & "<div id=""r1"" style=""width: 50px; height: 20px""></div>"
         & "<div id=""r2"" style=""flex-grow: 1; height: 10px""></div>"
         & "<div id=""r3"" style=""width: 40px; flex-grow: 1""></div>"
         & "</div>" & LF
         & "<div id=""jc"" style=""display: flex; "
         & "justify-content: center; align-items: center; width: 100px; "
         & "height: 40px"">"
         & "<div id=""j1"" style=""width: 20px; height: 10px""></div>"
         & "</div>" & LF
         & "<div id=""sb"" style=""display: flex; "
         & "justify-content: space-between; width: 100px"">"
         & "<span id=""s1"">ab</span> <span id=""s2"">cd</span></div>" & LF
         & "<div id=""col"" style=""display: flex; flex-direction: column; "
         & "height: 100px; width: 50px"">"
         & "<div id=""c1"" style=""height: 30px""></div>"
         & "<div id=""c2"" style=""flex-grow: 1""></div></div>" & LF
         & "<div id=""ma"" style=""display: flex; width: 100px"">"
         & "<div id=""m1"" style=""width: 10px; height: 5px""></div>"
         & "<div id=""m2"" style=""width: 10px; height: 5px; "
         & "margin-left: auto""></div></div>" & LF
         & "<div id=""sh"" style=""display: flex; width: 100px"">"
         & "<div id=""h1"" style=""width: 80px; height: 1px""></div>"
         & "<div id=""h2"" style=""width: 120px; height: 1px; "
         & "flex-shrink: 3""></div></div>" & LF
         & "</body></html>", "flex");
      P.Set_Size (400, 300);

      Check ("a flex row: sizes, gaps and grow",
             Rect (P, "r1") = "0,0 50x20"
             and then Rect (P, "r2") = "60,0 95x10"
             and then Rect (P, "r3") = "165,0 135x20"
             and then Rect (P, "row") = "0,0 300x20");
      Check ("justify-content and align-items: center",
             Rect (P, "j1") = "40,35 20x10");
      Check ("space-between, with the space between the items ignored",
             Rect (P, "s1") = "0,60 16x16"
             and then Rect (P, "s2") = "84,60 16x16");
      Check ("a flex column: grow, and stretch across",
             Rect (P, "c1") = "0,76 50x30"
             and then Rect (P, "c2") = "0,106 50x70"
             and then Rect (P, "col") = "0,76 50x100");
      Check ("an auto margin takes the free space",
             Rect (P, "m1") = "0,176 10x5"
             and then Rect (P, "m2") = "90,176 10x5");
      Check ("flex-shrink, weighted by the base size",
             Rect (P, "h1") = "0,181 62x1"
             and then Rect (P, "h2") = "62,181 38x1");
   end;

   declare
      P      : Rose.UI.Pages.Page;
      Damage : Rose.UI.Boxes.Rectangle_List;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

   begin
      P.Load_String
        ("<html><body>"
         & "<p id=""ctl""><button id=""bt"">OK</button> <input id=""in"">"
         & "</p>"
         & "<label id=""lb""><input type=""checkbox"" id=""cb""> Wrap"
         & "</label>"
         & "<div><canvas id=""cv"" width=""30"" height=""20""></canvas>"
         & "<canvas id=""cd""></canvas></div>"
         & "<select id=""dd""><option id=""d1"">One</option>"
         & "<option>Three</option></select>"
         & "<select id=""lbx"" size=""2""><option id=""o1"">a</option>"
         & "<option id=""o2"">b</option><option id=""o3"">c</option>"
         & "</select></body></html>", "controls");
      P.Set_Size (800, 600);

      Check ("a button is sized by its text, a field by its size",
             Rect (P, "bt") = "0,0 26x22"
             and then Rect (P, "in") = "34,0 170x22"
             and then Rect (P, "ctl") = "0,0 800x22");
      Check ("a check box in a label, and text centred on the line",
             Rect (P, "cb") = "0,22 22x18"
             and then Pieces (P, P.Doc.Last_Child (Id ("lb")))
               = "30,23 32x16:Wrap;"
             and then Rect (P, "lb") = "0,22 62x18");
      Check ("a canvas, with and without its size",
             Rect (P, "cv") = "0,105 30x20"
             and then Rect (P, "cd") = "30,40 300x150");
      Check ("a drop-down is as wide as its widest option",
             Rect (P, "dd") = "0,198 66x22"
             and then not P.Box (Id ("d1")).Shown);
      Check ("a list box is size lines high, with a scroll bar",
             Rect (P, "lbx") = "66,190 30x38"
             and then P.Box (Id ("lbx")).Vertical_Bar
             and then not P.Box (Id ("lbx")).Horizontal_Bar
             and then Rect (P, "o1") = "71,193 8x16"
             and then Rect (P, "o3") = "71,225 8x16");

      P.Take_Damage (Damage);
      P.Scroll (Id ("lbx"), 0, 100);
      Check ("scrolling stops at the end of the contents",
             P.Box (Id ("lbx")).Scroll_Y = 16
             and then P.Box (Id ("lbx")).Scroll_X = 0);
      Check ("a scrolled box is moved, and cut to what can be seen",
             Rose.UI.Boxes.Image (P.Screen_Box (Id ("o3"))) = "71,209 8x16"
             and then Rose.UI.Boxes.Image (P.Screen_Box (Id ("o1")))
               = "71,191 8x2");
      Check ("the element at a point, scrolled",
             P.Element_At (72, 215) = Id ("o3"));
      P.Take_Damage (Damage);
      Check ("scrolling damages the box",
             Natural (Damage.Length) = 1
             and then Rose.UI.Boxes.Image (Damage (1)) = "66,190 30x38");
   end;

   declare
      P : Rose.UI.Pages.Page;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

      Body_Node : Node_Id;
   begin
      P.Load_String
        ("<html><body>"
         & "<div id=""sc"" style=""height: 32px; overflow: auto"">"
         & "<p>a</p><p id=""sb"">b</p><p>c</p></div>"
         & "<div id=""none"" hidden><p id=""inner"">x</p></div>"
         & "<div id=""vis"" style=""visibility: hidden; height: 5px"">"
         & "</div>"
         & "<div id=""ov"" style=""width: 20px; height: 10px; "
         & "overflow: hidden""><p id=""wide"" style=""width: 50px"">x</p>"
         & "</div></body></html>", "overflow");
      P.Set_Size (200, 100);
      Body_Node := P.Doc.Child_Element (P.Doc.Root, Body_Element);

      Check ("overflow: auto gives a scroll bar when it is needed",
             Rect (P, "sc") = "0,0 200x32"
             and then P.Box (Id ("sc")).Vertical_Bar
             and then not P.Box (Id ("sc")).Horizontal_Bar
             and then Rect (P, "sb") = "0,16 188x16"
             and then Rose.UI.Boxes.Max_Scroll_Y (P.Box (Id ("sc"))) = 16);
      P.Scroll (Id ("sc"), 0, 5);
      Check ("scrolling moves the contents",
             Rose.UI.Boxes.Image (P.Screen_Box (Id ("sb"))) = "0,11 188x16");
      Check ("display: none takes no space",
             not P.Box (Id ("none")).Shown
             and then not P.Box (Id ("inner")).Shown
             and then Rect (P, "vis") = "0,32 200x5");
      Check ("visibility: hidden keeps its space, but isn't found",
             P.Element_At (10, 34) = Body_Node);
      Check ("overflow: hidden cuts, with no scroll bar",
             Rose.UI.Boxes.Image (P.Screen_Box (Id ("wide"))) = "0,37 20x10"
             and then not P.Box (Id ("ov")).Vertical_Bar
             and then not P.Box (Id ("ov")).Horizontal_Bar
             and then P.Element_At (30, 40) = Body_Node);
   end;

   declare
      P      : Rose.UI.Pages.Page;
      Damage : Rose.UI.Boxes.Rectangle_List;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

      function Images return String;

      ------------
      -- Images --
      ------------

      function Images return String is
         Result : Ada.Strings.Unbounded.Unbounded_String;
      begin
         for Area of Damage loop
            Ada.Strings.Unbounded.Append
              (Result, Rose.UI.Boxes.Image (Area) & ";");
         end loop;
         return Ada.Strings.Unbounded.To_String (Result);
      end Images;

   begin
      P.Load_String
        ("<html><head><style>.red { color: red }</style></head><body>"
         & "<p id=""d1"">one</p><p id=""d2"">two</p></body></html>",
         "damage");
      P.Set_Size (100, 200);
      P.Take_Damage (Damage);

      P.Add_Class (Id ("d1"), "red");
      P.Take_Damage (Damage);
      Check ("a restyle damages the element", Images = "0,0 100x16;");

      P.Set_Text (P.Doc.First_Child (Id ("d1")), "ONE");
      P.Take_Damage (Damage);
      Check ("new text of the same size damages only the text",
             Images = "0,0 24x16;");

      P.Set_Text (P.Doc.First_Child (Id ("d1")),
                  "one two three four five six seven");
      P.Take_Damage (Damage);
      Check ("longer text lays out again, and damages what moved",
             Rect (P, "d1") = "0,0 100x64"
             and then Rect (P, "d2") = "0,64 100x16"
             and then Images = "0,0 100x80;");

      P.Take_Damage (Damage);
      Check ("damage is taken once", Damage.Is_Empty);

      P.Load_String ("<html><body><p>x</p></body></html>", "again");
      P.Take_Damage (Damage);
      Check ("a page loaded keeps the size, and is damaged",
             P.Width = 100 and then P.Height = 200
             and then Images = "0,0 100x200;");
   end;

   --  Drawing (#1674)

   declare
      use type Rose.Drawing.Pixel;

      Width  : constant := 120;
      Height : constant := 80;
      Pixels : aliased Pixel_Buffer (0 .. Width * Height - 1) :=
        (others => 0);
      Target : constant Rose.Drawing.Bitmap :=
        Rose.Drawing.To_Bitmap (Pixels'Address, Width, Height);
      P      : Rose.UI.Pages.Page;
      Drawn  : Rose.UI.Boxes.Rectangle_List;
      Red    : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (255, 0, 0);
      Blue   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 0, 255);
      Lime   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 255, 0);
      Navy   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 0, 128);
      Back   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (16, 32, 48);
      Old    : constant Rose.Drawing.Pixel := 16#12_3456#;

      function At_Pixel (X, Y : Natural) return Rose.Drawing.Pixel
      is (Rose.Drawing.Get (Target, X, Y));

   begin
      P.Load_String
        ("<html><head><style>.on { background-color: navy }</style>"
         & "</head>"
         & "<body style=""background-color: #102030"">"
         & "<div style=""width: 20px; height: 10px; border: 2px solid red; "
         & "background-color: blue""></div>"
         & "<p id=""t"" style=""color: lime; height: 16px"">H</p>"
         & "<p style=""color: lime; font-weight: bold; height: 16px"">H</p>"
         & "<div style=""width: 20px; height: 10px; overflow: hidden"">"
         & "<div style=""width: 50px; height: 10px; "
         & "background-color: red""></div></div>"
         & "<p style=""color: navy"">&#x20AC;</p>"
         & "</body></html>", "drawing");
      P.Set_Size (Width, Height);
      Rose.UI.Pages.Painting.Redraw (P, Target, Drawn);

      Check ("the whole page is drawn at first",
             Natural (Drawn.Length) = 1
             and then Rose.UI.Boxes.Image (Drawn (1)) = "0,0 120x80");
      Check ("the body's background is the page's",
             At_Pixel (100, 78) = Back and then At_Pixel (100, 0) = Back);
      Check ("a border and a background",
             At_Pixel (0, 0) = Red and then At_Pixel (23, 13) = Red
             and then At_Pixel (2, 2) = Blue
             and then At_Pixel (21, 11) = Blue
             and then At_Pixel (24, 0) = Back);
      Check ("text in its colour",
             Count (Target, (0, 14, 8, 16), Lime) > 10);
      Check ("bold text strikes each glyph twice",
             Count (Target, (0, 30, 10, 16), Lime)
               > Count (Target, (0, 14, 10, 16), Lime));
      Check ("overflow: hidden cuts its contents",
             At_Pixel (5, 50) = Red and then At_Pixel (25, 50) = Back);
      Check ("a character outside Latin-1 is a box",
             At_Pixel (1, 58) = Navy and then At_Pixel (1, 69) = Navy
             and then At_Pixel (3, 62) = Back);

      Pixels := (others => Old);
      P.Add_Class (P.Element_By_Id ("t"), "on");
      Rose.UI.Pages.Painting.Redraw (P, Target, Drawn);
      Check ("a change redraws only what changed",
             Natural (Drawn.Length) = 1
             and then Rose.UI.Boxes.Image (Drawn (1)) = "0,14 120x16"
             and then Count (Target, (0, 14, 8, 16), Lime) > 10
             and then At_Pixel (100, 20) = Navy
             and then At_Pixel (100, 13) = Old
             and then At_Pixel (100, 30) = Old);
   end;

   declare
      use type Rose.Drawing.Pixel;

      Width  : constant := 300;
      Height : constant := 40;
      Pixels : aliased Pixel_Buffer (0 .. Width * Height - 1) :=
        (others => 0);
      Target : constant Rose.Drawing.Bitmap :=
        Rose.Drawing.To_Bitmap (Pixels'Address, Width, Height);
      P      : Rose.UI.Pages.Page;
      Black  : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 0, 0);
      White  : constant Rose.Drawing.Pixel :=
        Rose.Drawing.RGB (255, 255, 255);
   begin
      P.Load_String
        ("<html><body><input type=""checkbox"" id=""c1"" checked>"
         & "<input type=""checkbox"" id=""c2"">"
         & "<progress id=""pg"" value=""50"" max=""100""></progress>"
         & "<select id=""dd""><option>ab</option><option selected>cd"
         & "</option></select></body></html>", "controls");
      P.Set_Size (Width, Height);
      Rose.UI.Pages.Painting.Draw (P, Target, (0, 0, Width, Height));

      Check ("controls are laid out for drawing",
             Rect (P, "c1") = "0,2 22x18"
             and then Rect (P, "pg") = "44,3 160x16"
             and then Rect (P, "dd") = "204,0 42x22");
      Check ("a check box's tick, when it is checked",
             Count (Target, (5, 5, 12, 12), Black) > 0
             and then Count (Target, (27, 5, 12, 12), Black) = 0);
      Check ("a progress bar's fill",
             Count (Target, (44, 3, 80, 16), Black) = 80 * 16
             and then At_Pixel_Of (Target, 150, 10) = White);
      Check ("a drop-down's option and arrow",
             Count (Target, (209, 3, 16, 16), Black) > 0
             and then At_Pixel_Of (Target, 235, 9) = Black);
   end;

   declare
      use type Rose.Drawing.Pixel;

      Width  : constant := 64;
      Height : constant := 50;
      Pixels : aliased Pixel_Buffer (0 .. Width * Height - 1) :=
        (others => 0);
      Target : constant Rose.Drawing.Bitmap :=
        Rose.Drawing.To_Bitmap (Pixels'Address, Width, Height);
      P      : Rose.UI.Pages.Page;
      Track  : constant Rose.Drawing.Pixel :=
        Rose.Drawing.RGB (224, 224, 224);
      Thumb  : constant Rose.Drawing.Pixel :=
        Rose.Drawing.RGB (160, 160, 160);
      Ignored : Rose.UI.Boxes.Rectangle_List;
   begin
      P.Load_String
        ("<html><body><div id=""sc"" style=""height: 32px; width: 60px; "
         & "overflow: auto""><p>a</p><p>b</p><p>c</p><p>d</p></div>"
         & "</body></html>", "scroll bars");
      P.Set_Size (Width, Height);
      Rose.UI.Pages.Painting.Redraw (P, Target, Ignored);
      Check ("a scroll bar: its track and its thumb",
             At_Pixel_Of (Target, 49, 20) = Track
             and then At_Pixel_Of (Target, 52, 5) = Thumb
             and then At_Pixel_Of (Target, 52, 20) = Track);

      P.Scroll (P.Element_By_Id ("sc"), 0, 100);
      Rose.UI.Pages.Painting.Redraw (P, Target, Ignored);
      Check ("the thumb follows the scroll offset",
             At_Pixel_Of (Target, 52, 20) = Thumb
             and then At_Pixel_Of (Target, 52, 5) = Track);
   end;

   declare
      use type Rose.Drawing.Pixel;

      NUL    : constant Character := Character'Val (0);
      Width  : constant := 40;
      Height : constant := 20;
      Pixels : aliased Pixel_Buffer (0 .. Width * Height - 1) :=
        (others => 0);
      Target : constant Rose.Drawing.Bitmap :=
        Rose.Drawing.To_Bitmap (Pixels'Address, Width, Height);
      P      : Rose.UI.Pages.Page;
      Drawn  : Rose.UI.Boxes.Rectangle_List;
      Red    : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (255, 0, 0);
      Lime   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 255, 0);
      Blue   : constant Rose.Drawing.Pixel := Rose.Drawing.RGB (0, 0, 255);
      White  : constant Rose.Drawing.Pixel :=
        Rose.Drawing.RGB (255, 255, 255);
   begin
      --  A QOI image two pixels wide and one high, red then lime, each
      --  written whole (QOI_OP_RGB), and the end marker.

      Write_File
        ("build/pic-1674.qoi",
         "qoif" & NUL & NUL & NUL & Character'Val (2)
         & NUL & NUL & NUL & Character'Val (1)
         & Character'Val (3) & NUL
         & Character'Val (16#FE#) & Character'Val (255) & NUL & NUL
         & Character'Val (16#FE#) & NUL & Character'Val (255) & NUL
         & NUL & NUL & NUL & NUL & NUL & NUL & NUL & Character'Val (1));
      Write_File
        ("build/page-1674.html",
         "<html><body><img id=""im"" src=""pic-1674.qoi"">"
         & "<img id=""big"" src=""pic-1674.qoi"" "
         & "style=""width: 4px; height: 2px"">"
         & "<canvas id=""cv"" width=""3"" height=""3""></canvas>"
         & "</body></html>");
      P.Load ("build/page-1674.html");
      P.Set_Size (Width, Height);
      Rose.UI.Pages.Painting.Redraw (P, Target, Drawn);

      Check ("an image is its picture's size, unless CSS says",
             Rect (P, "im") = "0,7 2x1" and then Rect (P, "big") = "2,7 4x2");
      Check ("an image's pixels",
             At_Pixel_Of (Target, 0, 7) = Red
             and then At_Pixel_Of (Target, 1, 7) = Lime);
      Check ("an image scaled to its box",
             At_Pixel_Of (Target, 3, 7) = Red
             and then At_Pixel_Of (Target, 4, 8) = Lime);
      Check ("a canvas starts white",
             Rect (P, "cv") = "6,6 3x3"
             and then At_Pixel_Of (Target, 7, 7) = White);

      Rose.Drawing.Fill
        (P.Canvas (P.Element_By_Id ("cv")), (0, 0, 3, 3), Blue);
      P.Canvas_Changed (P.Element_By_Id ("cv"));
      Rose.UI.Pages.Painting.Redraw (P, Target, Drawn);
      Check ("a canvas's pixels, once the program has drawn them",
             Natural (Drawn.Length) = 1
             and then Rose.UI.Boxes.Image (Drawn (1)) = "6,6 3x3"
             and then At_Pixel_Of (Target, 7, 7) = Blue);
   end;

   declare
      P : Rose.UI.Pages.Page;
   begin
      P.Load_String
        ("<html><body>" & LF & "<img src=""page-1674.html""></body></html>",
         "page", Base => "build");
      Check ("an image that isn't QOI (refused)", False);
   exception
      when E : Load_Error =>
         Check ("an image that isn't QOI",
                Contains (Ada.Exceptions.Exception_Message (E),
                          "page:2: build/page-1674.html isn't a QOI image"));
   end;

   --  The default stylesheet, default.css (#1676)

   declare
      P : Rose.UI.Pages.Page;
   begin
      P.Load_String ("<html><body><p>x</p></body></html>", "page");
      Check ("default.css loads with no warnings", P.Warnings.Is_Empty);
      Check ("default.css is read from the library's directory",
             Rose.UI.Library.Default_Stylesheet = "../share/default.css");
   end;

   declare
      P : Rose.UI.Pages.Page;
   begin
      Rose.UI.Library.Set_Directory ("build/no-library");
      P.Load_String ("<html><body></body></html>", "page");
      Rose.UI.Library.Set_Directory ("../share");
      Check ("a page with no UI.Html library (refused)", False);
   exception
      when E : Load_Error =>
         Rose.UI.Library.Set_Directory ("../share");
         Check ("a page with no UI.Html library",
                Ada.Exceptions.Exception_Message (E)
                = "the UI.Html library isn't installed: "
                & "build/no-library/default.css can't be opened");
   end;

   --  Controls, focus, keys, the pointer and handlers (#1675)

   declare
      package Ev renames Rose.UI.Events;
      package Log renames UI_Test_Handlers;
      use type Ev.Input;
      use type Ev.Input_Kind;
      use type Rose.UI.Boxes.Rectangle;

      P : Rose.UI.Pages.Page;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

      function Is_Set
        (Name  : String;
         Which : Pseudo_Class)
         return Boolean
      is (P.State (Id (Name), Which));

      function Repeat (Text : String; Count : Natural) return String
      is (if Count = 0 then "" else Text & Repeat (Text, Count - 1));

   begin
      P.Load_String
        ("<!DOCTYPE html><html><head><title>t</title><style>" & LF
         & "#scroller { overflow: auto; height: 40px; width: 100px }" & LF
         & "#tall { height: 200px }" & LF
         & "canvas { width: 20px; height: 20px }" & LF
         & "</style></head><body>" & LF
         & "<label for=""title"">Title</label>" & LF
         & "<input id=""title"" maxlength=""5"">" & LF
         & "<textarea id=""body""></textarea>" & LF
         & "<input type=""checkbox"" id=""done"">"
         & "<label for=""done"">Done</label>" & LF
         & "<input type=""radio"" name=""size"" id=""small"" checked>" & LF
         & "<input type=""radio"" name=""size"" id=""large"">" & LF
         & "<select id=""notes"" size=""3""><option>One</option>"
         & "<option value=""2"">Two</option></select>" & LF
         & "<button id=""save"">Save</button>" & LF
         & "<button id=""go"" data-action=""run"">Go</button>" & LF
         & "<canvas id=""cv"" width=""10"" height=""10""></canvas>" & LF
         & "<div id=""scroller""><div id=""tall"">x</div></div>" & LF
         & "</body></html>", "controls");
      P.Set_Size (400, 400);
      P.Connect ("title", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("body", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("done", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("small", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("large", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("notes", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("save", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("run", UI_Test_Handlers.Record_Event'Access);
      P.Connect ("cv", UI_Test_Handlers.Record_Event'Access);

      --  Finding controls

      Check ("a control by id", P.Button ("save").Text = "Save");

      begin
         Check ("another kind of control (refused)",
                P.Button ("title").Text = "");
      exception
         when E : Control_Error =>
            Check ("another kind of control",
                   Ada.Exceptions.Exception_Message (E)
                   = "the element whose id is ""title"" is "
                   & "<input type=""text"">, not a button");
      end;

      begin
         Check ("an id that isn't there (refused)",
                P.Element ("none").Id = "");
      exception
         when E : Control_Error =>
            Check ("an id that isn't there",
                   Ada.Exceptions.Exception_Message (E)
                   = "no element has the id ""none""");
      end;

      --  Changing controls

      P.Text_Input ("title").Set_Text ("Notes");
      Check ("a text field's value",
             P.Text_Input ("title").Text = "Notes"
             and then P.Doc.Attribute (Id ("title"), Value_Attribute)
                      = "Notes");
      P.Text_Input ("title").Set_Text ("");

      P.Check_Box ("large").Set_Checked;
      Check ("checking a radio button clears the others of its group",
             P.Check_Box ("large").Is_Checked
             and then not P.Check_Box ("small").Is_Checked);
      P.Check_Box ("small").Set_Checked;

      declare
         Notes : constant Rose.UI.Controls.Select_Box :=
           P.Select_Box ("notes");
      begin
         Check ("a select's options",
                Notes.Option_Count = 2 and then Notes.Selected = 0
                and then Notes.Selected_Value = "");
         Notes.Set_Selected (2);
         Check ("choosing an option",
                Notes.Selected = 2 and then Notes.Selected_Value = "2");
         Notes.Set_Selected (0);

         Notes.Append_Html ("<option id=""three"">Three</option>");
         Check ("an option added from a fragment",
                Notes.Option_Count = 3
                and then P.Box (Id ("three")).Shown
                and then P.Element ("three").Text = "Three");

         begin
            Notes.Append_Html ("<div>x</div>");
            Check ("a fragment outside the subset (refused)", False);
         exception
            when E : Load_Error =>
               Check ("a fragment outside the subset",
                      Contains (Ada.Exceptions.Exception_Message (E),
                                "fragment:1:")
                      and then Notes.Option_Count = 3);
         end;

         begin
            Notes.Append_Html ("<option id=""save"">x</option>");
            Check ("a fragment with an id that is on the page (refused)",
                   False);
         exception
            when E : Load_Error =>
               Check ("a fragment with an id that is on the page",
                      Contains (Ada.Exceptions.Exception_Message (E),
                                "already on")
                      and then Notes.Option_Count = 3);
         end;

         declare
            Damage : Rose.UI.Boxes.Rectangle_List;
         begin
            P.Take_Damage (Damage);
            P.Element ("three").Remove;
            P.Take_Damage (Damage);
            Check ("removing a control",
                   Notes.Option_Count = 2
                   and then Id ("three") = No_Node
                   and then not Damage.Is_Empty);
         end;
      end;

      P.Button ("go").Set_Disabled;
      Check ("disabling a control",
             P.Button ("go").Is_Disabled and then Is_Set ("go", Disabled));
      P.Button ("go").Set_Disabled (False);
      Check ("enabling it again", not Is_Set ("go", Disabled));

      P.Element ("tall").Set_Hidden;
      Check ("hiding an element", not P.Box (Id ("tall")).Shown);
      P.Element ("tall").Set_Hidden (False);
      Check ("showing it again", P.Box (Id ("tall")).Shown);

      P.Button ("go").Set_Text ("Run");
      Check ("a button's text", P.Button ("go").Text = "Run");

      --  The focus and keys

      Log.Clear;
      P.Handle (Ev.Key (9));
      Check ("Tab focuses the first control",
             P.Focus = Id ("title") and then Is_Set ("title", Focus));
      P.Handle (Ev.Key (9));
      Check ("Tab moves the focus on",
             P.Focus = Id ("body") and then not Is_Set ("title", Focus));
      P.Handle (Ev.Key (9, Rose.Keys.Shift));
      Check ("Shift+Tab moves it back", P.Focus = Id ("title"));

      Type_Text (P, "Hello!");
      Check ("typing in a text field, to its maxlength",
             P.Text_Input ("title").Text = "Hello"
             and then Log.Log = Repeat ("title:TEXT_CHANGED;", 5));

      P.Handle (Ev.Key (Rose.Keys.Left));
      P.Handle (Ev.Key (8));
      Check ("editing a text field",
             P.Text_Input ("title").Text = "Helo" and then P.Caret = 3);

      declare
         Damage : Rose.UI.Boxes.Rectangle_List;
         Field  : constant Rose.UI.Boxes.Rectangle :=
           P.Screen_Box (Id ("title"));
      begin
         P.Take_Damage (Damage);
         Type_Text (P, "a");
         P.Take_Damage (Damage);
         Check ("typing damages only the field",
                not Damage.Is_Empty
                and then (for all Area of Damage =>
                            Rose.UI.Boxes.Intersection (Area, Field)
                            = Area));
      end;

      Log.Clear;
      P.Handle (Ev.Key (10));
      Check ("Enter in a text field", Log.Log = "title:ENTER;");

      P.Text_Input ("title").Set_Text ("");
      P.Handle (Ev.Key (16#E9#));
      Check ("a character outside ASCII",
             P.Text_Input ("title").Text = Rose.UI.Text.Encode (16#E9#));
      P.Handle (Ev.Key (8));
      Check ("rubbing it out", P.Text_Input ("title").Text = "");

      P.Handle (Ev.Key (9));
      Type_Text (P, "ab");
      P.Handle (Ev.Key (10));
      Type_Text (P, "c");
      Check ("typing lines in a text area",
             P.Text_Area ("body").Text = "ab" & LF & "c"
             and then P.Caret = 4);
      P.Handle (Ev.Key (Rose.Keys.Up));
      Check ("Up in a text area keeps the column", P.Caret = 1);
      Type_Text (P, "x");
      Check ("typing in the line above",
             P.Text_Area ("body").Text = "axb" & LF & "c");

      Log.Clear;
      P.Handle (Ev.Key (9));
      P.Handle (Ev.Key (32));
      Check ("Space toggles a check box",
             P.Check_Box ("done").Is_Checked
             and then Log.Log = "done:TOGGLED;");

      Log.Clear;
      P.Handle (Ev.Key (9));
      P.Handle (Ev.Key (Rose.Keys.Down));
      Check ("an arrow chooses the next radio button",
             P.Focus = Id ("large")
             and then P.Check_Box ("large").Is_Checked
             and then not P.Check_Box ("small").Is_Checked
             and then Log.Log = "large:TOGGLED;");

      Log.Clear;
      P.Handle (Ev.Key (9));
      P.Handle (Ev.Key (Rose.Keys.Down));
      P.Handle (Ev.Key (Rose.Keys.Down));
      Check ("arrows choose among a select's options",
             P.Focus = Id ("notes")
             and then P.Select_Box ("notes").Selected = 2
             and then Log.Log = Repeat ("notes:SELECTION_CHANGED;", 2));

      Log.Clear;
      P.Handle (Ev.Key (9));
      P.Handle (Ev.Key (10));
      P.Handle (Ev.Key (32));
      Check ("Enter and Space click a button",
             Log.Log = "save:CLICK;save:CLICK;");

      Log.Clear;
      P.Handle (Ev.Key (9));
      P.Handle (Ev.Key (10));
      Check ("a button's action is its data-action", Log.Log = "run:CLICK;");

      Log.Clear;
      P.Handle (Ev.Key (9));
      Type_Text (P, "a");
      Check ("a canvas gets keys", Log.Log = "cv:CANVAS_KEY 97;");

      P.Handle (Ev.Key (9));
      Check ("Tab goes round the page", P.Focus = Id ("title"));

      P.Handle (Ev.Focus (False));
      Check ("the surface loses the keyboard",
             P.Focus = Id ("title") and then not Is_Set ("title", Focus));
      P.Handle (Ev.Focus (True));
      Check ("and has it again", Is_Set ("title", Focus));

      --  The pointer

      declare
         X, Y : Integer;
      begin
         Center (P, Id ("save"), X, Y);
         P.Handle (Ev.Pointer (X, Y));
         Check (":hover, on what the pointer is over and around it",
                Is_Set ("save", Hover)
                and then P.State (P.Doc.Parent (Id ("save")), Hover)
                and then not Is_Set ("go", Hover));

         P.Handle (Ev.Pointer (X, Y, 1));
         Check (":active while a button is down on a control",
                Is_Set ("save", Active) and then P.Focus = Id ("save"));

         Log.Clear;
         P.Handle (Ev.Pointer (399, 399, 1));
         P.Handle (Ev.Pointer (399, 399, 0));
         Check ("a release somewhere else doesn't click",
                not Is_Set ("save", Active) and then not Is_Set ("save", Hover)
                and then Log.Log = "");
      end;

      Log.Clear;
      Click_On (P, Id ("save"));
      Check ("a click", Log.Log = "save:CLICK;");

      Log.Clear;
      Click_On (P, P.Doc.Next_Sibling (Id ("done")));
      Check ("a click on a label clicks its control",
             not P.Check_Box ("done").Is_Checked
             and then P.Focus = Id ("done")
             and then Log.Log = "done:TOGGLED;");

      Log.Clear;
      Click_On (P, P.Doc.First_Child (Id ("notes")));
      Check ("a click on an option chooses it",
             P.Select_Box ("notes").Selected = 1
             and then Log.Log = "notes:SELECTION_CHANGED;");

      Click_On (P, Id ("title"));
      Check ("a click on a field puts the cursor there",
             P.Focus = Id ("title") and then P.Caret = 0
             and then P.Cursor = Rose.UI.Css.Text);

      declare
         Canvas : constant Rose.UI.Boxes.Rectangle :=
           P.Screen_Box (Id ("cv"));
         X      : constant Integer := Canvas.X + 4;
         Y      : constant Integer := Canvas.Y + 6;
      begin
         Log.Clear;
         P.Handle (Ev.Pointer (X, Y));
         P.Handle (Ev.Pointer (X, Y, 1));
         P.Handle (Ev.Pointer (X + 26, Y, 1));
         P.Handle (Ev.Pointer (X + 26, Y, 0));
         Check ("a canvas gets the pointer, in its own pixels",
                Log.Log = "cv:CANVAS_POINTER 2,3 0;cv:CANVAS_POINTER 2,3 1;"
                & "cv:CANVAS_POINTER 15,3 1;cv:CANVAS_POINTER 15,3 0;"
                and then P.Focus = Id ("cv"));
      end;

      declare
         X, Y : Integer;
      begin
         Center (P, Id ("scroller"), X, Y);
         P.Handle (Ev.Pointer (X - 20, Y));
         P.Handle (Ev.Wheel (1));
         Check ("the wheel scrolls", P.Box (Id ("scroller")).Scroll_Y = 48);
         P.Handle (Ev.Wheel (-5));
         Check ("and back, to the top",
                P.Box (Id ("scroller")).Scroll_Y = 0);
      end;

      declare
         B     : constant Rose.UI.Boxes.Box := P.Box (Id ("scroller"));
         Thumb : constant Rose.UI.Boxes.Rectangle :=
           Rose.UI.Boxes.Vertical_Thumb (B);
         Room  : constant Integer :=
           Rose.UI.Boxes.Vertical_Track (B).Height - Thumb.Height;
         X     : constant Integer := Thumb.X + Thumb.Width / 2;
         Y     : constant Integer := Thumb.Y + Thumb.Height / 2;
      begin
         P.Handle (Ev.Pointer (X, Y, 1));
         P.Handle (Ev.Pointer (X, Y + 10, 1));
         P.Handle (Ev.Pointer (X, Y + 10, 0));
         Check ("dragging a scroll bar's thumb",
                P.Box (Id ("scroller")).Scroll_Y
                = 10 * Rose.UI.Boxes.Max_Scroll_Y (B) / Room
                and then P.Box (Id ("scroller")).Scroll_Y > 0);
      end;

      P.Handle (Ev.Size (300, 200));
      Check ("a Size event", P.Width = 300 and then P.Height = 200);

      Log.Clear;
      P.Connect ("save", UI_Test_Handlers.Remove_Control'Access);
      P.Handle (Ev.Pointer (0, 0));
      Click_On (P, Id ("save"));
      Check ("a handler that changes the page",
             Log.Log = "save:CLICK;" and then Id ("save") = No_Node);

      Check ("not closed", not P.Is_Closed);
      P.Handle (Ev.Close);
      Check ("a Close event", P.Is_Closed);

      Check ("a key from the surface's words",
             Ev.Decode (1, 65, 1, 0) = Ev.Key (65, Rose.Keys.Shift));
      Check ("a pointer from the surface's words",
             Ev.Decode (2, 16#FFFF_FFFF#, 5, 1) = Ev.Pointer (-1, 5, 1));
      Check ("an event of a kind Rose.UI doesn't know",
             Ev.Decode (9, 0, 0, 0).Kind = Ev.Other_Input);
   end;

   --  The page of notes, Rose.UI's demonstration (#1677): it loads with
   --  no warnings, has each control that notes looks up, and lays out
   --  in a window and in a strip as low as the toolbar's (ADR 0058).

   declare
      P : Rose.UI.Pages.Page;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

      function Screen (Name : String) return Rose.UI.Boxes.Rectangle
      is (P.Screen_Box (Id (Name)));

   begin
      P.Load ("../../../utilities/notes/library/notes.html");
      Check ("notes.html loads with no warnings", P.Warnings.Is_Empty);
      for Item of P.Warnings loop
         Ada.Text_IO.Put_Line ("  " & Image (Item));
      end loop;

      Check ("notes.html has notes's controls",
             P.Text_Input ("title").Id = "title"
             and then P.Text_Area ("text").Id = "text"
             and then P.Select_Box ("notes").Option_Count = 0
             and then P.Check_Box ("pinned").Id = "pinned"
             and then P.Button ("add").Id = "add"
             and then P.Button ("delete").Id = "delete"
             and then P.Button ("clear").Id = "clear"
             and then P.Canvas ("sketch").Pixels.Width = 96);

      P.Set_Size (640, 400);
      Check ("notes.html in a window: list, text and sketch side by side",
             Screen ("notes").X + Screen ("notes").Width <= Screen ("text").X
             and then Screen ("text").X + Screen ("text").Width
                        <= Screen ("sketch").X
             and then Screen ("sketch").X + Screen ("sketch").Width <= 640);
      Check ("notes.html in a window: the text fills the height",
             Screen ("text").Y + Screen ("text").Height > 300);

      P.Set_Size (240, 32);
      Check ("notes.html in a toolbar's strip",
             P.Width = 240 and then P.Height = 32);
   exception
      when E : others =>
         Check ("notes.html: " & Ada.Exceptions.Exception_Message (E),
                False);
   end;

   --  A program closes its page from a handler, as login does when
   --  someone signs in (ADR 0067), and a window stops reading.

   declare
      P : Rose.UI.Pages.Page;
   begin
      P.Load_String ("<html><body><p>Hi</p></body></html>", "close");
      Check ("a page is open after it loads", not P.Is_Closed);
      P.Close;
      Check ("a program closes its page", P.Is_Closed);
      P.Load_String ("<html><body><p>Hi</p></body></html>", "close");
      Check ("a page is open again after a load", not P.Is_Closed);
   end;

   --  A password field is drawn as a middle dot for each character
   --  (ADR 0067, section 4): the same pixels as a text field that holds
   --  the dots themselves.

   declare
      use type Rose.Drawing.Pixel;

      Width  : constant := 200;
      Height : constant := 80;
      Pixels : aliased Pixel_Buffer (0 .. Width * Height - 1) :=
        (others => 0);
      Target : constant Rose.Drawing.Bitmap :=
        Rose.Drawing.To_Bitmap (Pixels'Address, Width, Height);
      P      : Rose.UI.Pages.Page;
      Drawn  : Rose.UI.Boxes.Rectangle_List;
      Same   : Boolean := True;
   begin
      P.Load_String
        ("<html><body style=""background-color: white"">"
         & "<div><input type=""password"" id=""p"" value=""abc""></div>"
         & "<div><input type=""text"" id=""t"" value=""&#183;&#183;&#183;"">"
         & "</div></body></html>", "password");
      P.Set_Size (Width, Height);
      Rose.UI.Pages.Painting.Redraw (P, Target, Drawn);

      declare
         Box_P : constant Rose.UI.Boxes.Rectangle :=
                   P.Screen_Box (P.Element_By_Id ("p"));
         Box_T : constant Rose.UI.Boxes.Rectangle :=
                   P.Screen_Box (P.Element_By_Id ("t"));
      begin
         Check ("a password field and a text field of the same size",
                Box_P.Width = Box_T.Width and then Box_P.Height = Box_T.Height
                and then Box_P.Width > 0 and then Box_P.Y /= Box_T.Y);
         for Y in 0 .. Box_P.Height - 1 loop
            for X in 0 .. Box_P.Width - 1 loop
               if At_Pixel_Of (Target, Box_P.X + X, Box_P.Y + Y)
                 /= At_Pixel_Of (Target, Box_T.X + X, Box_T.Y + Y)
               then
                  Same := False;
               end if;
            end loop;
         end loop;
      end;

      Check ("a password is drawn as a middle dot for each character",
             Same);
      Check ("a password field keeps its characters",
             P.Value (P.Element_By_Id ("p")) = "abc");
   end;

   --  The sign-in page of login (ADR 0067, #1702): it loads with no
   --  warnings, has each control that login looks up, and lays out on a
   --  sign-in surface of the default size, 480 by 240.

   declare
      P : Rose.UI.Pages.Page;

      function Id (Name : String) return Node_Id
      is (P.Element_By_Id (Name));

      function Screen (Name : String) return Rose.UI.Boxes.Rectangle
      is (P.Screen_Box (Id (Name)));

      function Inside (Name : String) return Boolean
      is (Screen (Name).Width > 0 and then Screen (Name).Height > 0
          and then Screen (Name).X >= 0 and then Screen (Name).Y >= 0
          and then Screen (Name).X + Screen (Name).Width <= 480
          and then Screen (Name).Y + Screen (Name).Height <= 240);

   begin
      P.Load ("../../../utilities/login/library/login.html");
      Check ("login.html loads with no warnings", P.Warnings.Is_Empty);
      for Item of P.Warnings loop
         Ada.Text_IO.Put_Line ("  " & Image (Item));
      end loop;

      Check ("login.html has login's controls",
             P.Text_Input ("name").Id = "name"
             and then P.Text_Input ("password").Id = "password"
             and then P.Button ("sign-in").Id = "sign-in"
             and then P.Element ("banner").Id = "banner"
             and then P.Element ("prompt").Id = "prompt"
             and then P.Element ("message").Id = "message");
      Check ("login.html: Enter in the password signs in",
             P.Text_Input ("password").Action = "sign-in"
             and then P.Text_Input ("name").Action = "name");

      P.Set_Size (480, 240);
      Check ("login.html fits 480 by 240",
             Inside ("banner") and then Inside ("prompt")
             and then Inside ("name") and then Inside ("password")
             and then Inside ("sign-in"));
      Check ("login.html: the fields line up, name above password",
             Screen ("name").X = Screen ("password").X
             and then Screen ("name").Y + Screen ("name").Height
                        <= Screen ("password").Y
             and then Screen ("password").Y + Screen ("password").Height
                        <= Screen ("sign-in").Y);

      P.Element ("message").Set_Text ("Sign-in failed");
      Check ("login.html: a message fits too", Inside ("message"));
   exception
      when E : others =>
         Check ("login.html: " & Ada.Exceptions.Exception_Message (E),
                False);
   end;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_UI;
