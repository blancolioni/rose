with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with Rose.UI;                    use Rose.UI;
with Rose.UI.Css;                use Rose.UI.Css;
with Rose.UI.Css_Parser;
with Rose.UI.Documents;          use Rose.UI.Documents;
with Rose.UI.Html;
with Rose.UI.Pages;
with Rose.UI.Styles;
with Rose.UI.Text;

procedure Test_UI is

   --  The tests of Rose.UI's parsers (#1671), run on the host. Each check
   --  is reported, and the exit status is 1 if any failed.

   LF : constant Character := ASCII.LF;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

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

   function Sheet
     (Text     : String;
      Warnings : in out Warning_List)
      return Stylesheet
   is (Rose.UI.Css_Parser.Parse_Stylesheet (Text, "sheet", Warnings));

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
             not Has_Warning (Page.Warnings, "default stylesheet"));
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

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_UI;
