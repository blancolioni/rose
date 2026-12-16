with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with Rose.UI;                    use Rose.UI;
with Rose.UI.Documents;          use Rose.UI.Documents;
with Rose.UI.Html;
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

   function Page (Content : String) return String
   is ("<!DOCTYPE html><html><head><title>t</title></head><body>"
       & Content & "</body></html>");
   --  A page whose body is Content, which starts on line 1.

   procedure Refused (Name, Text, Expected : String);
   --  Text must be refused, with a message that contains Expected.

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

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_UI;
