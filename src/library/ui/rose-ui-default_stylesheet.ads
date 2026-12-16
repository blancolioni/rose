package Rose.UI.Default_Stylesheet is

   --  The stylesheet below every page's (ADR 0066, section 5), until
   --  #1676 installs default.css in //library/ui-html. It says what HTML
   --  says of each element's structure, and little of its look: what isn't
   --  shown, what is bold or italic, the text area's white space, and a
   --  plain border on the controls.

   Source : constant String := "Rose.UI default stylesheet";
   --  The source that its warnings name.

   Text : constant String :=
     "head, title, meta, link, style { display: none }" & ASCII.LF
     & "body { margin: 0; color: black; background-color: white }"
     & ASCII.LF
     & "h1, h2, h3, b { font-weight: bold }" & ASCII.LF
     & "i { font-style: italic }" & ASCII.LF
     & "textarea { white-space: pre }" & ASCII.LF
     & "button, input, textarea, select {" & ASCII.LF
     & "  border: 1px solid gray; padding: 2px 4px }" & ASCII.LF
     & "input, textarea, select { background-color: white }" & ASCII.LF
     & "button { background-color: silver }" & ASCII.LF
     & ":disabled { color: gray }" & ASCII.LF;

end Rose.UI.Default_Stylesheet;
